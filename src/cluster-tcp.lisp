;;;; cluster-tcp.lisp: cluster protocol over TCP
;;;;
;;;; A member listens on loopback and the conductor dials each member's host
;;;; and port. On accepting, the member sends a hello line carrying a fresh
;;;; nonce. From then on every message travels as a frame: a header line
;;;; "MAC SEQUENCE LENGTH", then LENGTH octets of the message's canonical
;;;; text. MAC is HMAC-SHA256 under the cluster key over the nonce, the
;;;; direction, the sequence number, the length and the text, so a frame from
;;;; anyone without the key, or replayed from another connection or position,
;;;; is refused before its text is read. Nothing is encrypted.
;;;;
;;;; Each stream has one writer thread fed by an outbox, so sending never
;;;; blocks, and a peer that stops reading stalls only its own writer. Each
;;;; side has a ticker thread handing its protocol one tick a second, and a
;;;; member acts on messages on a worker thread, so its reader hears
;;;; heartbeats while a long message (compiling a spec) is in hand.

(in-package #:splice/cluster)

(defconstant +key-octet-minimum+ 32)
(defconstant +nonce-octets+ 32)
(defconstant +header-octet-limit+ 200)
(defconstant +frame-octet-limit+ (* 16 1024 1024))
(defconstant +handshake-seconds+ 10
  "How long either side waits for the other's hello or first frame")
(defconstant +drain-seconds+ 10
  "How long closing lets the writers send what is queued")
(defconstant +join-seconds+ 10)
(defconstant +tick-seconds+ 1
  "How often each side hands its protocol a tick")
(defconstant +run-margin-seconds+ 60
  "How far the default whole-run deadline lies past the phase deadlines added up")
(defconstant +worker-join-seconds+ 60
  "How long a member's session waits for its worker to finish the message in
hand, longer than the 30 seconds :REPORT and :BYE may each take")
(defconstant +dial-seconds+ 60
  "How long the conductor keeps trying to connect to each member by default")
(defconstant +redial-seconds+ 1/4
  "The pause between attempts to connect to a member")

(defstruct (member-failure (:constructor nil))
  (member-id nil :read-only t)
  (condition nil :read-only t))

(defstruct (receive-failure (:include member-failure)
                            (:constructor make-receive-failure (member-id condition))))

(defstruct (unreachable-member (:include member-failure)
                               (:constructor make-unreachable-member (member-id condition))))

(defstruct (silent-member (:include member-failure)
                          (:constructor make-silent-member (member-id condition))))

(define-condition hello-missing (error)
  ((reason :initarg :reason :reader hello-missing-reason))
  (:documentation "A member accepted the connection but sent no valid hello.
REASON is what READ-HELLO returned: :TIMED-OUT, :CLOSED, :BAD-HELLO or
:MALFORMED-HEADER")
  (:report (lambda (condition stream)
             (format stream "sent no hello: ~(~a~)" (hello-missing-reason condition)))))

(define-condition cluster-file-refused (error)
  ((path :initarg :path :reader cluster-file-refused-path)
   (reason :initarg :reason :reader cluster-file-refused-reason))
  (:report (lambda (condition stream)
             (format stream "splice refuses ~a: ~a"
                     (cluster-file-refused-path condition)
                     (cluster-file-refused-reason condition)))))

(define-condition cluster-port-taken (error)
  ((port :initarg :port :reader cluster-port-taken-port))
  (:report (lambda (condition stream)
             (format stream "splice cannot listen on port ~d: another socket holds it"
                     (cluster-port-taken-port condition)))))

(define-condition cluster-failed (error)
  ((outcome :initarg :outcome :reader cluster-failed-outcome)
   (log-path :initarg :log-path :reader cluster-failed-log-path)
   (failure :initarg :failure :initform :none :reader cluster-failed-failure))
  (:documentation "A cluster run that did not finish. OUTCOME is
:MEMBER-UNREACHABLE (the conductor never connected to a member),
:MEMBER-SILENT-AT-HELLO (a member connected but sent no valid hello), :ABORTED
(a member vetoed or vanished), :TIMED-OUT or :RECEIVE-FAILED. FAILURE is the
MEMBER-FAILURE behind :MEMBER-UNREACHABLE, :MEMBER-SILENT-AT-HELLO or
:RECEIVE-FAILED, naming the member and its last error, otherwise :NONE")
  (:report (lambda (condition stream)
             (format stream "the cluster ~(~a~)~@[ (~a)~]. See ~a"
                     (cluster-failed-outcome condition)
                     (let ((failure (cluster-failed-failure condition)))
                       (unless (eq failure :none)
                         (format nil "member ~s: ~a"
                                 (member-failure-member-id failure)
                                 (member-failure-condition failure))))
                     (cluster-failed-log-path condition)))))

(defstruct (connection (:constructor %make-connection (socket stream key nonce side)))
  (socket nil :read-only t)
  (stream nil :read-only t)             ; binary, both directions
  (key nil :read-only t)
  (nonce nil :read-only t)              ; hex, chosen by the member
  (side nil :read-only t)               ; :MEMBER or :CONDUCTOR, the end this image holds
  (outbox (sb-concurrency:make-mailbox) :read-only t)
  ;; mutable
  (writer nil)                          ; set once, as the connection opens
  (next-incoming 0))                    ; touched only by the one thread reading

(defstruct (member-listener (:constructor %make-member-listener (socket port)))
  (socket nil :read-only t)
  (port nil :read-only t))              ; as bound, so the system's choice when 0 was asked

;;; ---------------------------------------------------------------------
;;; Private files

(defun native (pathname)
  (uiop:native-namestring pathname))

(defun refuse-file (path reason)
  (error 'cluster-file-refused :path path :reason reason))

(defun check-owner-only (path)
  "Signal CLUSTER-FILE-REFUSED unless PATH belongs to this user and no other
user may read, write or enter it"
  (let* ((stat (sb-posix:stat (native path)))
         (mode (logand (sb-posix:stat-mode stat) #o777)))
    (unless (= (sb-posix:stat-uid stat) (sb-posix:getuid))
      (refuse-file path "it belongs to another user"))
    (unless (zerop (logand mode #o077))
      (refuse-file path (format nil "its mode ~o lets other users at it" mode)))))

(defun ensure-private-directory (directory)
  "DIRECTORY, made with mode 700 when missing, once CHECK-OWNER-ONLY passes"
  (ensure-directories-exist (uiop:pathname-parent-directory-pathname directory))
  (handler-case (sb-posix:mkdir (native directory) #o700)
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:eexist)
        (error condition))))
  (check-owner-only directory)
  directory)

(defun cluster-directory ()
  "This user's splice directory under the XDG data home, made with mode 700
when missing. Signals CLUSTER-FILE-REFUSED when another user can reach into it"
  (ensure-private-directory (uiop:xdg-data-home "splice/")))

(defun cluster-key-path ()
  (merge-pathnames "cluster.key" (cluster-directory)))

(defun member-log-path (port)
  (merge-pathnames (format nil "member-~d.log" port) (cluster-directory)))

(defun conductor-log-path ()
  (merge-pathnames "conductor.log" (cluster-directory)))

;;; ---------------------------------------------------------------------
;;; The cluster key

(defun random-octets (count)
  "COUNT octets from the system's random source"
  (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
    (let ((octets (make-array count :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun hex-of (octets)
  (with-output-to-string (out)
    (loop for octet across octets
          do (format out "~(~2,'0x~)" octet))))

(defun octets-of-hex (hex)
  "The octets HEX spells, or :NOT-HEX"
  (if (and (evenp (length hex))
           (every (lambda (char) (digit-char-p char 16)) hex))
      (let ((octets (make-array (/ (length hex) 2) :element-type '(unsigned-byte 8))))
        (dotimes (index (length octets) octets)
          (setf (aref octets index)
                (parse-integer hex :start (* 2 index) :end (+ 2 (* 2 index)) :radix 16))))
      :not-hex))

(defun ascii-octets (string)
  (sb-ext:string-to-octets string :external-format :ascii))

(defun write-cluster-key (path)
  "Write a new random key to PATH, readable only by this user, and return
PATH. Refuses to replace a file. Every member and the conductor read the same
key, so copy the file to each host"
  (handler-case
      (sb-posix:close (sb-posix:open (native path)
                                     (logior sb-posix:o-creat sb-posix:o-excl sb-posix:o-wronly)
                                     #o600))
    (sb-posix:syscall-error (condition)
      (refuse-file path (format nil "it cannot be created: ~a" condition))))
  (with-open-file (out path :direction :output :if-exists :overwrite
                            :element-type '(unsigned-byte 8))
    (write-sequence (ascii-octets (hex-of (random-octets +key-octet-minimum+))) out))
  path)

(defun read-cluster-key (path)
  "The octets of the key file at PATH. Signals CLUSTER-FILE-REFUSED when it is
missing, too short, or open to other users"
  (unless (probe-file path)
    (refuse-file path "it does not exist. WRITE-CLUSTER-KEY makes one"))
  (check-owner-only path)
  (let ((octets (with-open-file (in path :element-type '(unsigned-byte 8))
                  (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
                    (read-sequence octets in)
                    octets))))
    (when (< (length octets) +key-octet-minimum+)
      (refuse-file path (format nil "it holds ~d octets, fewer than ~d"
                                (length octets) +key-octet-minimum+)))
    octets))

;;; ---------------------------------------------------------------------
;;; Threads with deadlines

(defun join-within (thread seconds)
  "Join THREAD, waiting at most SECONDS. Returns :JOINED or :TIMED-OUT"
  (when (plusp seconds)
    (sb-thread:join-thread thread :default :no-value :timeout seconds))
  (if (sb-thread:thread-alive-p thread) :timed-out :joined))

(defstruct (ticker (:constructor %make-ticker (stop thread)))
  (stop nil :read-only t)               ; a semaphore, signaled once to stop
  (thread nil :read-only t))

(defun tick-guarded (tick)
  "Call TICK. A tick that signals is reported and the next one tries again,
since a ticker that died would leave its side waiting with no deadline"
  (handler-case (funcall tick)
    (error (condition)
      (ignore-errors (splice:audit :cluster-tick-failed :error (princ-to-string condition)))
      :tick-failed)))

(defun start-ticker (name tick)
  "A ticker thread calling TICK, a function of no arguments, every
+TICK-SECONDS+ until STOP-TICKER"
  (let ((stop (sb-thread:make-semaphore :name name)))
    (%make-ticker stop
                  (sb-thread:make-thread
                   (lambda ()
                     (loop until (sb-thread:wait-on-semaphore stop :timeout +tick-seconds+)
                           do (tick-guarded tick)))
                   :name name))))

(defun stop-ticker (ticker)
  "Stop TICKER and join its thread. Returns :JOINED or :TIMED-OUT"
  (sb-thread:signal-semaphore (ticker-stop ticker))
  (join-within (ticker-thread ticker) +join-seconds+))

;;; ---------------------------------------------------------------------
;;; Connections

(defun socket-stream (socket)
  (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                            :element-type '(unsigned-byte 8)
                                            :buffering :full))

(defun open-connection (socket stream key nonce side)
  "A connection over SOCKET and its STREAM, with its writer running"
  (let ((connection (%make-connection socket stream key nonce side)))
    (setf (connection-writer connection)
          (sb-thread:make-thread (lambda () (write-outbox connection))
                                 :name "splice-cluster-writer"))
    connection))

(defun outgoing-direction (connection)
  (ecase (connection-side connection)
    (:member "to-conductor")
    (:conductor "to-member")))

(defun incoming-direction (connection)
  (ecase (connection-side connection)
    (:member "to-member")
    (:conductor "to-conductor")))

(defun frame-mac (connection direction sequence body)
  "MAC of the frame carrying BODY as number SEQUENCE in DIRECTION on CONNECTION"
  (splice:hmac-sha256 (connection-key connection)
                      (splice:join-octets
                       (ascii-octets (format nil "~a ~a ~d ~d~%" (connection-nonce connection)
                                             direction sequence (length body)))
                       body)))

(defun peer-name (connection)
  "CONNECTION's peer as \"address:port\", or \"unknown\" once it has gone"
  (handler-case
      (multiple-value-bind (address port)
          (sb-bsd-sockets:socket-peername (connection-socket connection))
        (format nil "~{~d~^.~}:~d" (coerce address 'list) port))
    (sb-bsd-sockets:socket-error () "unknown")))

(defun shut-socket (connection)
  "Shut CONNECTION's socket both ways, which ends a read or write blocked on it"
  (handler-case (sb-bsd-sockets:socket-shutdown (connection-socket connection) :direction :io)
    (sb-bsd-sockets:socket-error () :already-shut)))

(defun close-connections (connections)
  "Let each of CONNECTIONS' writers send what is queued, all within
+DRAIN-SECONDS+, then shut every socket, which ends a write stuck on a peer
that stopped reading, and close it"
  (dolist (connection connections)
    (queue-message connection :close))
  (let ((deadline (deadline-in +drain-seconds+)))
    (dolist (connection connections)
      (join-within (connection-writer connection) (seconds-until deadline))))
  (dolist (connection connections)
    (shut-socket connection)
    (join-within (connection-writer connection) +join-seconds+)
    (sb-bsd-sockets:socket-close (connection-socket connection) :abort t))
  :closed)

;;; ---------------------------------------------------------------------
;;; Writing frames

(defun queue-message (connection message)
  "Queue MESSAGE for CONNECTION's writer. Never blocks"
  (sb-concurrency:send-message (connection-outbox connection) message))

(defun write-outbox (connection)
  "Write each message queued on CONNECTION as the next frame, until :CLOSE is
taken. Returns :CLOSED, or :BROKEN once a write fails"
  (loop for sequence from 0
        for message = (sb-concurrency:receive-message (connection-outbox connection))
        until (eq message :close)
        do (handler-case (write-frame connection sequence message)
             (stream-error () (return :broken)))
        finally (return :closed)))

(defun write-frame (connection sequence message)
  (let* ((body (sb-ext:string-to-octets (canonical-text message) :external-format :utf-8))
         (mac (frame-mac connection (outgoing-direction connection) sequence body))
         (stream (connection-stream connection)))
    (write-sequence (ascii-octets (format nil "~a ~d ~d~%" (hex-of mac) sequence (length body)))
                    stream)
    (write-sequence body stream)
    (force-output stream)))

;;; ---------------------------------------------------------------------
;;; Reading frames

(defun fd-readable-before-p (stream deadline)
  (let ((seconds (seconds-until deadline)))
    (and (plusp seconds)
         (sb-sys:wait-until-fd-usable (sb-sys:fd-stream-fd stream) :input
                                      (coerce seconds 'double-float)))))

(defun read-octet (stream deadline)
  "Next octet from STREAM, :CLOSED at its end, or :TIMED-OUT once DEADLINE (an
internal real time, or :NONE) passes first"
  (if (or (eq deadline :none)
          (listen stream)
          (fd-readable-before-p stream deadline))
      (read-byte stream nil :closed)
      :timed-out))

(defun read-octets (stream count deadline)
  "COUNT octets from STREAM, or :CLOSED or :TIMED-OUT. With no deadline it
reads them in one call; otherwise an octet at a time, so it can stop at
DEADLINE even when a peer trickles"
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (if (eq deadline :none)
        (if (= count (read-sequence octets stream)) octets :closed)
        (dotimes (index count octets)
          (let ((octet (read-octet stream deadline)))
            (if (keywordp octet)
                (return octet)
                (setf (aref octets index) octet)))))))

(defun read-header-line (stream deadline)
  "The next line on STREAM without its newline, as (values :LINE line).
Otherwise :CLOSED, :TIMED-OUT, or :REFUSED and :MALFORMED-HEADER when the
line is not short ASCII"
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer t)))
    (loop (let ((octet (read-octet stream deadline)))
            (cond ((keywordp octet)
                   (return octet))
                  ((= octet 10)
                   (return (values :line (map 'string #'code-char octets))))
                  ((or (> octet 127) (>= (length octets) +header-octet-limit+))
                   (return (values :refused :malformed-header)))
                  (t
                   (vector-push-extend octet octets)))))))

(defun natural-of-text (text)
  "The non-negative integer TEXT spells in decimal, or :NOT-A-NUMBER"
  (if (and (< 0 (length text) 20) (every #'digit-char-p text))
      (parse-integer text)
      :not-a-number))

(defun parse-header (line)
  "Frame header LINE as (values :HEADER mac sequence length), or :MALFORMED-HEADER"
  (let ((fields (uiop:split-string line :separator " ")))
    (if (/= 3 (length fields))
        :malformed-header
        (destructuring-bind (mac-hex sequence-text length-text) fields
          (let ((mac (octets-of-hex mac-hex))
                (sequence (natural-of-text sequence-text))
                (body-length (natural-of-text length-text)))
            (if (or (eq mac :not-hex)
                    (/= 32 (length mac))
                    (eq sequence :not-a-number)
                    (eq body-length :not-a-number))
                :malformed-header
                (values :header mac sequence body-length)))))))

(defun message-of-text (octets)
  "The message OCTETS spell, read in SPLICE/CLUSTER-WIRE with evaluation off,
or :UNREADABLE"
  (handler-case
      (let ((text (sb-ext:octets-to-string octets :external-format :utf-8)))
        (multiple-value-bind (form end)
            (with-standard-io-syntax
              (let ((*package* (find-package '#:splice/cluster-wire))
                    (*read-eval* nil))
                (read-from-string text)))
          (if (and (= end (length text)) (message-p form) (wire-value-p form))
              form
              :unreadable)))
    (error () :unreadable)))

(defun accept-frame (connection mac sequence body)
  "The frame's message once MAC proves it, :UNREADABLE when it holds none,
otherwise :REFUSED and :BAD-MAC"
  (if (splice:same-octets-p mac (frame-mac connection (incoming-direction connection)
                                           sequence body))
      (progn
        (incf (connection-next-incoming connection))
        (let ((message (message-of-text body)))
          (if (eq message :unreadable)
              :unreadable
              (values :message message))))
      (values :refused :bad-mac)))

(defun read-frame-body (connection header deadline)
  "Refuse the frame HEADER announces, a list (:HEADER mac sequence length) or
(:MALFORMED-HEADER), or read its body and check it"
  (destructuring-bind (kind &optional mac sequence body-length) header
    (cond ((eq kind :malformed-header)
           (values :refused :malformed-header))
          ((> body-length +frame-octet-limit+)
           (values :refused :too-large))
          ((/= sequence (connection-next-incoming connection))
           (values :refused :bad-sequence))
          (t
           (let ((body (read-octets (connection-stream connection) body-length deadline)))
             (if (keywordp body)
                 body
                 (accept-frame connection mac sequence body)))))))

(defun read-frame (connection deadline)
  "The next message on CONNECTION as (values outcome value). The outcome is
:MESSAGE with the message; :UNREADABLE when an authentic frame holds no message;
:CLOSED when the stream ends; :TIMED-OUT once DEADLINE (an internal real time,
or :NONE) passes; or :REFUSED with :MALFORMED-HEADER, :TOO-LARGE,
:BAD-SEQUENCE or :BAD-MAC, and then the frame's text was never read. Call it
from one thread per connection"
  (handler-case
      (multiple-value-bind (outcome line) (read-header-line (connection-stream connection) deadline)
        (if (eq outcome :line)
            (read-frame-body connection (multiple-value-list (parse-header line)) deadline)
            (values outcome line)))
    (stream-error () :closed)))

;;; ---------------------------------------------------------------------
;;; Hello

(defun hello-line (nonce)
  (format nil "splice-cluster 1 ~a~%" nonce))

(defun nonce-of-hello (line)
  "The nonce a member's hello LINE carries, or :BAD-HELLO"
  (let* ((prefix "splice-cluster 1 ")
         (start (length prefix)))
    (if (and (= (length line) (+ start (* 2 +nonce-octets+)))
             (string= prefix line :end2 start)
             (not (eq :not-hex (octets-of-hex (subseq line start)))))
        (subseq line start)
        :bad-hello)))

(defun read-hello (stream deadline)
  "The nonce in the member's hello on STREAM, or why there is none: :BAD-HELLO,
:MALFORMED-HEADER, :CLOSED or :TIMED-OUT once DEADLINE passes"
  (handler-case
      (multiple-value-bind (outcome line)
          (read-header-line stream deadline)
        (case outcome
          (:line (nonce-of-hello line))
          (:refused line)
          (t outcome)))
    (stream-error () :closed)))

;;; ---------------------------------------------------------------------
;;; Member over TCP

(defun audit-log-report (log-path)
  "TCP member's own :final fields. The chain and reconstruction checks
of its open audit log"
  (multiple-value-bind (ok entry-count) (splice:verify-audit-chain log-path)
    (list :chain (if ok :intact :broken)
          :entries entry-count
          :reconstruction (if (splice:verify-reconstruction log-path) :matches :differs))))

(defstruct (tcp-member-adapter
            (:constructor make-tcp-member-adapter (connection log-path host)))
  (connection nil :read-only t)
  (log-path nil :read-only t)
  (host nil :read-only t))

(defmethod send-to-conductor ((adapter tcp-member-adapter) message)
  "Queue MESSAGE for the conductor. Never blocks, so a conductor that stops
reading holds up only this connection's writer"
  (queue-message (tcp-member-adapter-connection adapter) message))

(defmethod member-committed ((adapter tcp-member-adapter) cluster-member ps)
  "Hand commit to host. It starts its workload if it has one"
  (member-committed (tcp-member-adapter-host adapter) cluster-member ps))

(defmethod final-report-fields ((adapter tcp-member-adapter) ps)
  "Host's fields and the checks of this member's log as it stands, through
its last synced entry. Host first so its workload is done before the checks.
The log stays open: RUN-MEMBER alone closes it, once the session is over, so
a give-up after the report is still recorded"
  (let ((host-fields (final-report-fields (tcp-member-adapter-host adapter) ps)))
    (append (audit-log-report (tcp-member-adapter-log-path adapter))
            host-fields)))

(defmethod hang-up-conductor ((adapter tcp-member-adapter))
  "Shut the socket, which ends the session's read"
  (shut-socket (tcp-member-adapter-connection adapter)))

(defun accept-connection (server key)
  "The next connection on SERVER, once the member's hello is sent"
  (let* ((socket (sb-bsd-sockets:socket-accept server))
         (stream (socket-stream socket))
         (nonce (hex-of (random-octets +nonce-octets+))))
    (handler-case (progn (write-sequence (ascii-octets (hello-line nonce)) stream)
                         (force-output stream))
      (stream-error () :peer-gone))
    (open-connection socket stream key nonce :member)))

(defun refuse-connection (connection reason)
  "Audit CONNECTION's peer and REASON, then close it"
  (splice:audit :cluster-connection-refused :peer (peer-name connection) :reason reason)
  (close-connections (list connection)))

(defun work-inbox (cluster-member inbox)
  "Act on each message queued in INBOX in order until :CLOSE is taken, so a
long one (compiling a spec, waiting out a report) never keeps the reader from
hearing heartbeats. An error is audited and gives up on the conductor.
Returns :CLOSED or :FAILED"
  (handler-case
      (loop for message = (sb-concurrency:receive-message inbox)
            until (eq message :close)
            do (member-receive cluster-member message)
            finally (return :closed))
    (error (condition)
      (splice:audit :member-worker-failed :error (princ-to-string condition))
      (member-link-ended cluster-member :worker-failed)
      :failed)))

(defun stop-worker (worker inbox)
  "Let WORKER finish what INBOX holds, then join it within +WORKER-JOIN-SECONDS+.
Returns :JOINED, or :TIMED-OUT after auditing it"
  (sb-concurrency:send-message inbox :close)
  (let ((joined (join-within worker +worker-join-seconds+)))
    (when (eq joined :timed-out)
      (splice:audit :member-worker-stuck))
    joined))

(defun read-conductor-frames (cluster-member connection inbox first-outcome first-value)
  "Note each frame on CONNECTION with CLUSTER-MEMBER and queue its message for
the worker, starting from the first frame's FIRST-OUTCOME and FIRST-VALUE,
until the member's contact ends"
  (loop for (outcome value) = (list first-outcome first-value)
          then (multiple-value-list (read-frame connection :none))
        do (ecase outcome
             (:message
              (member-heard cluster-member value)
              (sb-concurrency:send-message inbox value))
             (:unreadable
              (member-heard cluster-member '(:unreadable))
              (splice:audit :cluster-bad-message :reason :unreadable))
             (:closed
              (member-link-ended cluster-member :closed))
             (:refused
              (splice:audit :cluster-link-refused :reason value)
              (member-link-ended cluster-member value)))
        until (member (member-contact-phase cluster-member) '(:ended :gave-up))
        finally (return (member-contact-phase cluster-member))))

(defun serve-session (connection first-outcome first-value log-path host liveness)
  "Serve the conductor on CONNECTION, starting from the first frame's
FIRST-OUTCOME and FIRST-VALUE, until :BYE, the link ends, or the member gives
up on a conductor gone quiet. Returns :BYE, or the cause the member gave up
with: :CLOSED, a refusal reason, :CONDUCTOR-SILENT or :PHASE-DEADLINE"
  (let* ((cluster-member (make-member :adapter (make-tcp-member-adapter connection log-path host)
                                      :liveness liveness))
         (inbox (sb-concurrency:make-mailbox))
         (worker (sb-thread:make-thread (lambda () (work-inbox cluster-member inbox))
                                        :name "splice-member-worker"))
         (ticker (start-ticker "splice-member-ticker"
                               (lambda () (member-tick cluster-member)))))
    (unwind-protect
         (read-conductor-frames cluster-member connection inbox first-outcome first-value)
      (stop-ticker ticker)
      (stop-worker worker inbox))
    (member-finish cluster-member)))

(defun serve-conductor (server key log-path host liveness)
  "Accept connections on SERVER until one authenticates, then serve it. A
connection whose first frame does not authenticate within +HANDSHAKE-SECONDS+
is audited with its peer and closed, and the member goes back to accepting.
Returns how the served session ended"
  (loop (let ((connection (accept-connection server key)))
          (multiple-value-bind (outcome value)
              (read-frame connection (deadline-in +handshake-seconds+))
            (if (member outcome '(:message :unreadable))
                (return (unwind-protect
                             (serve-session connection outcome value log-path host liveness)
                          (close-connections (list connection))))
                (refuse-connection connection (if (eq outcome :refused) value outcome)))))))

(defun bind-and-listen (socket port)
  "SOCKET bound to loopback PORT and listening. Returns the port it bound"
  (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
  (sb-bsd-sockets:socket-bind socket #(127 0 0 1) port)
  (sb-bsd-sockets:socket-listen socket 1)
  (nth-value 1 (sb-bsd-sockets:socket-name socket)))

(defun open-member-listener (&key (port 7801))
  "A listener on loopback PORT for RUN-MEMBER, carrying the port it bound,
which the system chooses when PORT is 0. Signals CLUSTER-PORT-TAKEN when
another socket holds PORT"
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
        (listener :none))
    (unwind-protect
         (handler-case
             (setf listener (%make-member-listener socket (bind-and-listen socket port)))
           (sb-bsd-sockets:address-in-use-error ()
             (error 'cluster-port-taken :port port)))
      (when (eq listener :none)
        (sb-bsd-sockets:socket-close socket)))))

(defun close-member-listener (listener)
  (sb-bsd-sockets:socket-close (member-listener-socket listener))
  :closed)

(defun run-member (listener &key (log-path (member-log-path (member-listener-port listener)))
                              (key-file (cluster-key-path))
                              host
                              (liveness (make-liveness)))
  "Serve the cluster protocol on LISTENER, from OPEN-MEMBER-LISTENER, until a
conductor holding the key in KEY-FILE says :BYE, its link ends, or it goes
quiet, then close LISTENER. Connections that don't authenticate are audited
and closed. HOST (if given) gets MEMBER-COMMITTED and FINAL-REPORT-FIELDS.
LIVENESS sets heartbeats and deadlines, in ticks of one second. Returns how
the session ended: :BYE, or the cause the member gave up with (:CLOSED, the
refusal reason, :CONDUCTOR-SILENT or :PHASE-DEADLINE), after rolling back
what it was canarying"
  (unwind-protect
       (let ((key (read-cluster-key key-file)))
         (splice:delete-audit-log log-path)
         (splice:open-audit-log log-path)
         (unwind-protect
              (serve-conductor (member-listener-socket listener) key log-path host liveness)
           (splice:close-audit-log)))
    (close-member-listener listener)))

;;; ---------------------------------------------------------------------
;;; Conductor over TCP

(defun try-connect (address port)
  "Returns (values :CONNECTED socket), or (values :FAILED condition) after
closing the socket"
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (handler-case (progn (sb-bsd-sockets:socket-connect socket address port)
                         (values :connected socket))
      (sb-bsd-sockets:socket-error (condition)
        (sb-bsd-sockets:socket-close socket)
        (values :failed condition)))))

(defun connect-socket (host port dial-seconds)
  "Connect to PORT on HOST, trying again every +REDIAL-SECONDS+ for
DIAL-SECONDS while the member starts. Returns (values :CONNECTED socket), or
(values :UNREACHABLE condition) with the last attempt's error"
  (let ((address (sb-bsd-sockets:host-ent-address (sb-bsd-sockets:get-host-by-name host)))
        (deadline (deadline-in dial-seconds)))
    (loop (multiple-value-bind (outcome value) (try-connect address port)
            (ecase outcome
              (:connected (return (values :connected value)))
              (:failed (when (< (seconds-until deadline) +redial-seconds+)
                          (return (values :unreachable value)))
                        (sleep +redial-seconds+)))))))

(defun dial-member (member-id key dial-seconds)
  "Connect to the member MEMBER-ID, a list (host port), trying for
DIAL-SECONDS. Returns (values :DIALED connection) once its hello arrives, or
(values :FAILED member-failure): an UNREACHABLE-MEMBER, or a SILENT-MEMBER
when no valid hello arrives within +HANDSHAKE-SECONDS+"
  (destructuring-bind (host port) member-id
    (unless (and (stringp host) (typep port '(integer 1 65535)))
      (error "a member is (host port), a string and a port number, not ~s" member-id))
    (multiple-value-bind (outcome value) (connect-socket host port dial-seconds)
      (ecase outcome
        (:connected (greet-member member-id value key))
        (:unreachable (values :failed (make-unreachable-member member-id value)))))))

(defun greet-member (member-id socket key)
  "Returns (values :DIALED connection) to MEMBER-ID over SOCKET once the
member's hello arrives, or (values :FAILED silent-member) after closing SOCKET"
  (let* ((stream (socket-stream socket))
         (nonce (read-hello stream (deadline-in +handshake-seconds+))))
    (if (stringp nonce)
        (values :dialed (open-connection socket stream key nonce :conductor))
        (progn (sb-bsd-sockets:socket-close socket :abort t)
               (values :failed (make-silent-member
                                member-id (make-condition 'hello-missing :reason nonce)))))))

(defun dial-members (members-spec key dial-seconds)
  "Connect to each member in MEMBERS-SPEC, trying each for DIAL-SECONDS.
Returns (values :DIALED ((member-id . connection) ...)) in order, or
(values :FAILED member-failure) for the first member it could not dial.
Closes the connections already open unless every member was dialed"
  (let ((dialed '())
        (complete nil))
    (unwind-protect
         (dolist (member-id members-spec (progn (setf complete t)
                                                (values :dialed (reverse dialed))))
           (multiple-value-bind (outcome value) (dial-member member-id key dial-seconds)
             (ecase outcome
               (:dialed (push (cons member-id value) dialed))
               (:failed (return (values :failed value))))))
      (unless complete
        (close-connections (mapcar #'cdr dialed))))))

(defstruct (tcp-conductor-adapter
            (:constructor make-tcp-conductor-adapter (connections)))
  (connections nil :read-only t)        ; ((member-id . connection) ...)
  ;; mutable
  (failure :none))                      ; the first RECEIVE-FAILURE, set once by compare-and-swap

(defun connection-to (adapter member-id)
  (or (cdr (assoc member-id (tcp-conductor-adapter-connections adapter) :test #'equal))
      (error "no connection to member ~s" member-id)))

(defmethod send-to-member ((adapter tcp-conductor-adapter) member-id message)
  "Queue MESSAGE for MEMBER-ID's writer. Never blocks"
  (queue-message (connection-to adapter member-id) message))

(defmethod drop-member ((adapter tcp-conductor-adapter) member-id)
  "Shut MEMBER-ID's socket, so the member sees its link end and its reader here stops"
  (shut-socket (connection-to adapter member-id)))

(defun read-member-messages (conductor member-id connection)
  "Hand each message from MEMBER-ID's CONNECTION to CONDUCTOR until the link
ends. Returns :CLOSED or the refusal reason"
  (loop (multiple-value-bind (outcome value) (read-frame connection :none)
          (ecase outcome
            (:message (conductor-receive conductor member-id value))
            (:unreadable (splice:audit :cluster-bad-message :member member-id
                                                            :reason :unreadable))
            (:closed (return :closed))
            (:refused (return value))))))

(defun read-member (conductor member-id connection)
  "Read MEMBER-ID's CONNECTION for CONDUCTOR, then audit how the link ended
and hand CONDUCTOR (:GONE). Returns that ending, or a RECEIVE-FAILURE when
something signaled, which is a bug rather than a dead member. The first
failure is kept on the adapter and stops the cluster"
  (handler-case
      (let ((ending (read-member-messages conductor member-id connection)))
        (splice:audit :cluster-link-ended :member member-id :reason ending)
        (conductor-receive conductor member-id '(:gone))
        ending)
    (error (condition)
      (let ((failure (make-receive-failure member-id condition)))
        (sb-ext:compare-and-swap (tcp-conductor-adapter-failure (conductor-adapter conductor))
                                 :none failure)
        (conductor-stop conductor :receive-failed)
        failure))))

(defun start-conductor-reader (conductor member-id connection)
  (sb-thread:make-thread (lambda () (read-member conductor member-id connection))
                         :name (format nil "splice-cluster-reader-~{~a~^:~}" member-id)))

(defun wait-for-end (conductor deadline)
  "Wait until CONDUCTOR's cluster ends or DEADLINE passes, woken each time a
new cluster value is published. Returns :DONE, :ABORTED, :RECEIVE-FAILED or
:TIMED-OUT"
  (let ((ending (conductor-wait-for-end conductor deadline)))
    (if (eq ending :stopped)
        (ecase (conductor-stop-cause conductor)
          (:receive-failed :receive-failed))
        ending)))

(defun final-reports (conductor)
  "Each member's final report, headed :HOST and :PORT"
  (mapcar (lambda (final)
            (destructuring-bind (host port) (getf final :member)
              (list* :host host :port port (cddr final))))
          (conductor-finals conductor)))

(defun finish-cluster (conductor deadline log-path)
  "Each member's final report once CONDUCTOR's cluster is done. Signals
CLUSTER-FAILED when it aborts, when a reader failed and stopped it, or after
stopping it when DEADLINE passes"
  (ecase (wait-for-end conductor deadline)
    (:done
     (final-reports conductor))
    (:aborted
     (error 'cluster-failed :outcome :aborted :log-path log-path))
    (:receive-failed
     (error 'cluster-failed :outcome :receive-failed :log-path log-path
                            :failure (tcp-conductor-adapter-failure (conductor-adapter conductor))))
    (:timed-out
     (conductor-stop conductor :timed-out)
     (error 'cluster-failed :outcome :timed-out :log-path log-path))))

(defun run-cluster (spec connections alpha beta liveness deadline log-path)
  "Run the cluster over CONNECTIONS, ((member-id . connection) ...), to its
end, as FINISH-CLUSTER does. Closes every connection and joins every reader
either way"
  (let ((conductor (make-conductor :alpha alpha :beta beta :liveness liveness
                                   :adapter (make-tcp-conductor-adapter connections)))
        (readers '())
        (ticker :none))
    (unwind-protect
         (progn
           (dolist (entry connections)
             (conductor-add-member conductor (car entry)))
           (setf readers (mapcar (lambda (entry)
                                   (start-conductor-reader conductor (car entry) (cdr entry)))
                                 connections)
                 ticker (start-ticker "splice-conductor-ticker"
                                      (lambda () (conductor-tick conductor))))
           (conductor-ship conductor spec)
           (finish-cluster conductor deadline log-path))
      (unless (eq ticker :none)
        (stop-ticker ticker))
      (close-connections (mapcar #'cdr connections))
      (dolist (reader readers)
        (join-within reader +join-seconds+)))))

(defun phase-deadline-seconds (liveness)
  (* +tick-seconds+ (conductor-deadline-ticks liveness)))

(defun default-run-seconds (liveness)
  "The whole-run deadline for LIVENESS: its phase deadlines added up, plus a margin"
  (+ (phase-deadline-seconds liveness) +run-margin-seconds+))

(defun check-run-seconds (deadline-seconds liveness)
  "Signal unless DEADLINE-SECONDS outlasts LIVENESS's phase deadlines added
up, so a run with every phase on time is never cut short"
  (unless (and (realp deadline-seconds)
               (>= deadline-seconds (phase-deadline-seconds liveness)))
    (error "a whole-run deadline of ~s seconds is shorter than the ~d seconds the phase deadlines add up to"
           deadline-seconds (phase-deadline-seconds liveness))))

(defun run-conductor (spec members-spec &key (alpha 0.01d0) (beta 0.05d0)
                                          (log-path (conductor-log-path))
                                          (key-file (cluster-key-path))
                                          (liveness (make-liveness))
                                          (deadline-seconds (default-run-seconds liveness))
                                          (dial-seconds +dial-seconds+))
  "Ship SPEC to every member in MEMBERS-SPEC, a list of (host port), and run
the cluster to its end. Every message is authenticated with the key in
KEY-FILE, which the members share. LIVENESS sets heartbeats and per-phase
deadlines, in ticks of one second. DEADLINE-SECONDS bounds the whole run, a
backstop should ticks stop; it defaults to the phase deadlines added up plus
a minute, and a shorter one than their sum is refused. DIAL-SECONDS is how
long to keep trying to connect to each member. Returns one final report per
member, a plist headed :HOST and :PORT. Signals CLUSTER-FAILED when a member
cannot be reached, vetoes or is lost before commit, a reader fails, or
DEADLINE-SECONDS pass; the last stops the cluster first"
  (check-run-seconds deadline-seconds liveness)
  (check-type dial-seconds (real 0))
  (let ((key (read-cluster-key key-file)))
    (splice:delete-audit-log log-path)
    (splice:open-audit-log log-path)
    (unwind-protect
         (multiple-value-bind (outcome value) (dial-members members-spec key dial-seconds)
           (ecase outcome
             (:dialed (run-cluster spec value alpha beta liveness
                                   (deadline-in deadline-seconds) log-path))
             (:failed (refuse-undialed-member value log-path))))
      (splice:close-audit-log))))

(defgeneric undialed-outcome (member-failure)
  (:documentation "The CLUSTER-FAILED outcome and the audit event for a member
the conductor could not dial, as two values"))

(defmethod undialed-outcome ((failure unreachable-member))
  (values :member-unreachable :cluster-member-unreachable))

(defmethod undialed-outcome ((failure silent-member))
  (values :member-silent-at-hello :cluster-member-silent-at-hello))

(defun refuse-undialed-member (member-failure log-path)
  "Audit MEMBER-FAILURE and signal CLUSTER-FAILED with its outcome"
  (multiple-value-bind (outcome event) (undialed-outcome member-failure)
    (splice:audit event
                  :member (member-failure-member-id member-failure)
                  :error (princ-to-string (member-failure-condition member-failure)))
    (error 'cluster-failed :outcome outcome :log-path log-path
                           :failure member-failure)))
