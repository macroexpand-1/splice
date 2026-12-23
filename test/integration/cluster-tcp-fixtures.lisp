;;;; cluster-tcp-fixtures.lisp: the helpers the TCP transport tests share.
;;;; They play one side of a connection by hand, so they can send what a
;;;; real peer never would.

(in-package #:splice-tests)

(defvar *compiled-by-a-stranger* :untouched
  "Set at compile time by the stranger's patch, so it changes only if the
member compiled that text")

;;; ---------------------------------------------------------------------
;;; Scratch files

(defun scratch-directory ()
  (let ((directory (merge-pathnames (format nil "splice-tcp-~a/"
                                            (random most-positive-fixnum (make-random-state t)))
                                    (uiop:temporary-directory))))
    (ensure-directories-exist directory)
    directory))

(defmacro with-scratch-directory ((directory) &body body)
  `(let ((,directory (scratch-directory)))
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,directory :validate t))))

(defun fresh-key (directory name)
  (splice/cluster:write-cluster-key (merge-pathnames name directory)))

(defun events-with (path event)
  "The entries of the log at PATH whose event is EVENT"
  (remove-if-not (lambda (entry) (eq event (getf entry :event))) (log-entries path)))

;;; ---------------------------------------------------------------------
;;; A production member, and a conductor played by hand

(defstruct (running-member (:constructor make-running-member (thread port)))
  (thread nil :read-only t)
  (port nil :read-only t))

(defun start-member (directory key-file &key (liveness (splice/cluster:make-liveness)))
  "The production member on a port the system chooses, run in a thread and
logging into DIRECTORY. The port is bound before the thread starts"
  (let ((listener (splice/cluster:open-member-listener :port 0)))
    (make-running-member
     (sb-thread:make-thread
      (lambda ()
        (splice/cluster:run-member listener
                                   :log-path (merge-pathnames "member.log" directory)
                                   :key-file key-file
                                   :liveness liveness))
      :name "test-member")
     (splice/cluster:member-listener-port listener))))

(defun member-ending (running-member)
  "What RUNNING-MEMBER's RUN-MEMBER returned, or :STILL-RUNNING after a minute"
  (sb-thread:join-thread (running-member-thread running-member)
                         :default :still-running :timeout 60))

(defun dial-by-hand (running-member key-file)
  "A conductor-side connection to RUNNING-MEMBER keyed by KEY-FILE, with no
writer thread: the test writes every frame itself"
  (let* ((socket (nth-value 1 (splice/cluster::connect-socket
                               "127.0.0.1" (running-member-port running-member) 60)))
         (stream (splice/cluster::socket-stream socket)))
    (splice/cluster::%make-connection socket stream
                                      (splice/cluster::read-cluster-key key-file)
                                      (splice/cluster::read-hello
                                       stream (splice/cluster::deadline-in 60))
                                      :conductor)))

(defun write-frame-by-hand (connection sequence text)
  "Write TEXT as frame SEQUENCE on CONNECTION, MACed with its key, whatever TEXT holds"
  (let ((body (sb-ext:string-to-octets text :external-format :utf-8))
        (stream (splice/cluster::connection-stream connection)))
    (write-sequence (sb-ext:string-to-octets
                     (format nil "~a ~d ~d~%"
                             (splice/cluster::hex-of
                              (splice/cluster::frame-mac connection "to-member" sequence body))
                             sequence (length body))
                     :external-format :ascii)
                    stream)
    (write-sequence body stream)
    (force-output stream)))

(defun write-line-by-hand (connection text)
  "Write TEXT and a newline on CONNECTION with no frame around it"
  (let ((stream (splice/cluster::connection-stream connection)))
    (write-sequence (sb-ext:string-to-octets (format nil "~a~%" text) :external-format :utf-8)
                    stream)
    (force-output stream)))

(defun hang-up (connection)
  (sb-bsd-sockets:socket-close (splice/cluster::connection-socket connection) :abort t))

(defun link-ending (connection)
  "How the member ended CONNECTION, as READ-FRAME sees it within a minute"
  (values (splice/cluster::read-frame connection (splice/cluster::deadline-in 60))))

(defstruct (hand-conductor (:constructor make-hand-conductor (connection)))
  (connection nil :read-only t)
  (lock (sb-thread:make-mutex :name "hand conductor") :read-only t)
  (stop-beats (sb-thread:make-semaphore :name "hand conductor beats") :read-only t)
  ;; mutable, under LOCK
  (next-sequence 0))

(defun send-by-hand (hand message)
  "Send MESSAGE as HAND's next frame. Safe beside HAND's heartbeat thread"
  (sb-thread:with-mutex ((hand-conductor-lock hand))
    (write-frame-by-hand (hand-conductor-connection hand)
                         (hand-conductor-next-sequence hand)
                         (splice/cluster::canonical-text message))
    (incf (hand-conductor-next-sequence hand))))

(defun start-beats-by-hand (hand)
  "A thread sending HAND's heartbeat every quarter second until STOP-BEATS-BY-HAND"
  (sb-thread:make-thread
   (lambda ()
     (loop until (sb-thread:wait-on-semaphore (hand-conductor-stop-beats hand) :timeout 1/4)
           do (send-by-hand hand '(:heartbeat))))
   :name "test-hand-beats"))

(defun stop-beats-by-hand (hand beats)
  (sb-thread:signal-semaphore (hand-conductor-stop-beats hand))
  (sb-thread:join-thread beats :default :hung :timeout 60))

(defun reply-by-hand (hand)
  "The member's next message other than a heartbeat. Otherwise the read's
outcome, :TIMED-OUT after a minute"
  (let ((deadline (splice/cluster::deadline-in 60)))
    (loop (multiple-value-bind (outcome message)
              (splice/cluster::read-frame (hand-conductor-connection hand) deadline)
            (cond ((not (eq outcome :message))
                   (return outcome))
                  ((not (eq :heartbeat (first message)))
                   (return message)))))))

(defun reply-of-kind-by-hand (hand kind)
  "The member's next message of KIND, skipping any other. Otherwise the read's
outcome, :TIMED-OUT after a minute"
  (let ((deadline (splice/cluster::deadline-in 60)))
    (loop (multiple-value-bind (outcome message)
              (splice/cluster::read-frame (hand-conductor-connection hand) deadline)
            (cond ((not (eq outcome :message))
                   (return outcome))
                  ((eq kind (first message))
                   (return message)))))))

(defun ending-by-hand (hand)
  "How the member ends HAND's link, skipping its messages: :CLOSED, or
:TIMED-OUT after a minute"
  (let ((deadline (splice/cluster::deadline-in 60)))
    (loop (let ((outcome (splice/cluster::read-frame (hand-conductor-connection hand) deadline)))
            (unless (eq outcome :message)
              (return outcome))))))

(defun stranger-prepare ()
  "A :PREPARE whose function text runs code when compiled"
  (list :prepare
        :spec (splice/cluster:spec-with-hash
               (probe-spec :new-text "(lambda (x)
  (macrolet ((m () (setf splice-tests::*compiled-by-a-stranger* :compiled) nil))
    (m))
  x)"))))

;;; ---------------------------------------------------------------------
;;; A production conductor, and members played by hand

(defun fake-member-server ()
  "A listening socket on a port the system chooses, whose connections take in
little before their reader must read"
  (let ((server (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-receive-buffer server) 4096)
    (splice/cluster::bind-and-listen server 0)
    server))

(defun free-port ()
  "A port nothing listens on: one the system chose, then closed"
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect (splice/cluster::bind-and-listen socket 0)
      (sb-bsd-sockets:socket-close socket))))

(defun member-id-of (server)
  "The member id a conductor dials to reach SERVER"
  (list "127.0.0.1" (nth-value 1 (sb-bsd-sockets:socket-name server))))

(defun start-stalled-member (server key-file)
  "A thread that accepts one conductor, says hello, and never reads. Returns
the connection so the test can close it"
  (sb-thread:make-thread
   (lambda ()
     (splice/cluster::accept-connection server (splice/cluster::read-cluster-key key-file)))
   :name "test-stalled-member"))

(defun close-stalled-member (stalled-thread)
  (let ((connection (sb-thread:join-thread stalled-thread :default :none :timeout 60)))
    (unless (eq connection :none)
      (splice/cluster::close-connections (list connection)))))

(defun start-vetoing-member (server key-file)
  "A thread that accepts one conductor, vetoes its :PREPARE, and reads until
the link ends. Returns the kinds it received, in order"
  (sb-thread:make-thread
   (lambda ()
     (let ((connection (splice/cluster::accept-connection
                        server (splice/cluster::read-cluster-key key-file))))
       (unwind-protect
            (loop for (outcome message) = (multiple-value-list
                                           (splice/cluster::read-frame connection :none))
                  while (eq outcome :message)
                  unless (eq :heartbeat (first message))
                    collect (first message)
                  when (eq :prepare (first message))
                    do (splice/cluster::queue-message connection '(:veto :reason "test")))
         (splice/cluster::close-connections (list connection)))))
   :name "test-vetoing-member"))

(defun start-mute-member (server key-file)
  "A thread that accepts one conductor, says hello, and reads every frame but
never sends one. Returns how its link ended and the kinds it received"
  (sb-thread:make-thread
   (lambda ()
     (let ((connection (splice/cluster::accept-connection
                        server (splice/cluster::read-cluster-key key-file))))
       (unwind-protect
            (loop for (outcome message) = (multiple-value-list
                                           (splice/cluster::read-frame
                                            connection (splice/cluster::deadline-in 60)))
                  while (eq outcome :message)
                  collect (first message) into kinds
                  finally (return (list outcome (remove-duplicates kinds))))
         (splice/cluster::close-connections (list connection)))))
   :name "test-mute-member"))

(defun start-silent-member (server)
  "A thread that accepts one conductor and never sends a byte. Returns how
the link ended: :CLOSED or :RESET, or :TIMED-OUT after a minute"
  (sb-thread:make-thread
   (lambda ()
     (let* ((socket (sb-bsd-sockets:socket-accept server))
            (stream (splice/cluster::socket-stream socket)))
       (unwind-protect
            (handler-case
                (loop (let ((octet (splice/cluster::read-octet
                                    stream (splice/cluster::deadline-in 60))))
                        (when (keywordp octet)
                          (return octet))))
              (stream-error () :reset))
         (sb-bsd-sockets:socket-close socket :abort t))))
   :name "test-silent-member"))

(defun big-spec ()
  "A spec larger than the send buffer plus a fake member's receive buffer, so
a member that never reads leaves its writer blocked"
  (let ((description (make-string (* 8 1024 1024) :initial-element #\x
                                                    :element-type 'base-char)))
    (loop for (key value) on (probe-spec) by #'cddr
          append (list key (if (eq key :description) description value)))))

(defun start-conductor (members directory key-file
                        &key (spec (big-spec)) (liveness (splice/cluster:make-liveness)))
  "A thread running the production conductor against MEMBERS, with its
default whole-run deadline. Returns its CLUSTER-FAILED outcome, or :FINISHED"
  (sb-thread:make-thread
   (lambda ()
     (handler-case
         (progn (splice/cluster:run-conductor spec members
                                              :log-path (merge-pathnames "conductor.log" directory)
                                              :key-file key-file
                                              :liveness liveness)
                :finished)
       (splice/cluster:cluster-failed (condition)
         (splice/cluster:cluster-failed-outcome condition))))
   :name "test-conductor"))
