;;;; cluster-tcp.lisp: the TCP transport over real loopback sockets. Each
;;;; test runs the production member or conductor in a thread of this image
;;;; and plays the other side by hand. Every wait has a deadline, so a hang
;;;; fails with a name.

(in-package #:splice-tests)

(def-suite cluster-tcp)
(in-suite cluster-tcp)

;;; ---------------------------------------------------------------------
;;; The member

(test a-member-listener-carries-its-port-and-refuses-a-taken-one
  (let ((listener (splice/cluster:open-member-listener :port 0)))
    (unwind-protect
         (let ((port (splice/cluster:member-listener-port listener)))
           (is (typep port '(integer 1 65535)))
           (handler-case
               (progn (splice/cluster:close-member-listener
                       (splice/cluster:open-member-listener :port port))
                      (fail "port ~d was bound twice" port))
             (splice/cluster:cluster-port-taken (condition)
               (is (= port (splice/cluster:cluster-port-taken-port condition))))))
      (splice/cluster:close-member-listener listener))))

(test a-member-refuses-frames-without-the-key-before-reading-them
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (stranger-key-file (fresh-key directory "stranger.key"))
           (running (start-member directory key-file)))
      (setf *compiled-by-a-stranger* :untouched)
      (let ((stranger (dial-by-hand running stranger-key-file)))
        (write-frame-by-hand stranger 0 (splice/cluster::canonical-text (stranger-prepare)))
        (is (eq :closed (link-ending stranger)))
        (hang-up stranger))
      (let ((unframed (dial-by-hand running stranger-key-file)))
        (write-line-by-hand unframed (prin1-to-string (stranger-prepare)))
        (is (eq :closed (link-ending unframed)))
        (hang-up unframed))
      (let ((conductor (dial-by-hand running key-file)))
        (write-frame-by-hand conductor 0 "(:BYE)")
        (is (eq :bye (member-ending running)))
        (hang-up conductor))
      (is (eq :untouched *compiled-by-a-stranger*))
      (is (equal '(:bad-mac :malformed-header)
                 (mapcar (lambda (entry) (getf entry :reason))
                         (events-with (merge-pathnames "member.log" directory)
                                      :cluster-connection-refused)))))))

(test a-member-audits-malformed-messages-and-carries-on
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (running (start-member directory key-file))
           (conductor (dial-by-hand running key-file)))
      (write-frame-by-hand conductor 0 "(:NO-SUCH-KIND)")
      (write-frame-by-hand conductor 1 "not a message")
      (write-frame-by-hand conductor 2 "(:BYE)")
      (is (eq :bye (member-ending running)))
      (hang-up conductor)
      (let ((log-path (merge-pathnames "member.log" directory)))
        (is (= 1 (length (events-with log-path :cluster-unknown-message))))
        (is (= 1 (length (events-with log-path :cluster-bad-message))))))))

(test a-member-refuses-a-replayed-frame
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (running (start-member directory key-file))
           (conductor (dial-by-hand running key-file)))
      (write-frame-by-hand conductor 0 "(:NO-SUCH-KIND)")
      (write-frame-by-hand conductor 0 "(:NO-SUCH-KIND)")
      (is (eq :bad-sequence (member-ending running)))
      (hang-up conductor))))

(test a-member-gives-up-on-a-silent-conductor-and-rolls-back
  "The hand conductor beats while the member prepares and commits, then falls
silent with the link open"
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (running (start-member directory key-file
                                  :liveness (splice/cluster:make-liveness
                                             :heartbeat-ticks 1 :silence-ticks 3)))
           (hand (make-hand-conductor (dial-by-hand running key-file)))
           (beats (start-beats-by-hand hand))
           (log-path (merge-pathnames "member.log" directory)))
      (unwind-protect
           (progn
             (send-by-hand hand (list :prepare :spec (splice/cluster:spec-with-hash (probe-spec))))
             (is (equal '(:prepared :name "PROTOCOL-PROBE-SET") (reply-by-hand hand)))
             (send-by-hand hand '(:commit))
             (is (equal '(:committed) (reply-by-hand hand)))
             (stop-beats-by-hand hand beats)
             (is (eq :closed (ending-by-hand hand)))
             (is (eq :conductor-silent (member-ending running)))
             (let ((ps (splice:find-patch-set 'protocol-probe-set)))
               (is (and ps (eq :rolled-back (splice:patch-set-state ps)))))
             (is (equal '((:running :conductor-silent))
                        (mapcar (lambda (entry) (list (getf entry :phase) (getf entry :cause)))
                                (events-with log-path :member-gave-up))))
             (is (equal '((:conductor-lost :cause :conductor-silent))
                        (mapcar (lambda (entry) (getf entry :trigger))
                                (events-with log-path :rollback-decision)))))
        (stop-beats-by-hand hand beats)
        (hang-up (hand-conductor-connection hand))
        (let ((ps (splice:find-patch-set 'protocol-probe-set)))
          (when ps
            (splice:wait-for-state ps '(:rolled-back :promoted :frozen))
            (splice:withdraw-patch-set 'protocol-probe-set)))))))

(test a-member-that-gives-up-while-preparing-withdraws-its-set
  "The hand conductor beats until the member has prepared, then falls silent
before :COMMIT"
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (running (start-member directory key-file
                                  :liveness (splice/cluster:make-liveness
                                             :heartbeat-ticks 1 :silence-ticks 3)))
           (hand (make-hand-conductor (dial-by-hand running key-file)))
           (beats (start-beats-by-hand hand))
           (log-path (merge-pathnames "member.log" directory)))
      (unwind-protect
           (progn
             (send-by-hand hand (list :prepare :spec (splice/cluster:spec-with-hash (probe-spec))))
             (is (equal '(:prepared :name "PROTOCOL-PROBE-SET") (reply-by-hand hand)))
             (stop-beats-by-hand hand beats)
             (is (eq :closed (ending-by-hand hand)))
             (is (eq :conductor-silent (member-ending running)))
             (is (null (splice:find-patch-set 'protocol-probe-set)))
             (is (equal '((:preparing :conductor-silent))
                        (mapcar (lambda (entry) (list (getf entry :phase) (getf entry :cause)))
                                (events-with log-path :member-gave-up))))
             (is (equal '("PROTOCOL-PROBE-SET")
                        (mapcar (lambda (entry) (string (getf entry :patch-set)))
                                (events-with log-path :member-withdrew-set)))))
        (stop-beats-by-hand hand beats)
        (hang-up (hand-conductor-connection hand))
        (splice:withdraw-patch-set 'protocol-probe-set)))))

(test a-member-that-gives-up-after-reporting-still-logs-it
  "The member has sent its :FINAL and waits for :BYE when the hand conductor falls silent"
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (running (start-member directory key-file
                                  :liveness (splice/cluster:make-liveness
                                             :heartbeat-ticks 1 :silence-ticks 3)))
           (hand (make-hand-conductor (dial-by-hand running key-file)))
           (beats (start-beats-by-hand hand))
           (log-path (merge-pathnames "member.log" directory)))
      (unwind-protect
           (progn
             (send-by-hand hand (list :prepare :spec (splice/cluster:spec-with-hash (probe-spec))))
             (is (equal '(:prepared :name "PROTOCOL-PROBE-SET") (reply-by-hand hand)))
             (send-by-hand hand '(:commit))
             (is (equal '(:committed) (reply-by-hand hand)))
             (send-by-hand hand '(:rollback))
             (is (equal '(:terminal :state :rolled-back) (reply-of-kind-by-hand hand :terminal)))
             (send-by-hand hand '(:report))
             (let ((final (reply-of-kind-by-hand hand :final)))
               (is (consp final))
               (is (eq :rolled-back (getf (rest final) :state)))
               (is (eq :intact (getf (rest final) :chain))))
             (stop-beats-by-hand hand beats)
             (is (eq :closed (ending-by-hand hand)))
             (is (eq :conductor-silent (member-ending running)))
             (is (equal '((:reporting :conductor-silent))
                        (mapcar (lambda (entry) (list (getf entry :phase) (getf entry :cause)))
                                (events-with log-path :member-gave-up))))
             (is (splice:verify-audit-chain log-path)))
        (stop-beats-by-hand hand beats)
        (hang-up (hand-conductor-connection hand))
        (let ((ps (splice:find-patch-set 'protocol-probe-set)))
          (when ps
            (splice:wait-for-state ps '(:rolled-back :promoted :frozen))
            (splice:withdraw-patch-set 'protocol-probe-set)))))))

(test wire-text-reads-back-as-it-was-sent
  (flet ((round-trip (message)
           (splice/cluster::message-of-text
            (sb-ext:string-to-octets (splice/cluster::canonical-text message)
                                     :external-format :utf-8))))
    (let ((spec (splice/cluster:spec-with-hash (probe-spec))))
      (is (equal (list :prepare :spec spec) (round-trip (list :prepare :spec spec))))
      (is (equal '(:final :state :promoted :reversal nil) (round-trip '(:final :state :promoted :reversal nil)))))
    (is (eq :unreadable (round-trip '(:health :state :canary-5 :n 1 :llr-milli t))))))
;;; ---------------------------------------------------------------------
;;; The cluster key

(test the-key-file-must-be-private-and-long-enough
  (with-scratch-directory (directory)
    (let ((key-file (fresh-key directory "cluster.key"))
          (short-file (merge-pathnames "short.key" directory)))
      (is (= 64 (length (splice/cluster::read-cluster-key key-file))))
      (signals splice/cluster:cluster-file-refused
        (splice/cluster:write-cluster-key key-file))
      (sb-posix:chmod (uiop:native-namestring key-file) #o644)
      (signals splice/cluster:cluster-file-refused
        (splice/cluster::read-cluster-key key-file))
      (signals splice/cluster:cluster-file-refused
        (splice/cluster::read-cluster-key (merge-pathnames "missing.key" directory)))
      (splice/cluster:write-cluster-key short-file)
      (with-open-file (out short-file :direction :output :if-exists :supersede)
        (write-string "too short" out))
      (sb-posix:chmod (uiop:native-namestring short-file) #o600)
      (signals splice/cluster:cluster-file-refused
        (splice/cluster::read-cluster-key short-file)))))

;;; ---------------------------------------------------------------------
;;; The conductor

(test a-stalled-member-does-not-hold-up-the-others
  "The stalled member is first, so its blocked write would hold the vetoing
one's :PREPARE back if writes shared a lock. The veto arrives only if they don't"
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (stalled-server (fake-member-server))
           (vetoing-server (fake-member-server))
           (stalled (start-stalled-member stalled-server key-file))
           (vetoing (start-vetoing-member vetoing-server key-file))
           (conductor (start-conductor (list (member-id-of stalled-server)
                                             (member-id-of vetoing-server))
                                       directory key-file)))
      (unwind-protect
           (progn
             (is (eq :aborted (sb-thread:join-thread conductor :default :hung :timeout 300)))
             (is (equal '(:prepare :bye)
                        (sb-thread:join-thread vetoing :default :hung :timeout 60))))
        (close-stalled-member stalled)
        (sb-bsd-sockets:socket-close stalled-server)
        (sb-bsd-sockets:socket-close vetoing-server)))))

(test a-conductor-gives-up-on-a-member-stuck-past-the-phase-deadline
  "The stalled member never reads or answers; the silence limit is long, so
the preparing deadline is what ends the run"
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (stalled-server (fake-member-server))
           (stalled (start-stalled-member stalled-server key-file))
           (conductor (start-conductor
                       (list (member-id-of stalled-server)) directory key-file
                       :liveness (splice/cluster:make-liveness
                                  :heartbeat-ticks 1 :silence-ticks 600
                                  :conductor-deadlines '(:preparing 2 :committing 2
                                                         :running 2 :reporting 2)))))
      (unwind-protect
           (progn
             (is (eq :aborted (sb-thread:join-thread conductor :default :hung :timeout 300)))
             (is (equal '((:preparing :phase-deadline))
                        (mapcar (lambda (entry) (list (getf entry :phase) (getf entry :cause)))
                                (events-with (merge-pathnames "conductor.log" directory)
                                             :cluster-member-lost)))))
        (close-stalled-member stalled)
        (sb-bsd-sockets:socket-close stalled-server)))))

(test a-run-deadline-shorter-than-the-phases-is-refused
  (let ((liveness (splice/cluster:make-liveness)))
    (is (= 1170 (splice/cluster::default-run-seconds liveness)))
    (signals error (splice/cluster::check-run-seconds 1109 liveness))
    (signals error (splice/cluster::check-run-seconds :forever liveness))
    (finishes (splice/cluster::check-run-seconds 1110 liveness))
    ;; A missing key file signals CLUSTER-FILE-REFUSED, so only the deadline
    ;; check can signal a SIMPLE-ERROR here.
    (signals simple-error (splice/cluster:run-conductor (probe-spec) '(("127.0.0.1" 1))
                                                 :deadline-seconds 900
                                                 :key-file #p"/nonexistent/cluster.key"))))

(test a-conductor-past-its-run-deadline-stops-the-cluster
  "Without sockets: while ticks arrive, a phase deadline always ends the run
first, so only a deadline already passed reaches this branch"
  (let* ((wire (make-test-wire))
         (conductor (splice/cluster:make-conductor :adapter wire)))
    (splice/cluster:conductor-add-member conductor :a)
    (splice/cluster:conductor-ship conductor (probe-spec))
    (handler-case
        (progn (splice/cluster::finish-cluster conductor (splice/cluster::deadline-in 0)
                                               #p"conductor.log")
               (fail "the run finished past its deadline"))
      (splice/cluster:cluster-failed (condition)
        (is (eq :timed-out (splice/cluster:cluster-failed-outcome condition)))))
    (is (eq :stopped (splice/cluster:conductor-phase conductor)))
    (is (eq :timed-out (splice/cluster:conductor-stop-cause conductor)))
    (is (equal '(:bye) (first (test-wire-seen wire))))))

(test a-conductor-that-cannot-reach-a-member-fails-and-closes-the-others
  "The first member listens; nothing listens on the second's port"
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (log-path (merge-pathnames "conductor.log" directory))
           (listening-server (fake-member-server))
           (listening (start-mute-member listening-server key-file))
           (unreachable-id (list "127.0.0.1" (free-port))))
      (unwind-protect
           (progn
             (handler-case
                 (progn (splice/cluster:run-conductor (probe-spec)
                                                      (list (member-id-of listening-server)
                                                            unreachable-id)
                                                      :log-path log-path
                                                      :key-file key-file
                                                      :dial-seconds 1)
                        (fail "the conductor ran without reaching every member"))
               (splice/cluster:cluster-failed (condition)
                 (is (eq :member-unreachable (splice/cluster:cluster-failed-outcome condition)))
                 (let ((failure (splice/cluster:cluster-failed-failure condition)))
                   (is (equal unreachable-id (splice/cluster:member-failure-member-id failure)))
                   (is (typep (splice/cluster:member-failure-condition failure)
                              'sb-bsd-sockets:socket-error)))))
             (is (equal (list unreachable-id)
                        (mapcar (lambda (entry) (getf entry :member))
                                (events-with log-path :cluster-member-unreachable))))
             (is (equal '(:closed ())
                        (sb-thread:join-thread listening :default '(:hung ()) :timeout 120))))
        (sb-bsd-sockets:socket-close listening-server)))))

(test a-conductor-fails-on-a-member-that-sends-no-hello
  "The first member says hello; the second accepts and says nothing, so the
hello wait runs out"
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (log-path (merge-pathnames "conductor.log" directory))
           (hello-server (fake-member-server))
           (hello (start-mute-member hello-server key-file))
           (silent-server (fake-member-server))
           (silent (start-silent-member silent-server))
           (silent-id (member-id-of silent-server)))
      (unwind-protect
           (progn
             (handler-case
                 (progn (splice/cluster:run-conductor (probe-spec)
                                                      (list (member-id-of hello-server) silent-id)
                                                      :log-path log-path
                                                      :key-file key-file)
                        (fail "the conductor ran without a hello from every member"))
               (splice/cluster:cluster-failed (condition)
                 (is (eq :member-silent-at-hello (splice/cluster:cluster-failed-outcome condition)))
                 (let ((failure (splice/cluster:cluster-failed-failure condition)))
                   (is (equal silent-id (splice/cluster:member-failure-member-id failure)))
                   (is (eq :timed-out (splice/cluster:hello-missing-reason
                                       (splice/cluster:member-failure-condition failure)))))))
             (is (equal (list silent-id)
                        (mapcar (lambda (entry) (getf entry :member))
                                (events-with log-path :cluster-member-silent-at-hello))))
             (is (member (sb-thread:join-thread silent :default :hung :timeout 120)
                         '(:closed :reset)))
             (is (equal '(:closed ())
                        (sb-thread:join-thread hello :default '(:hung ()) :timeout 120))))
        (sb-bsd-sockets:socket-close hello-server)
        (sb-bsd-sockets:socket-close silent-server)))))

(test a-conductor-gives-up-on-a-silent-member
  "The mute member reads every frame but never answers, so only silence can end the run"
  (with-scratch-directory (directory)
    (let* ((key-file (fresh-key directory "cluster.key"))
           (mute-server (fake-member-server))
           (mute (start-mute-member mute-server key-file))
           (conductor (start-conductor (list (member-id-of mute-server)) directory key-file
                                       :spec (probe-spec)
                                       :liveness (splice/cluster:make-liveness
                                                  :heartbeat-ticks 1 :silence-ticks 3))))
      (unwind-protect
           (progn
             (is (eq :aborted (sb-thread:join-thread conductor :default :hung :timeout 300)))
             (is (equal (list (list (member-id-of mute-server) :preparing :silent))
                        (mapcar (lambda (entry)
                                  (list (getf entry :member) (getf entry :phase) (getf entry :cause)))
                                (events-with (merge-pathnames "conductor.log" directory)
                                             :cluster-member-lost))))
             (destructuring-bind (ending kinds)
                 (sb-thread:join-thread mute :default '(:hung ()) :timeout 120)
               (is (eq :closed ending))
               (is (member :prepare kinds))
               (is (member :heartbeat kinds))))
        (sb-bsd-sockets:socket-close mute-server)))))
