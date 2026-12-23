;;;; protocol.lisp: the cluster protocol with no transport.
;;;; just the spec hash and the pure conductor step. Fixtures are in
;;;; cluster-fixtures.lisp.

(in-package #:splice-tests)

(def-suite cluster-protocol :in splice-tests)
(in-suite cluster-protocol)

;;; ---------------------------------------------------------------------
;;; The spec

(test spec-hash-ignores-printer-settings
  (let ((plain (splice/cluster:spec-hash (probe-spec))))
    (let ((*package* (find-package :splice-tests))
          (*print-case* :downcase)
          (*print-base* 16)
          (*print-radix* t)
          (*print-pretty* t))
      (is (equal plain (splice/cluster:spec-hash (probe-spec)))))))

(test spec-hash-ignores-string-element-type
  (flet ((spec-with-text (element-type)
           (probe-spec :new-text (coerce "(lambda (x) x)"
                                         `(simple-array ,element-type (*))))))
    (is (equal (splice/cluster:spec-hash (spec-with-text 'base-char))
               (splice/cluster:spec-hash (spec-with-text 'character))))))

(test spec-hash-covers-every-field-but-the-hash
  (let ((spec (probe-spec)))
    (is (equal (splice/cluster:spec-hash spec)
               (splice/cluster:spec-hash (splice/cluster:spec-with-hash spec))))
    (is (not (equal (splice/cluster:spec-hash spec)
                    (splice/cluster:spec-hash (probe-spec :ramp '(50 100))))))
    (is (not (equal (splice/cluster:spec-hash spec)
                    (splice/cluster:spec-hash
                     (probe-spec :new-text "(lambda (x) x)")))))))

(test a-tampered-spec-is-refused-before-anything-is-read
  (let ((spec (splice/cluster:spec-with-hash (probe-spec))))
    (setf (getf spec :stage-limit) 1)
    (unwind-protect
         (progn
           (signals error (splice/cluster:build-patch-set spec))
           (is (null (splice:find-patch-set 'protocol-probe-set))))
      (splice:withdraw-patch-set 'protocol-probe-set))))

;;; ---------------------------------------------------------------------
;;; The pure step

(test every-member-prepared-starts-commit
  (multiple-value-bind (cluster effects) (shipped-cluster :a :b)
    (is (eq :preparing (splice/cluster::cluster-phase cluster)))
    (is (equal '(:a :b) (mapcar #'first (sends effects))))
    (is (equal '(:cluster-prepare) (audit-kinds effects)))
    (multiple-value-bind (half none) (stepped cluster '(:a (:prepared :name "P")))
      (is (eq :preparing (splice/cluster::cluster-phase half)))
      (is (null none))
      (multiple-value-bind (both commits) (stepped half '(:b (:prepared :name "P")))
        (is (eq :committing (splice/cluster::cluster-phase both)))
        (is (equal '((:a (:commit)) (:b (:commit))) (sends commits)))))))

(test a-veto-aborts-the-cluster
  (multiple-value-bind (cluster effects)
      (stepped (shipped-cluster :a :b) '(:b (:veto :reason "no")))
    (is (eq :aborted (splice/cluster::cluster-phase cluster)))
    (is (equal '((:a (:bye)) (:b (:bye))) (sends effects)))
    (is (equal '(:cluster-abort) (audit-kinds effects)))))

(test an-abort-during-commit-rolls-back-before-bye
  (multiple-value-bind (committing effects)
      (stepped (shipped-cluster :a :b)
               '(:a (:prepared :name "P"))
               '(:b (:prepared :name "P")))
    (declare (ignore effects))
    (multiple-value-bind (cluster abort)
        (stepped committing '(:b (:veto :reason "contract failed")))
      (is (eq :aborted (splice/cluster::cluster-phase cluster)))
      (is (equal '((:a (:rollback)) (:b (:rollback)) (:a (:bye)) (:b (:bye)))
                 (sends abort))))))

(test the-pooled-llr-rolls-back-once
  (multiple-value-bind (cluster effects)
      (stepped (running-cluster :a :b)
               ;; 2.7 + 2.7 crosses log 200 (5.298); A's later 3.0 must send nothing more
               '(:a (:health :state :canary-5 :fraction 5 :n 200 :llr-milli 2700))
               '(:b (:health :state :canary-5 :fraction 5 :n 200 :llr-milli 2700))
               '(:a (:health :state :canary-5 :fraction 5 :n 400 :llr-milli 3000)))
    (is (eq :running (splice/cluster::cluster-phase cluster)))
    (is (equal '((:a (:rollback)) (:b (:rollback))) (sends effects)))
    (is (= 1 (count :cluster-rollback (audit-kinds effects))))))

(test health-reports-log-odds-a-stage-change-keeps
  (let* ((ps (observe-new-errors (starved-stage-set 10) 3))
         (before (getf (rest (splice/cluster::health-message ps)) :llr-milli)))
    (splice::with-set-lock (ps) (splice::enter-stage ps 0))
    (is (/= 0 before))
    (is (= before (getf (rest (splice/cluster::health-message ps)) :llr-milli)))))

(test a-member-rolling-back-rolls-back-the-cluster
  (multiple-value-bind (cluster effects)
      (stepped (running-cluster :a :b)
               '(:a (:health :state :rolling-back :fraction 0 :n 50 :llr-milli 10)))
    (declare (ignore cluster))
    (is (equal '((:a (:rollback)) (:b (:rollback))) (sends effects)))
    (is (eq :member-local-reject
            (getf (cddr (find :audit effects :key #'first)) :trigger)))))

(test a-stalled-member-rolls-back-the-cluster
  (multiple-value-bind (cluster effects)
      (stepped (running-cluster :a :b) '(:a (:stalled :state :canary-25)))
    (is (eq :running (splice/cluster::cluster-phase cluster)))
    (is (equal '((:a (:rollback)) (:b (:rollback))) (sends effects)))
    (is (eq :member-stalled
            (getf (cddr (find :audit effects :key #'first)) :trigger)))))

(test terminal-members-are-asked-for-reports-then-told-bye
  (multiple-value-bind (reporting effects)
      (stepped (running-cluster :a :b)
               '(:a (:terminal :state :promoted))
               '(:b (:terminal :state :promoted)))
    (is (eq :reporting (splice/cluster::cluster-phase reporting)))
    (is (equal '((:a (:report)) (:b (:report))) (sends effects)))
    (multiple-value-bind (done last)
        (stepped reporting
                 '(:b (:final :state :promoted :reversal nil))
                 '(:a (:final :state :promoted :reversal nil)))
      (is (eq :done (splice/cluster::cluster-phase done)))
      (is (equal '((:a (:bye)) (:b (:bye))) (sends last)))
      (is (equal '(:cluster-final) (audit-kinds last)))
      (is (equal '((:member :a :state :promoted :reversal nil)
                   (:member :b :state :promoted :reversal nil))
                 (splice/cluster::cluster-finals done))))))

(test a-gone-member-dies-or-aborts
  (multiple-value-bind (running effects) (stepped (running-cluster :a :b) '(:a (:gone)))
    (is (equal '(:member :a :state :died)
               (first (splice/cluster::cluster-finals running))))
    (is (equal '((:a (:rollback)) (:b (:rollback))) (sends effects)))
    (is (equal '((:member-gone :a))
               (mapcar (lambda (fields) (list (getf fields :trigger) (getf fields :member)))
                       (audits-of :cluster-rollback effects)))))
  (is (eq :aborted (splice/cluster::cluster-phase
                    (stepped (shipped-cluster :a :b) '(:a (:gone)))))))

(test strangers-change-nothing
  (multiple-value-bind (cluster effects) (shipped-cluster :a)
    (declare (ignore effects))
    (multiple-value-bind (same audits)
        (stepped cluster '(:z (:prepared :name "P")) '(:a (:wibble)))
      (is (eq cluster same))
      (is (equal '(:cluster-unknown-member :cluster-unknown-message)
                 (audit-kinds audits))))))

(test malformed-messages-change-nothing
  (let ((cluster (running-cluster :a :b)))
    (multiple-value-bind (same audits)
        (stepped cluster
                 '(:a :not-a-message)
                 '(:a (:health :state :canary-5 :n 10 :odd))
                 '(:a (:health :state :canary-5 :n 10)))
      (is (eq cluster same))
      (is (equal '(:cluster-bad-message :cluster-bad-message :cluster-bad-message)
                 (audit-kinds audits))))))

(test a-stop-during-commit-rolls-back-before-bye
  (multiple-value-bind (committing effects)
      (stepped (shipped-cluster :a :b) '(:a (:prepared :name "P")) '(:b (:prepared :name "P")))
    (declare (ignore effects))
    (multiple-value-bind (stopped stop) (splice/cluster::step-stop committing :timed-out)
      (is (eq :stopped (splice/cluster::cluster-phase stopped)))
      (is (eq :timed-out (splice/cluster::cluster-stop-cause stopped)))
      (is (equal '((:a (:rollback)) (:b (:rollback)) (:a (:bye)) (:b (:bye)))
                 (sends stop)))
      (is (equal '(:cluster-stop) (audit-kinds stop))))))

(test a-stop-while-preparing-says-bye-without-rolling-back
  (multiple-value-bind (stopped stop) (splice/cluster::step-stop (shipped-cluster :a) :timed-out)
    (is (eq :stopped (splice/cluster::cluster-phase stopped)))
    (is (equal '((:a (:bye))) (sends stop)))))

(test a-stop-after-a-rollback-sends-no-second-one
  (let ((rolled-back (stepped (running-cluster :a :b) '(:a (:stalled :state :canary-25)))))
    (multiple-value-bind (stopped stop) (splice/cluster::step-stop rolled-back :receive-failed)
      (declare (ignore stopped))
      (is (equal '((:a (:bye)) (:b (:bye))) (sends stop))))))

(test a-stop-after-the-end-changes-nothing
  (let ((aborted (stepped (shipped-cluster :a) '(:a (:veto :reason "no")))))
    (multiple-value-bind (same effects) (splice/cluster::step-stop aborted :timed-out)
      (is (eq aborted same))
      (is (null effects))))
  (signals error (splice/cluster::step-stop (splice/cluster::empty-cluster
                                             0.01d0 0.05d0 (splice/cluster:make-liveness))
                                            :timed-out)))

(test the-conductor-sends-with-its-lock-released
  (let* ((watch (make-lock-watch))
         (conductor (splice/cluster:make-conductor :adapter watch)))
    (setf (lock-watch-conductor watch) conductor)
    (splice/cluster:conductor-add-member conductor :a)
    (splice/cluster:conductor-add-member conductor :b)
    (splice/cluster:conductor-ship conductor (probe-spec))
    (splice/cluster:conductor-receive conductor :a '(:veto :reason "no"))
    (is (= 4 (length (lock-watch-held watch))))
    (is (notany #'identity (lock-watch-held watch)))))

;;; ---------------------------------------------------------------------
;;; Conductor liveness, driven by tick events

(test a-silent-member-is-lost-after-the-silence-limit
  (let ((running (running-cluster-with (short-liveness) :a :b)))
    (multiple-value-bind (quiet effects) (ticked running 6 :beating '(:b))
      (is (null (audits-of :cluster-member-lost effects)))
      (is (equal '(:a :b :a :b :a :b) (mapcar #'first (sends effects))))
      (multiple-value-bind (lost loss) (ticked quiet 1 :beating '(:b))
        (is (eq :running (splice/cluster::cluster-phase lost)))
        (is (equal '((:member :a :phase :running :cause :silent))
                   (audits-of :cluster-member-lost loss)))
        (is (equal '(:cluster-member-lost :cluster-rollback) (audit-kinds loss)))
        (is (equal '((:member-gone :a))
                   (mapcar (lambda (fields) (list (getf fields :trigger) (getf fields :member)))
                           (audits-of :cluster-rollback loss))))
        (is (equal '((:a (:rollback)) (:b (:rollback))) (sends loss)))
        (is (equal '(:a) (drops loss)))
        (is (equal '(:member :a :state :died)
                   (first (splice/cluster::cluster-finals lost))))
        (multiple-value-bind (later beats) (ticked lost 4 :beating '(:b))
          (declare (ignore later))
          (is (equal '(:b :b) (mapcar #'first (sends beats))))
          (is (null (audits-of :cluster-member-lost beats))))))))

(test a-silent-member-aborts-a-prepare
  (multiple-value-bind (aborted effects) (ticked (shipped-cluster-with (short-liveness) :a :b) 7)
    (is (eq :aborted (splice/cluster::cluster-phase aborted)))
    (is (equal '(:cluster-member-lost :cluster-abort) (audit-kinds effects)))
    (is (equal '((:member :a :reason :silent)) (audits-of :cluster-abort effects)))
    (is (equal '(:a) (drops effects)))
    (is (equal '((:a (:bye)) (:b (:bye)))
               (remove '(:heartbeat) (sends effects) :key #'second :test #'equal)))))

(test a-member-behind-at-the-phase-deadline-is-lost
  (let ((half (stepped (shipped-cluster-with (short-liveness) :a :b)
                       '(:a (:prepared :name "P")))))
    (multiple-value-bind (waiting effects) (ticked half 10 :beating '(:a :b))
      (is (eq :preparing (splice/cluster::cluster-phase waiting)))
      (is (null (audits-of :cluster-member-lost effects)))
      (multiple-value-bind (aborted loss) (ticked waiting 1 :beating '(:a :b))
        (is (eq :aborted (splice/cluster::cluster-phase aborted)))
        (is (equal '((:member :b :phase :preparing :cause :phase-deadline))
                   (audits-of :cluster-member-lost loss)))
        (is (equal '(:b) (drops loss)))))))

(test heartbeats-keep-a-slow-running-phase-going-until-its-deadline
  "The running phase outlasts the silence limit many times over while both
members beat, then its deadline loses both and the cluster asks for reports"
  (let ((running (running-cluster-with (short-liveness) :a :b)))
    (multiple-value-bind (slow effects) (ticked running 40 :beating '(:a :b))
      (is (eq :running (splice/cluster::cluster-phase slow)))
      (is (null (audits-of :cluster-member-lost effects)))
      (is (= 40 (count '(:heartbeat) (sends effects) :key #'second :test #'equal)))
      (multiple-value-bind (reporting loss) (ticked slow 1 :beating '(:a :b))
        (is (eq :reporting (splice/cluster::cluster-phase reporting)))
        (is (equal '((:member :a :phase :running :cause :phase-deadline)
                     (:member :b :phase :running :cause :phase-deadline))
                   (audits-of :cluster-member-lost loss)))
        (is (equal '(:member-gone)
                   (mapcar (lambda (fields) (getf fields :trigger))
                           (audits-of :cluster-rollback loss))))))))

(test a-member-gone-after-the-others-promoted-still-rolls-back-once
  "A promoted member answers the rollback with :CONTINUE, so the broadcast is safe"
  (multiple-value-bind (cluster effects)
      (stepped (running-cluster :a :b :c)
               '(:b (:terminal :state :promoted))
               '(:a (:gone))
               '(:c (:gone)))
    (is (eq :reporting (splice/cluster::cluster-phase cluster)))
    (is (= 1 (length (audits-of :cluster-rollback effects))))
    (is (equal '((:a (:rollback)) (:b (:rollback)) (:c (:rollback))
                 (:a (:report)) (:b (:report)) (:c (:report)))
               (sends effects)))))

(test a-tick-changes-nothing-before-ship-or-after-the-end
  (let ((idle (splice/cluster::step-add-member
               (splice/cluster::empty-cluster 0.01d0 0.05d0 (short-liveness)) :a))
        (aborted (stepped (shipped-cluster-with (short-liveness) :a) '(:a (:veto :reason "no")))))
    (dolist (cluster (list idle aborted))
      (multiple-value-bind (same effects) (ticked cluster 50)
        (is (eq cluster same))
        (is (null effects))))))

(test a-member-heartbeat-is-heard-and-changes-nothing-else
  (let ((quiet (ticked (running-cluster-with (short-liveness) :a) 3)))
    (multiple-value-bind (heard effects) (stepped quiet '(:a (:heartbeat)))
      (is (null effects))
      (is (= 0 (splice/cluster::member-view-silent-ticks
                (splice/cluster::find-view heard :a))))
      (is (eq :running (splice/cluster::cluster-phase heard))))))

;;; ---------------------------------------------------------------------
;;; Member liveness, driven by tick events

(test the-contact-follows-the-conductors-messages
  (let ((liveness (short-liveness)))
    (is (eq :awaiting-prepare (splice/cluster::contact-phase (contact-after liveness))))
    (is (eq :preparing (splice/cluster::contact-phase
                        (contact-after liveness :prepare :heartbeat :rollback))))
    (is (eq :running (splice/cluster::contact-phase (contact-after liveness :prepare :commit))))
    (is (eq :reporting (splice/cluster::contact-phase
                        (contact-after liveness :prepare :commit :rollback :report))))
    (is (eq :ended (splice/cluster::contact-phase
                    (contact-after liveness :prepare :commit :report :bye))))
    (is (eq :ended (splice/cluster::contact-phase (contact-after liveness :prepare :bye))))))

(test a-member-gives-up-on-a-silent-conductor
  (let ((running (contact-after (short-liveness) :prepare :commit)))
    (multiple-value-bind (quiet effects) (contact-ticked running 6)
      (is (eq :running (splice/cluster::contact-phase quiet)))
      (is (equal '((:heartbeat) (:heartbeat) (:heartbeat)) (contact-sends effects)))
      (multiple-value-bind (gave-up give-up) (contact-ticked quiet 1)
        (is (eq :gave-up (splice/cluster::contact-phase gave-up)))
        (is (eq :conductor-silent (splice/cluster::contact-cause gave-up)))
        (is (equal '((:hang-up)
                     (:audit :member-gave-up :phase :running :cause :conductor-silent))
                   give-up))
        (multiple-value-bind (same none) (contact-ticked gave-up 20 :beating t)
          (is (eq gave-up same))
          (is (null none)))))))

(test heartbeats-keep-a-member-going-until-its-phase-deadline
  (let ((running (contact-after (short-liveness) :prepare :commit)))
    (multiple-value-bind (slow effects) (contact-ticked running 50 :beating t)
      (is (eq :running (splice/cluster::contact-phase slow)))
      (is (notany (lambda (effect) (eq :hang-up (first effect))) effects))
      (multiple-value-bind (gave-up give-up) (contact-ticked slow 1 :beating t)
        (is (eq :phase-deadline (splice/cluster::contact-cause gave-up)))
        (is (equal '(:hang-up) (first give-up)))))))

(test a-member-whose-link-ends-gives-up-unless-told-bye
  (let ((running (contact-after (short-liveness) :prepare :commit)))
    (multiple-value-bind (gave-up effects) (splice/cluster::step-contact-lost running :closed)
      (is (eq :closed (splice/cluster::contact-cause gave-up)))
      (is (equal '((:hang-up) (:audit :member-gave-up :phase :running :cause :closed))
                 effects))))
  (let ((ended (contact-after (short-liveness) :prepare :commit :bye)))
    (multiple-value-bind (same effects) (splice/cluster::step-contact-lost ended :closed)
      (is (eq ended same))
      (is (null effects)))))

(test a-member-that-gives-up-hangs-up-and-finishes-with-its-cause
  (let* ((recorder (make-hang-up-recorder))
         (cluster-member (splice/cluster:make-member :adapter recorder
                                                     :liveness (short-liveness))))
    (splice/cluster:member-heard cluster-member '(:prepare :spec ()))
    (dotimes (index 6)
      (is (eq :preparing (splice/cluster:member-tick cluster-member))))
    (is (= 0 (hang-up-recorder-hang-ups recorder)))
    (is (eq :gave-up (splice/cluster:member-tick cluster-member)))
    (is (eq :gave-up (splice/cluster:member-tick cluster-member)))
    (is (= 1 (hang-up-recorder-hang-ups recorder)))
    (is (equal '((:heartbeat) (:heartbeat) (:heartbeat)) (hang-up-recorder-sent recorder)))
    (is (eq :conductor-silent (splice/cluster:member-finish cluster-member)))))

(defun prepared-member ()
  "A member under the short liveness that has prepared the probe spec"
  (let ((cluster-member (splice/cluster:make-member :adapter (make-hang-up-recorder)
                                                    :liveness (short-liveness)))
        (prepare (list :prepare :spec (splice/cluster:spec-with-hash (probe-spec)))))
    (splice/cluster:member-heard cluster-member prepare)
    (splice/cluster:member-receive cluster-member prepare)
    cluster-member))

(test a-member-that-gives-up-while-preparing-withdraws-its-set
  (unwind-protect
       (let ((cluster-member (prepared-member)))
         (is (eq :registered (splice:patch-set-state
                              (splice:find-patch-set 'protocol-probe-set))))
         (dotimes (index 7)
           (splice/cluster:member-tick cluster-member))
         (is (eq :gave-up (splice/cluster::member-contact-phase cluster-member)))
         (is (eq :conductor-silent (splice/cluster:member-finish cluster-member)))
         (is (null (splice:find-patch-set 'protocol-probe-set))))
    (splice:withdraw-patch-set 'protocol-probe-set)))

(test a-member-told-bye-while-preparing-withdraws-its-set
  (unwind-protect
       (let ((cluster-member (prepared-member)))
         (splice/cluster:member-heard cluster-member '(:bye))
         (splice/cluster:member-receive cluster-member '(:bye))
         (is (eq :bye (splice/cluster:member-finish cluster-member)))
         (is (null (splice:find-patch-set 'protocol-probe-set))))
    (splice:withdraw-patch-set 'protocol-probe-set)))

(test a-set-registered-after-the-member-finished-is-withdrawn
  "The worker is held inside the compile while the member is told bye and
finishes, then let go, so its registration lands after MEMBER-FINISH"
  (let* ((recorder (make-hang-up-recorder))
         (cluster-member (splice/cluster:make-member :adapter recorder
                                                     :liveness (short-liveness)))
         (prepare (list :prepare :spec (splice/cluster:spec-with-hash
                                        (probe-spec :new-text "(lambda (x) (hold-at-compile-gate x))"))))
         (gate (make-compile-gate))
         (worker :none))
    (unwind-protect
         (progn
           (splice/cluster:member-heard cluster-member prepare)
           (setf worker (sb-thread:make-thread
                         (lambda ()
                           (let ((*compile-gate* gate))
                             (splice/cluster:member-receive cluster-member prepare)))
                         :name "test-member-worker"))
           (is (sb-thread:wait-on-semaphore (compile-gate-entered gate) :timeout 60))
           (splice/cluster:member-heard cluster-member '(:bye))
           (is (eq :bye (splice/cluster:member-finish cluster-member)))
           (sb-thread:signal-semaphore (compile-gate-release gate))
           (is (eq :prepare (sb-thread:join-thread worker :default :hung :timeout 60)))
           (is (null (splice:find-patch-set 'protocol-probe-set)))
           (is (eq :none (splice/cluster::member-patch-set cluster-member)))
           (is (null (hang-up-recorder-sent recorder))))
      (sb-thread:signal-semaphore (compile-gate-release gate))
      (splice:withdraw-patch-set 'protocol-probe-set))))

(test a-late-set-is-refused-by-an-ended-contact
  (let* ((ps (splice::make-patch-set :name 'protocol-probe-set))
         (ended (contact-after (short-liveness) :prepare :bye)))
    (multiple-value-bind (same effects) (splice/cluster::step-contact-prepared ended ps)
      (is (eq ended same))
      (is (equal (list (list :audit :member-refused-late-set
                             :patch-set 'protocol-probe-set :phase :ended)
                       (list :withdraw ps))
                 effects)))
    (multiple-value-bind (holding effects)
        (splice/cluster::step-contact-prepared (contact-after (short-liveness) :prepare) ps)
      (is (eq ps (splice/cluster::contact-patch-set holding)))
      (is (equal '((:prepared :name "PROTOCOL-PROBE-SET")) (contact-sends effects))))))

(test withdrawing-leaves-an-installed-set-alone
  (let ((ps (splice/cluster:build-patch-set
             (splice/cluster:spec-with-hash (probe-spec :new-text "(lambda (x) x)")))))
    (unwind-protect
         (progn
           (splice:install ps)
           (is (eq :not-registered (splice::withdraw-registered-set ps)))
           (is (eq ps (splice:find-patch-set 'protocol-probe-set))))
      (splice:roll-back ps :operator "withdraw test")
      (splice:wait-for-state ps '(:rolled-back :frozen))
      (splice:withdraw-patch-set 'protocol-probe-set))))

(test a-withdrawn-set-refuses-every-transition
  (let ((ps (splice/cluster:build-patch-set
             (splice/cluster:spec-with-hash (probe-spec :new-text "(lambda (x) x)")))))
    (unwind-protect
         (progn
           (is (eq :withdrawn (splice::withdraw-registered-set ps)))
           (is (eq :withdrawn (splice:patch-set-state ps)))
           (is (null (splice:find-patch-set 'protocol-probe-set)))
           (signals splice:illegal-transition (splice:install ps))
           (signals splice:illegal-transition (splice:freeze ps "withdrawn test"))
           (signals splice:illegal-transition (splice:unfreeze ps :resume))
           (signals splice:illegal-transition (splice:roll-back ps))
           (signals splice:illegal-transition (splice:promote ps))
           (signals splice:illegal-transition (splice:seal-patch ps))
           (is (eq :not-registered (splice::withdraw-registered-set ps)))
           (is (eq :withdrawn (splice:patch-set-state ps))))
      (splice:withdraw-patch-set 'protocol-probe-set))))

(test every-finished-or-frozen-state-is-settled
  (dolist (state '(:rolled-back :promoted :vetoed :withdrawn :frozen))
    (is-true (splice::settled-state-p state)))
  (dolist (state '(:registered :canary-25 :promoting :rolling-back))
    (is-false (splice::settled-state-p state))))

(defun vetoed-probe-set ()
  "The probe set, registered and then vetoed"
  (let ((ps (splice/cluster:build-patch-set
             (splice/cluster:spec-with-hash (probe-spec :new-text "(lambda (x) x)")))))
    (handler-case (splice::veto ps :test-veto "vetoed by the test")
      (splice:patch-vetoed () ps))))

(test a-vetoed-set-ends-the-terminal-watch
  "Unsettled, the watch would wait 120 seconds and send :STALLED"
  (let* ((recorder (make-hang-up-recorder))
         (cluster-member (splice/cluster:make-member :adapter recorder
                                                     :liveness (short-liveness)))
         (ps (vetoed-probe-set))
         (watcher :none))
    (unwind-protect
         (progn
           (is (eq :vetoed (splice::wait-until-state ps #'splice::settled-state-p :timeout 0)))
           (setf watcher (sb-thread:make-thread
                          (lambda () (splice/cluster::watch-for-terminal cluster-member ps))
                          :name "test-terminal-watch"))
           (is (eq :vetoed (sb-thread:join-thread watcher :default :hung :timeout 60)))
           (is (null (hang-up-recorder-sent recorder))))
      (is (eq :forgotten (splice:withdraw-patch-set 'protocol-probe-set))))))

(test a-report-with-no-set-held-says-so
  (let* ((recorder (make-hang-up-recorder))
         (cluster-member (splice/cluster:make-member :adapter recorder
                                                     :liveness (short-liveness))))
    (is (eq :report (splice/cluster:member-receive cluster-member '(:report))))
    (is (equal '((:final :state :no-set)) (hang-up-recorder-sent recorder)))))

(test a-withdrawn-sets-report-does-not-wait
  (let* ((cluster-member (prepared-member))
         (ps (splice/cluster::member-patch-set cluster-member))
         (reporter :none))
    (unwind-protect
         (progn
           (is (eq :withdrawn (splice::withdraw-registered-set ps)))
           (is (eq :withdrawn (splice::wait-until-state
                               ps #'splice::settled-state-p :timeout 0)))
           (setf reporter (sb-thread:make-thread
                           (lambda () (splice/cluster:member-receive cluster-member '(:report)))
                           :name "test-member-reporter"))
           (is (eq :report (sb-thread:join-thread reporter :default :hung :timeout 60)))
           (is (eq :withdrawn
                   (getf (rest (find :final (hang-up-recorder-sent
                                             (splice/cluster::member-adapter cluster-member))
                                     :key #'first))
                         :state))))
      (splice:withdraw-patch-set 'protocol-probe-set))))

(defun unwind-probe-set (ps)
  "Roll PS back if a test let it install, then forget it"
  (unless (member (splice:patch-set-state ps) '(:registered :withdrawn))
    (splice:roll-back ps :operator "test cleanup")
    (splice:wait-for-state ps '(:rolled-back :frozen)))
  (splice:withdraw-patch-set 'protocol-probe-set))

(defun committed-sent-p (cluster-member)
  (find :committed (hang-up-recorder-sent (splice/cluster::member-adapter cluster-member))
        :key #'first))

(test a-commit-after-the-member-finished-installs-nothing
  "The member holds its set when told bye, so finishing withdraws it, and a
commit still queued behind must not install it"
  (let* ((cluster-member (prepared-member))
         (ps (splice/cluster::member-patch-set cluster-member))
         (old-probe (fdefinition 'protocol-probe)))
    (unwind-protect
         (progn
           (splice/cluster:member-heard cluster-member '(:bye))
           (is (eq :bye (splice/cluster:member-finish cluster-member)))
           (is (eq :commit (splice/cluster:member-receive cluster-member '(:commit))))
           (is (eq :withdrawn (splice:patch-set-state ps)))
           (is (eq old-probe (fdefinition 'protocol-probe)))
           (is (not (committed-sent-p cluster-member))))
      (unwind-probe-set ps))))

(test a-commit-queued-behind-a-held-prepare-installs-nothing
  "The worker is held inside the compile while the member is told bye and
finishes, then let go, and takes the queued commit after the prepare"
  (let* ((cluster-member (splice/cluster:make-member :adapter (make-hang-up-recorder)
                                                     :liveness (short-liveness)))
         (prepare (list :prepare :spec (splice/cluster:spec-with-hash
                                        (probe-spec :new-text "(lambda (x) (hold-at-compile-gate x))"))))
         (old-probe (fdefinition 'protocol-probe))
         (gate (make-compile-gate))
         (worker :none))
    (unwind-protect
         (progn
           (splice/cluster:member-heard cluster-member prepare)
           (splice/cluster:member-heard cluster-member '(:commit))
           (setf worker (sb-thread:make-thread
                         (lambda ()
                           (let ((*compile-gate* gate))
                             (list (splice/cluster:member-receive cluster-member prepare)
                                   (splice/cluster:member-receive cluster-member '(:commit)))))
                         :name "test-member-worker"))
           (is (sb-thread:wait-on-semaphore (compile-gate-entered gate) :timeout 60))
           (splice/cluster:member-heard cluster-member '(:bye))
           (is (eq :bye (splice/cluster:member-finish cluster-member)))
           (sb-thread:signal-semaphore (compile-gate-release gate))
           (is (equal '(:prepare :commit) (sb-thread:join-thread worker :default :hung :timeout 60)))
           (is (eq :none (splice/cluster::member-patch-set cluster-member)))
           (is (null (splice:find-patch-set 'protocol-probe-set)))
           (is (eq old-probe (fdefinition 'protocol-probe)))
           (is (not (committed-sent-p cluster-member))))
      (sb-thread:signal-semaphore (compile-gate-release gate))
      (splice:withdraw-patch-set 'protocol-probe-set))))

(test a-second-prepare-is-refused-and-the-first-set-kept
  (let* ((first-set (splice::make-patch-set :name 'protocol-probe-set))
         (second-set (splice::make-patch-set :name 'second-probe-set))
         (holding (splice/cluster::step-contact-prepared
                   (contact-after (short-liveness) :prepare) first-set)))
    (multiple-value-bind (same effects) (splice/cluster::step-contact-prepared holding second-set)
      (is (eq holding same))
      (is (equal (list (list :audit :member-refused-second-prepare
                             :held 'protocol-probe-set :phase :preparing)
                       (list :withdraw second-set))
                 effects)))
    (multiple-value-bind (same effects) (splice/cluster::step-contact-second-prepare holding)
      (is (eq holding same))
      (is (equal '((:audit :member-refused-second-prepare
                    :held protocol-probe-set :phase :preparing))
                 effects)))))

(test a-member-keeps-its-first-set-through-a-second-prepare
  (let* ((cluster-member (prepared-member))
         (first-set (splice/cluster::member-patch-set cluster-member))
         (again (list :prepare :spec (splice/cluster:spec-with-hash
                                      (probe-spec :new-text "(lambda (x) x)")))))
    (unwind-protect
         (progn
           (splice/cluster:member-heard cluster-member again)
           (is (eq :prepare (splice/cluster:member-receive cluster-member again)))
           (is (eq first-set (splice/cluster::member-patch-set cluster-member)))
           (is (eq first-set (splice:find-patch-set 'protocol-probe-set)))
           (is (eq :registered (splice:patch-set-state first-set)))
           (is (= 1 (count :prepared (hang-up-recorder-sent
                                      (splice/cluster::member-adapter cluster-member))
                           :key #'first))))
      (splice:withdraw-patch-set 'protocol-probe-set))))

(test a-member-refuses-to-send-what-the-wire-cannot-carry
  (let* ((recorder (make-hang-up-recorder))
         (cluster-member (splice/cluster:make-member :adapter recorder)))
    (signals error (splice/cluster::member-reply cluster-member '(:final :chain-ok t)))
    (signals error (splice/cluster::member-reply cluster-member '(:health :llr 0.5)))
    (is (null (hang-up-recorder-sent recorder)))))

(test liveness-settings-refuse-a-missing-deadline
  (signals error (splice/cluster:make-liveness :heartbeat-ticks 30 :silence-ticks 30))
  (signals error (splice/cluster:make-liveness :conductor-deadlines '(:preparing 10)))
  (signals error (splice/cluster:make-liveness :member-deadlines '(:running 0))))

;;; ---------------------------------------------------------------------
;;; Waiting for the end

(test waiting-for-the-end-wakes-when-the-cluster-ends
  (let* ((conductor (splice/cluster:make-conductor :adapter (make-test-wire)))
         (started (sb-thread:make-semaphore :name "waiter started"))
         (waiter nil))
    (splice/cluster:conductor-add-member conductor :a)
    (splice/cluster:conductor-ship conductor (probe-spec))
    (setf waiter (sb-thread:make-thread
                  (lambda ()
                    (sb-thread:signal-semaphore started)
                    (splice/cluster:conductor-wait-for-end
                     conductor (splice/cluster::deadline-in 600)))
                  :name "test-waiter"))
    (is (sb-thread:wait-on-semaphore started :timeout 60))
    (splice/cluster:conductor-receive conductor :a '(:veto :reason "no"))
    (is (eq :aborted (sb-thread:join-thread waiter :default :hung :timeout 60)))))

(test waiting-for-the-end-stops-at-its-deadline
  (let ((conductor (splice/cluster:make-conductor :adapter (make-test-wire))))
    (splice/cluster:conductor-add-member conductor :a)
    (splice/cluster:conductor-ship conductor (probe-spec))
    (is (eq :timed-out (splice/cluster:conductor-wait-for-end
                        conductor (splice/cluster::deadline-in 0))))
    (is (eq :timed-out (splice/cluster:conductor-wait-for-end
                        conductor (splice/cluster::deadline-in 1/100))))))

(test the-shipped-spec-carries-the-conductors-error-rates
  (let* ((wire (make-test-wire))
         (conductor (splice/cluster:make-conductor :adapter wire
                                                   :alpha 0.001d0 :beta 0.1d0)))
    (splice/cluster:conductor-add-member conductor :m1)
    (splice/cluster:conductor-ship conductor (probe-spec))
    (let ((spec (getf (rest (cdr (wire-take wire))) :spec)))
      (is (= 1000 (getf spec :alpha-ppm)))
      (is (= 100000 (getf spec :beta-ppm)))
      (unwind-protect
           (let ((ps (splice/cluster:build-patch-set spec)))
             (is (= 0.001d0 (splice::patch-set-alpha ps)))
             (is (= 0.1d0 (splice::patch-set-beta ps))))
        (splice:withdraw-patch-set 'protocol-probe-set)))))
