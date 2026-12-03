;;;; lifecycle.lisp: operator handlers that re-enter the lifecycle from a
;;;; verdict or a rollback signal, and sealing, on live sets.

(in-package #:splice-tests)

(def-suite live-lifecycle :in integration)
(in-suite live-lifecycle)

;;; ---------------------------------------------------------------------
;;; Operator handlers re-entering the lifecycle

(test a-verdict-handler-can-freeze-after-a-pass
  (with-installed-set (ps (healthy-probe-set 'pass-then-freeze))
    (let* ((seen (list '()))
           (escaped (escaped-error
                     (lambda ()
                       (handler-bind ((splice:canary-verdict (freezing-handler ps seen)))
                         (drive-outcomes ps (lambda () (car seen))))))))
      (is (eq :none escaped) "~a escaped the report" escaped)
      (is (= 1 (length (car seen))))
      (is (eq :pass(splice:canary-verdict-direction (first (car seen)))))
      (is (search '(:canary-50 :canary-100 :frozen) (state-trail ps))
          "trail was ~s" (state-trail ps))
      (is (eq :frozen (splice:patch-set-state ps)))
      (is (eq :operator (first (splice::patch-set-freeze-reason ps)))))))

(test a-verdict-handler-can-freeze-after-a-reject
  (with-installed-set (ps (failing-probe-set 'reject-then-freeze))
    (let* ((seen (list '()))
           (escaped (escaped-error
                     (lambda ()
                       (handler-bind ((splice:canary-verdict (freezing-handler ps seen)))
                         (drive-tasks (lambda () (car seen))))))))
      (is (eq :none escaped) "~a escaped the task" escaped)
      (is (= 1 (length (car seen))))
      (is (eq :reject (splice:canary-verdict-direction (first (car seen)))))
      ;; the rollback was decided before the handler ran, and its thread
      ;; gives way to the freeze once the drain ends
      (join-lifecycle-threads ps)
      (is (search '(:canary-100 :rolling-back :frozen) (state-trail ps))
          "trail was ~s" (state-trail ps))
      (is (eq :frozen (splice:patch-set-state ps))))))

(test a-rollback-handler-can-freeze-an-operator-rollback
  (with-installed-set (ps (healthy-probe-set 'operator-rollback-then-freeze))
    (let* ((seen (list '()))
           (escaped (escaped-error
                     (lambda ()
                       (handler-bind ((splice:rollback-initiated (freezing-handler ps seen)))
                         (splice:roll-back ps :operator "unit-tests"))))))
      (is (eq :none escaped) "~a escaped roll-back" escaped)
      (is (= 1 (length (car seen))))
      (is (eq :operator (first (splice:rollback-initiated-trigger (first (car seen))))))
      (join-lifecycle-threads ps)
      (is (search '(:canary-50 :rolling-back :frozen) (state-trail ps))
          "trail was ~s" (state-trail ps))
      (is (eq :frozen (splice:patch-set-state ps))))))

(test a-verdict-handler-that-rolls-back-starts-one-rollback
  (with-installed-set (ps (failing-probe-set 'reject-then-roll-back))
    (let* ((returned (list '()))
           (escaped (escaped-error
                     (lambda ()
                       (handler-bind ((splice:canary-verdict
                                        (lambda (c)
                                          (declare (ignore c))
                                          (push (splice:roll-back ps :operator "unit-tests")
                                                (car returned)))))
                         (drive-tasks (lambda () (car returned))))))))
      (is (eq :none escaped) "~a escaped the task" escaped)
      (is (equal '(:no-change) (car returned)))
      (is (eq :rolled-back (splice:wait-for-state ps '(:rolled-back) :timeout 15)))
      (join-lifecycle-threads ps)
      (is (= 1 (count :rolling-back (state-trail ps)))
          "trail was ~s" (state-trail ps))
      (is (= 1 (count :restoring (state-trail ps)))
          "trail was ~s" (state-trail ps)))))

;;; ---------------------------------------------------------------------
;;; A declared set, end to end
;;; DEFPATCH-SET as a user writes it: declare, install, report outcomes,
;;; promote. The outcomes go through DRIVE-OUTCOMES, so the ramp passes on
;;; its budgets rather than on how fast this machine runs a multiply.

(test a-declared-set-ramps-and-promotes
  (let ((ps (declare-flat-rate-shipping)))
    (unwind-protect
         (progn
           (splice:install 'flat-rate-shipping)
           (drive-outcomes ps (lambda () (not (splice::canary-stage-p
                                               (splice:patch-set-state ps)))))
           (is (eq :promoted (splice:wait-for-state ps '(:promoted))))
           (is (search '(:canary-50 :canary-100 :promoting :swapping :promoted)
                       (state-trail ps))
               "trail was ~s" (state-trail ps))
           (is (= 5 (shipping-cost 1)))
           ;; the shim is gone: the name points at the new code itself
           (is (eq (splice::fn-patch-new-fn (first (splice::patch-set-fn-patches ps)))
                   (fdefinition 'shipping-cost))))
      (retire ps))))

;;; ---------------------------------------------------------------------
;;; :SPRT-STEP entries

(test sprt-step-entries-leave-the-lifecycle-alone
  (multiple-value-bind (plain plain-steps) (trail-and-steps 'steps-off nil)
    (multiple-value-bind (stepped steps) (trail-and-steps 'steps-on t)
      (is (= 0 plain-steps))
      (is (plusp steps))
      (is (equal plain stepped) "trails were ~s and ~s" plain stepped)
      (is (eq :promoted (car (last stepped)))))))

;;; ---------------------------------------------------------------------
;;; Sealing

(test a-sealed-set-cannot-be-rolled-back
  (let ((original (fdefinition 'lifecycle-probe)))
    (unwind-protect
         (with-installed-set (ps (healthy-probe-set 'promote-then-seal))
           (is (eq :promoting (splice:promote ps :operator "unit-tests")))
           (is (eq :promoted (splice:wait-for-state ps '(:promoted) :timeout 15)))
           (join-lifecycle-threads ps)
           (is (equal '(:canary-50 :promoting :swapping :promoted)
                      (last (state-trail ps) 4))
               "trail was ~s" (state-trail ps))
           (is (eq :sealed (splice:seal-patch ps :operator "unit-tests")))
           (signals splice:illegal-transition (splice:roll-back ps :operator "unit-tests"))
           (is (eq :promoted (splice:patch-set-state ps))))
      (setf (fdefinition 'lifecycle-probe) original))))

(test sealing-a-canarying-set-is-refused
  (with-installed-set (ps (healthy-probe-set 'seal-mid-canary))
    (signals splice:illegal-transition (splice:seal-patch ps :operator "unit-tests"))
    (is-false (splice::patch-set-sealed ps))
    (is (eq :canary-50 (splice:patch-set-state ps)))))

(test unfreezing-a-set-that-is-not-frozen-is-refused
  (with-installed-set (ps (healthy-probe-set 'unfreeze-unfrozen))
    (signals splice:illegal-transition (splice:unfreeze ps :resume :operator "unit-tests"))
    (is (eq :canary-50 (splice:patch-set-state ps)))))

(test an-unknown-unfreeze-decision-leaves-the-set-frozen
  (with-installed-set (ps (healthy-probe-set 'unfreeze-bad-decision))
    (splice:freeze ps "operator hold" :operator "unit-tests")
    (signals splice:illegal-transition (splice:unfreeze ps :sideways :operator "unit-tests"))
    (is (eq :frozen (splice:patch-set-state ps)))
    (is-true (splice::patch-set-freeze-reason ps))))

;;; ---------------------------------------------------------------------
;;; A task that fails before its body runs

(test a-refused-sample-audit-releases-its-pins
  "A sampled task whose audit write is refused leaves no pin counted and
reports no observation"
  (with-temp-log-path (path)
    (let ((log (splice:open-audit-log path)))
      (with-installed-set (ps (healthy-probe-set 'refused-sample))
        ;; a closed checkpoint fails the next write and latches the log
        (close (splice::audit-log-checkpoint log))
        (is (typep (escaped-error #'run-sampled-task) 'error))
        (is (= 0 (splice::patch-set-pinned-new ps)))
        (is (= 0 (splice::patch-set-pinned-old ps)))
        (is (= 0 (splice::canary-stage-observations (splice::patch-set-stage ps))))
        (is (= 0 (splice::control-ring-count (splice::patch-set-control-ring ps))))
        ;; retiring audits; with the latched log closed, those entries go unlogged
        (splice:close-audit-log)))))

;;; ---------------------------------------------------------------------
;;; Sampled tasks
;;; A :TASK-SAMPLE entry carries enough to re-derive the task's route
;;; offline. Twenty sampled tasks leave the control arm far short of the 30
;;; samples the latency test needs, so the stage can only be canarying.

(test a-task-sample-records-the-route-the-draw-gives
  (with-audit-log (path)
    (with-installed-set (ps (healthy-probe-set 'sampled-routes))
      (loop for n from 1 to 20
            do (splice:with-task (:id (* n splice::*task-sample-every*))
                 (funcall 'lifecycle-probe n)))
      (is (eq :canary-50 (splice:patch-set-state ps)))
      (let ((samples (remove :task-sample (log-entries path)
                             :key (lambda (entry) (getf entry :event))
                             :test-not #'eq)))
        (is (= 20 (length samples)))
        (is (every #'sampled-routes-match-the-draw-p samples))
        ;; every sample was checked: each logged one pin, in a canary stage
        (is (equal '(:canary-50)
                   (remove-duplicates
                    (loop for entry in samples
                          append (mapcar (lambda (pin) (getf pin :state))
                                         (getf entry :pins))))))))))

;;; ---------------------------------------------------------------------
;;; What a task's latency counts

(test a-task-latency-leaves-out-the-wait-to-release
  "A task whose pins wait on the set lock reports only its body's time"
  (with-installed-set (ps (healthy-probe-set 'lock-wait))
    (let* ((body-done (sb-thread:make-semaphore))
           (lock-held (sb-thread:make-semaphore))
           (holder (hold-set-lock-after ps body-done lock-held 0.2)))
      (splice:with-task (:id (old-routed-task-id ps))
        (sb-thread:signal-semaphore body-done)
        (sb-thread:wait-on-semaphore lock-held))
      (sb-thread:join-thread holder)
      (is (< (last-control-latency ps) 100)))))

;;; ---------------------------------------------------------------------
;;; Sealing on its own

(test a-promoted-set-seals-itself-when-its-window-ends
  (let* ((set (sealing-probe-set 'self-sealing))
         (straggler (make-instance 'live-migrant :dollars 20)))
    (with-installed-set (ps set)
      (is (eq :promoting (splice:promote ps :operator "integration-tests")))
      (is (eq :promoted (splice:wait-for-state ps '(:promoted) :timeout 15)))
      (join-lifecycle-threads ps)
      (is (eq :sealed (wait-for-seal ps 10)))
      (is (= 0 (splice:migration-journal-count 'self-sealing)))
      (is (eql 2000 (slot-value straggler 'cents))))))

(test automatic-sealing-waits-out-a-canary
  (with-installed-set (ps (sealing-probe-set 'patient-sealer))
    (with-installed-set (canary (healthy-probe-set 'blocking-canary))
      (is (eq :promoting (splice:promote ps :operator "integration-tests")))
      (is (eq :promoted (splice:wait-for-state ps '(:promoted) :timeout 15)))
      (join-lifecycle-threads ps)
      (sleep 2.5)
      (is-false (splice::patch-set-sealed ps))
      (roll-back-for-cleanup canary)
      (is (eq :sealed (wait-for-seal ps 10))))))
