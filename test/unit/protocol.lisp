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
      (splice:unregister-patch-set 'protocol-probe-set))))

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
  (let ((running (stepped (running-cluster :a :b) '(:a (:gone)))))
    (is (equal '(:member :a :state :died)
               (first (splice/cluster::cluster-finals running)))))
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
        (splice:unregister-patch-set 'protocol-probe-set)))))
