;;;; migration.lisp: instance slot states, and class migration driven one
;;;; phase at a time on one thread. Fixtures, MIGRANT among them, are in
;;;; fixtures.lisp.

(in-package #:splice-tests)

(def-suite migration :in splice-tests)
(in-suite migration)

;;; ---------------------------------------------------------------------
;;; Instance slot states

(test slot-states-record-unbound-slots
  (let* ((instance (make-instance 'shape-probe :p 1))
         (states (splice::slot-states instance
                                      (splice::capture-class-shape 'shape-probe))))
    (is (equal '((p :bound 1) (q :bound 5) (r :unbound)) states))
    (is (equal '(p 1 q 5) (splice::bound-values states)))))

;;; ---------------------------------------------------------------------
;;; Class migration on one thread
;;; Each test drives the phase functions itself, against empty tables.

(test a-pre-existing-instance-migrates-forward-on-first-touch
  (with-migration-tables
    (let* ((o (make-instance 'migrant :dollars 20))
           (cp (migrant-patch))
           (ps (migrant-set 'forward-probe cp)))
      (splice::begin-class-canary ps cp)
      (is (eql 2000 (slot-value o 'cents)))
      (is (eql 20 (slot-value o 'dollars)))
      (is (= 1 (splice:migration-journal-count 'forward-probe))))))

(test rollback-restores-the-original-shape
  (with-migration-tables
    (let* ((o (make-instance 'migrant :dollars 20))
           (cp (migrant-patch))
           (ps (migrant-set 'shape-probe-set cp)))
      (splice::begin-class-canary ps cp)
      (slot-value o 'cents)
      (splice::rollback-class-patch ps cp)
      (is (equal '(dollars status note) (direct-slot-names 'migrant)))
      (is (eql 20 (slot-value o 'dollars)))
      (is-false (slot-exists-p o 'cents))
      (is (= 0 (splice:migration-journal-count 'shape-probe-set))))))

(test rollback-reverses-each-kind-of-instance
  (with-migration-tables
    (let* ((touched (make-instance 'migrant :dollars 20))
           (cp (migrant-patch))
           (ps (migrant-set 'kinds-probe cp)))
      (splice::begin-class-canary ps cp)
      (slot-value touched 'cents)
      (let ((new-born (make-migrant-routed ps :new))
            (old-born (make-migrant-routed ps :old :dollars 7)))
        (setf (slot-value new-born 'cents) 1500)
        (is (equal '(:journal-exact 1 :synthesized 1 :old-born-unchanged 1
                     :untouched 0 :failed 0 :slots-undone 0)
                   (splice::rollback-class-patch ps cp)))
        (is (eql 15 (slot-value new-born 'dollars)))
        (is (eql 7 (slot-value old-born 'dollars)))))))

(test promotion-applies-the-final-shape-and-keeps-the-journal
  (with-migration-tables
    (let* ((o (make-instance 'migrant :dollars 20))
           (cp (migrant-patch))
           (ps (migrant-set 'promote-probe cp)))
      (splice::begin-class-canary ps cp)
      (slot-value o 'cents)
      (splice::promote-class-patch ps cp)
      (is (equal '(status note cents) (direct-slot-names 'migrant)))
      (is (eql 2000 (slot-value o 'cents)))
      (is-false (slot-exists-p o 'dollars))
      (is (= 1 (splice:migration-journal-count 'promote-probe))))))

(test sealing-releases-the-journal
  (with-migration-tables
    (let* ((o (make-instance 'migrant :dollars 20))
           (cp (migrant-patch))
           (ps (migrant-set 'seal-probe cp)))
      (splice::begin-class-canary ps cp)
      (slot-value o 'cents)
      (splice::promote-class-patch ps cp)
      (is (= 1 (getf (first (splice::seal-class-patches ps)) :released)))
      (is (= 0 (splice:migration-journal-count 'seal-probe))))))

(test a-failed-forward-migration-arms-the-hard-trigger
  (with-migration-tables
    (let* ((o (make-instance 'migrant :dollars 20))
           (cp (migrant-patch :forward #'refuse-migration))
           (ps (migrant-set 'forward-failure-probe cp)))
      (splice::begin-class-canary ps cp)
      (signals splice::migration-failure (slot-value o 'cents))
      (is (eq :migration-failure (first (splice::patch-set-hard-trigger ps)))))))

(test a-failed-backward-migration-fails-the-rollback
  (with-migration-tables
    (let* ((cp (migrant-patch :backward #'refuse-migration))
           (ps (migrant-set 'backward-failure-probe cp)))
      (splice::begin-class-canary ps cp)
      (make-migrant-routed ps :new)
      (signals splice::rollback-failure (splice::rollback-class-patch ps cp)))))

(test a-class-held-by-an-unsealed-set-is-vetoed
  (with-migration-tables
    (let* ((o (make-instance 'migrant :dollars 20))
           (cp-a (migrant-patch))
           (a (migrant-set 'set-a cp-a))
           (cp-b (migrant-patch :add '((memo :initform :none)) :drop '()
                                :forward nil :backward nil)))
      (splice::begin-class-canary a cp-a)
      (slot-value o 'cents)
      (splice::promote-class-patch a cp-a)
      (is (eq :class-held
              (splice::patch-vetoed-contract
               (veto-of (lambda () (migrant-set 'set-b cp-b))))))
      (splice::seal-class-patches a)
      (is (eq :no-veto (veto-of (lambda () (migrant-set 'set-b cp-b))))))))

(test an-untouched-instance-is-left-alone-in-the-rollback-window
  (with-migration-tables
    (let* ((untouched (make-instance 'migrant :dollars 20))
           (cp (migrant-patch))
           (ps (migrant-set 'untouched-probe cp)))
      (splice::begin-class-canary ps cp)
      (open-backward-window ps cp)
      (is (eql 20 (slot-value untouched 'dollars)))
      (is (= 1 (getf (splice::rollback-class-patch ps cp) :untouched))))))

(test rollback-unbinds-a-slot-forward-migration-bound
  (with-migration-tables
    (let* ((o (make-instance 'migrant :dollars 20))
           (cp (migrant-patch :forward #'dollars-to-cents-noting))
           (ps (migrant-set 'unbound-probe cp)))
      (splice::begin-class-canary ps cp)
      (slot-value o 'cents)
      (splice::rollback-class-patch ps cp)
      (is-false (slot-boundp o 'note)))))

(test rollback-keeps-old-code-writes
  (with-migration-tables
    (let* ((o (make-instance 'migrant :dollars 20 :status :priced))
           (cp (migrant-patch))
           (ps (migrant-set 'old-write-probe cp)))
      (splice::begin-class-canary ps cp)
      (slot-value o 'cents)
      ;; an old-routed task invoices the order under the union shape
      (setf (slot-value o 'dollars) 18
            (slot-value o 'status) :invoiced)
      (is (= 0 (getf (splice::rollback-class-patch ps cp) :slots-undone)))
      (is (eql 18 (slot-value o 'dollars)))
      (is (eq :invoiced (slot-value o 'status))))))

(test a-backward-failure-on-a-traffic-thread-fails-the-rollback
  (with-migration-tables
    (let* ((cp (migrant-patch :backward (refuse-first-migration)))
           (ps (migrant-set 'traffic-failure-probe cp)))
      (splice::begin-class-canary ps cp)
      (let ((born (make-migrant-routed ps :new)))
        (open-backward-window ps cp)
        ;; a traffic thread touches it first and gets the failure
        (signals splice::migration-failure (slot-value born 'dollars))
        (signals splice::rollback-failure (splice::rollback-class-patch ps cp))))))

(test a-forward-failure-with-a-stopped-log-arms-and-signals
  (with-audit-log (path)
    (with-migration-tables
      (let* ((o (make-instance 'migrant :dollars 20))
             (cp (migrant-patch :forward #'refuse-migration))
             (ps (migrant-set 'stopped-log-probe cp)))
        (splice::begin-class-canary ps cp)
        (stop-audit-log)
        (signals splice::migration-failure (slot-value o 'cents))
        (is (eq :migration-failure (first (splice::patch-set-hard-trigger ps))))))))

(test rollback-undoes-a-slot-only-forward-migration-wrote
  (with-migration-tables
    (let* ((kept (make-instance 'migrant :dollars 20))
           (undone (make-instance 'migrant :dollars 30))
           (cp (migrant-patch :forward #'dollars-to-cents-noting))
           (ps (migrant-set 'undo-probe cp)))
      (splice::begin-class-canary ps cp)
      (slot-value kept 'cents)
      (slot-value undone 'cents)
      ;; old code writes one note after forward migration set both
      (setf (slot-value kept 'note) :later)
      (is (= 1 (getf (splice::rollback-class-patch ps cp) :slots-undone)))
      (is (eq :later (slot-value kept 'note)))
      (is-false (slot-boundp undone 'note)))))

;;; ---------------------------------------------------------------------
;;; Overlap and vetoes

(test a-class-with-subclasses-is-vetoed
  (let* ((cp (splice::make-class-patch :class-name 'shape-base :add-slots '(extra)))
         (ps (splice::make-patch-set :name 'subclass-probe :class-patches (list cp))))
    (is (eq :has-subclasses
            (splice:patch-vetoed-contract
             (veto-of (lambda () (splice::capture-old-class ps cp))))))))

(test the-registry-is-synchronized
  (is (sb-ext:hash-table-synchronized-p
       (splice::migration-state-registry splice::*migration-state*))))

(test a-shared-slot-stays-shared-through-canary-and-rollback
  (with-migration-tables
    (let* ((one (make-instance 'shared-probe))
           (two (make-instance 'shared-probe))
           (cp (splice::make-class-patch :class-name 'shared-probe :add-slots '(extra)))
           (ps (splice::make-patch-set :name 'shared-slot-probe :class-patches (list cp))))
      (splice::capture-old-class ps cp)
      (splice::begin-class-canary ps cp)
      (setf (slot-value one 'tally) 5)
      (splice::rollback-class-patch ps cp)
      (setf (slot-value two 'tally) 9)
      (is (eql 9 (slot-value one 'tally))))))

(test an-unknown-slot-option-is-vetoed
  (with-migration-tables
    (let ((cp (migrant-patch :add '((cents :initform 0 :frobnicate t)))))
      (is (eq :bad-slot-spec
              (splice:patch-vetoed-contract
               (veto-of (lambda () (migrant-set 'option-probe cp)))))))))

(test adding-an-existing-slot-without-dropping-it-is-vetoed
  (with-migration-tables
    (let ((cp (migrant-patch :add '((status :initform :fresh)) :drop '())))
      (is (eq :slot-conflict
              (splice:patch-vetoed-contract
               (veto-of (lambda () (migrant-set 'conflict-probe cp)))))))))

(test two-in-flight-sets-on-one-class-are-vetoed
  (with-patch-set-names (holder latecomer)
    (with-migration-tables
      (let ((holder (splice::make-patch-set :name 'holder
                                            :class-patches (list (migrant-patch))))
            (latecomer (splice::make-patch-set
                        :name 'latecomer
                        :class-patches (list (migrant-patch :add '((memo)) :drop '())))))
        (splice:register-patch-set holder)
        (is (eq :static-overlap
                (splice:patch-vetoed-contract
                 (veto-of (lambda () (splice:register-patch-set latecomer))))))))))

;;; ---------------------------------------------------------------------
;;; After promotion
;;; A straggler migrates on its first touch, and the forward audit logs a
;;; hash of the pre-state rather than its values.

(test promotion-migrates-an-untouched-instance-on-first-touch
  (with-migration-tables
    (let* ((untouched (make-instance 'migrant :dollars 20))
           (cp (migrant-patch))
           (ps (migrant-set 'straggler-probe cp)))
      (splice::begin-class-canary ps cp)
      (splice::promote-class-patch ps cp)
      (is (eql 2000 (slot-value untouched 'cents))))))

(test the-forward-audit-records-a-pre-state-hash
  (with-audit-log (path)
    (with-migration-tables
      (let* ((o (make-instance 'migrant :dollars 20))
             (cp (migrant-patch))
             (ps (migrant-set 'audit-probe cp)))
        (splice::begin-class-canary ps cp)
        (slot-value o 'cents)
        (let ((entry (find :instance-migration (log-entries path)
                           :key (lambda (e) (getf e :event)))))
          (is (= 64 (length (getf entry :pre-state-hash))))
          (is-false (getf entry :pre-state)))))))

(test sealing-migrates-every-straggler-and-retires-the-entry
  (with-migration-tables
    (let* ((untouched (make-instance 'migrant :dollars 20))
           (cp (migrant-patch))
           (ps (migrant-set 'heap-walk-probe cp)))
      (splice::begin-class-canary ps cp)
      (splice::promote-class-patch ps cp)
      (let ((counts (first (splice::seal-class-patches ps))))
        (is (<= 1 (getf counts :stragglers)))
        (is (= 0 (getf counts :failed))))
      (is (eq :untracked (splice::entry-for-class 'migrant)))
      (is (eql 2000 (slot-value untouched 'cents))))))

(test a-straggler-that-fails-at-sealing-keeps-the-entry
  (with-migration-tables
    (let* ((untouched (make-instance 'migrant :dollars 20))
           (cp (migrant-patch :forward #'refuse-migration))
           (ps (migrant-set 'failing-straggler-probe cp)))
      (declare (ignorable untouched))
      (splice::begin-class-canary ps cp)
      (splice::promote-class-patch ps cp)
      (is (plusp (getf (first (splice::seal-class-patches ps)) :failed)))
      (is (eq :promoted
              (splice::migration-entry-phase (splice::entry-for-class 'migrant)))))))

(test withdrawing-a-promoted-set-cancels-its-seal
  (with-patch-set-names (timer-probe)
    (let ((ps (splice::make-patch-set :name 'timer-probe :state :promoted)))
      (setf (gethash 'timer-probe splice::*patch-sets*) ps)
      (splice::with-set-lock (ps)
        (splice::schedule-seal ps 3600))
      (let ((timer (splice::patch-set-seal-timer ps)))
        (is (eq :forgotten (splice:withdraw-patch-set 'timer-probe)))
        (is (eq :none (splice::patch-set-seal-timer ps)))
        (is-false (member timer (sb-ext:list-all-timers)))))))

(test a-seal-timer-that-fires-after-unregistering-does-nothing
  (with-patch-set-names (late-timer-probe)
    (let ((ps (splice::make-patch-set :name 'late-timer-probe :state :promoted)))
      (is (eq :unregistered (splice::seal-when-quiet ps)))
      (is-false (splice::patch-set-sealed ps)))))
