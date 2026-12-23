;;;; fixtures.lisp: the integration suite's root suite and every fixture its
;;;; tests share. Test files hold only suites and tests.
;;;;
;;;;   sbcl --non-interactive --eval '(require :asdf)' \
;;;;        --eval '(asdf:load-asd (truename "splice.asd"))' \
;;;;        --eval '(asdf:test-system "splice/integration-tests")'
;;;;
;;;; These tests install real patch sets and drive tasks through them, so
;;;; rollback and promotion threads run and some tests wait on them. They
;;;; share the unit suite's package and fixtures but not its root suite, so
;;;; (asdf:test-system "splice") stays unit only. From a REPL,
;;;; (fiveam:run! 'splice-tests::integration) runs everything here.

(in-package #:splice-tests)

(def-suite integration :description "Integration tests for splice: live sets.")

;;; ---------------------------------------------------------------------
;;; Live sets
;;; Each test installs a set over LIFECYCLE-PROBE and retires it
;;; afterwards, which puts the original function back.

(defun lifecycle-probe (x) x)

(defun failing-probe-set (name)
  "Every task canaries and every canary fails, so the one-sample error test
rejects within a few observations."
  (let ((ps (fn-patch-set name 'lifecycle-probe
                          (lambda (x) (error "canary broke on ~a" x)))))
    (setf (splice::patch-set-ramp ps) '(100)
          (splice::patch-set-runtime-contract-interval ps) 0)
    ps))

(defun healthy-probe-set (name)
  "Two stages, so passing the first enters the second rather than starting
a promotion thread. A 4x smallest effect keeps the budget near 360."
  (let ((ps (fn-patch-set name 'lifecycle-probe (lambda (x) x))))
    (setf (splice::patch-set-ramp ps) '(50 100)
          (splice::patch-set-min-effect ps) 3d0
          (splice::patch-set-runtime-contract-interval ps) 0)
    ps))

;;; ---------------------------------------------------------------------
;;; Installing and retiring

(defun join-lifecycle-threads (ps)
  "Wait for PS's rollback and promotion threads, if any are running."
  (let ((names (list (format nil "splice-rollback-~a" (splice:patch-set-name ps))
                     (format nil "splice-promote-~a" (splice:patch-set-name ps)))))
    (dolist (thread (sb-thread:list-all-threads))
      (when (member (sb-thread:thread-name thread) names :test #'equal)
        (sb-thread:join-thread thread :default nil)))))

(defun roll-back-for-cleanup (ps)
  (if (eq :frozen (splice:patch-set-state ps))
      (splice:unfreeze ps :rollback :operator "unit-tests")
      (splice:roll-back ps :operator "unit-tests"))
  (splice:wait-for-state ps '(:rolled-back) :timeout 15)
  (join-lifecycle-threads ps))

(defun retire (ps)
  "Restore whatever PS replaced and drop it from the registry."
  (join-lifecycle-threads ps)
  (unless (or (splice::finished-p ps)
              (eq :registered (splice:patch-set-state ps)))
    (roll-back-for-cleanup ps))
  (splice:withdraw-patch-set (splice:patch-set-name ps)))

(defmacro with-installed-set ((var form) &body body)
  "Register and install the set FORM makes, bind it to VAR for BODY, and
retire it whatever happened."
  `(let ((,var ,form))
     (unwind-protect (progn (splice:register-patch-set ,var)
                            (splice:install ,var)
                            ,@body)
       (retire ,var))))

;;; ---------------------------------------------------------------------
;;; Real tasks

(defun drive-tasks (done-p &key (limit 2000))
  "Run probe tasks until DONE-P returns true or LIMIT tasks have run."
  (loop for id from 1 to limit
        until (funcall done-p)
        do (splice:with-task (:id id :swallow-errors t)
             (funcall 'lifecycle-probe id))))

;;; ---------------------------------------------------------------------
;;; Healthy outcomes
;;; A task's latency is wall-clock time, so a healthy set driven by real
;;; tasks passes its latency test only most of the time: at a stage below
;;; 100 the threshold is the control p95, and a canary with the same code
;;; crosses it at the same rate, plus the shim's cost and the machine's
;;; noise. A test whose claim needs a pass reports its outcomes itself,
;;; through REPORT-OUTCOME as WITH-TASK does, at one fixed latency. No canary
;;; observation then exceeds the threshold, so the stage passes on its budget
;;; every time. Tests whose sets fail on errors still run real tasks, since an
;;; error reject does not depend on timing.

(defun drive-outcomes (ps done-p &key (limit 100000))
  "Report a healthy 1 ms outcome to PS for task ids 1 to LIMIT, each on the
route its id draws, until DONE-P returns true. A stage scores nothing until
the null ring holds *NULL-RING-SIZE* control outcomes, so LIMIT leaves room
for that before any stage budget."
  (loop for id from 1 to limit
        until (funcall done-p)
        do (splice:report-outcome ps (splice::pin-route ps id) nil 1d0)))

;;; ---------------------------------------------------------------------
;;; Operator handlers

(defun escaped-error (thunk)
  "The error THUNK lets escape, or :NONE when it returns."
  (handler-case (progn (funcall thunk) :none)
    (error (e) e)))

(defun freezing-handler (ps seen)
  "A handler that records its condition in the cons SEEN and freezes PS."
  (lambda (c)
    (push c (car seen))
    (splice:freeze ps "operator handler" :operator "unit-tests")))

(defun choosing (restart seen)
  "Handler that pushes the decision onto (car SEEN) and invokes RESTART."
  (lambda (c)
    (push c (car seen))
    (funcall restart c)))

(defun canary-ended-p (ps)
  (lambda () (not (splice::canary-stage-p (splice:patch-set-state ps)))))

(defun timeout-probe-set (name)
  "Healthy set whose first outcome times the stage out."
  (let ((ps (healthy-probe-set name)))
    (setf (splice::patch-set-stage-limit ps) 1)
    ps))

;;; ---------------------------------------------------------------------
;;; A declared set
;;; DEFPATCH-SET as a user writes it, over SHIPPING-COST.

(defun shipping-cost (weight-kg)
  (* 4 weight-kg))

(defun declare-flat-rate-shipping ()
  "Declare and register FLAT-RATE-SHIPPING, and return the set."
  (splice:defpatch-set flat-rate-shipping
      (:description "Flat rate for parcels under 2 kg"
       :ramp '(50 100)
       :min-effect 3d0)
    (:function shipping-cost
     (lambda (weight-kg)
       (if (< weight-kg 2) 5 (* 4 weight-kg))))
    (:contract never-negative
     :check (lambda () (<= 0 (funcall (splice:new 'shipping-cost) 1)))))
  (splice:find-patch-set 'flat-rate-shipping))

;;; ---------------------------------------------------------------------
;;; Audit and sampling

(defun trail-and-steps (name audit-steps-p)
  "Drive a healthy set NAME through its canary with :SPRT-STEP entries on
when AUDIT-STEPS-P. Returns its state trail and how many steps it logged"
  (with-audit-log (path)
    (with-installed-set (ps (healthy-probe-set name))
      (let ((splice::*audit-sprt-steps* audit-steps-p))
        (drive-outcomes ps (lambda () (not (splice::canary-stage-p
                                            (splice:patch-set-state ps))))))
      (splice:wait-for-state ps '(:promoted) :timeout 15)
      (join-lifecycle-threads ps)
      (values (state-trail ps)
              (count :sprt-step (log-entries path)
                     :key (lambda (entry) (getf entry :event)))))))

(defun run-sampled-task ()
  "Run one probe task whose id is sampled, so it writes a :task-sample entry"
  (splice:with-task (:id splice::*task-sample-every*)
    (funcall 'lifecycle-probe 1)))

(defun sampled-routes-match-the-draw-p (entry)
  "True when every canary pin in the :TASK-SAMPLE ENTRY took the route the
deterministic draw gives its task"
  (every (lambda (pin)
           (eq (getf pin :route)
               (splice::draw-route (getf entry :task) (getf pin :patch-set)
                                   (getf pin :fraction))))
         (remove-if-not (lambda (pin) (splice::canary-stage-p (getf pin :state)))
                        (getf entry :pins))))

;;; ---------------------------------------------------------------------
;;; Task latency

(defun old-routed-task-id (ps)
  "First task id that draws :old on PS at every stage below 100"
  (loop for id from 1
        when (= 99 (splice::routing-draw id (splice:patch-set-name ps)))
          return id))

(defun last-control-latency (ps)
  "The latency of PS's most recent control observation"
  (let ((ring (splice::patch-set-control-ring ps)))
    (aref (splice::control-ring-latencies ring)
          (mod (1- (splice::control-ring-head ring))
               (splice::control-ring-size ring)))))

(defun hold-set-lock-after (ps signal held seconds)
  "Start a thread that waits on SIGNAL, takes PS's lock, signals HELD and
keeps the lock for SECONDS. Returns the thread"
  (sb-thread:make-thread
   (lambda ()
     (sb-thread:wait-on-semaphore signal)
     (splice::with-set-lock (ps)
       (sb-thread:signal-semaphore held)
       (sleep seconds)))))

;;; ---------------------------------------------------------------------
;;; A live cluster
;;; The test wire it runs over is in unit/cluster-fixtures.lisp.

(defun drive-probe-task (cluster-member id)
  "Run one task over PROTOCOL-PROBE while CLUSTER-MEMBER's set canaries
sending its health every tenth task, otherwise wait a moment"
  (let ((ps (splice/cluster::member-patch-set cluster-member)))
    (if (and (not (eq ps :none)) (splice::canary-stage-p (splice:patch-set-state ps)))
        (progn
          (splice:with-task (:id id :swallow-errors t)
            (funcall 'protocol-probe id))
          (when (zerop (mod id 10))
            (splice/cluster:member-send-health cluster-member)))
        (sleep 0.01))))

;;; ---------------------------------------------------------------------
;;; Sealing on its own
;;; A class-only set on LIVE-MIGRANT, promoted by hand, with a one-second
;;; retention window.

(defparameter *live-migrant-slots*
  '((dollars :initarg :dollars)
    (status :initarg :status :initform :new))
  "LIVE-MIGRANT's original direct slots.")

(defun reset-live-migrant ()
  (sb-mop:ensure-class 'live-migrant
                       :direct-superclasses '(standard-object)
                       :direct-slots (mapcar #'splice::canonicalize-slot-spec
                                             *live-migrant-slots*)))

(defun dollars-to-cents-live (instance old-values)
  (setf (slot-value instance 'cents) (* 100 (getf old-values 'dollars 0))))

(defun sealing-probe-set (name)
  "A set that moves LIVE-MIGRANT from dollars to cents and seals itself one
second after promotion. Resets the class first."
  (reset-live-migrant)
  (splice::make-patch-set
   :name name :ramp '(100) :retention-seconds 1
   :class-patches (list (splice::make-class-patch
                         :class-name 'live-migrant
                         :add-slots '((cents :initform 0)) :drop-slots '(dollars)
                         :migrate-forward #'dollars-to-cents-live))))

(defun wait-for-seal (ps timeout)
  "Poll until PS is sealed and holds no class entry. Returns :SEALED or :TIMEOUT."
  (loop repeat (* 20 timeout)
        when (and (splice::patch-set-sealed ps)
                  (not (splice::class-patches-held-p ps)))
          return :sealed
        do (sleep 0.05)
        finally (return :timeout)))
