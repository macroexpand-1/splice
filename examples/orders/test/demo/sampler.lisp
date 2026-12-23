;;;; sampler.lisp: the sampler's tests. Sessions here run with a sampler
;;;; polling every millisecond, a hundred times the stage rate.

(in-package #:splice-orders/demo-tests)

(def-suite demo-sampler :in demo)
(in-suite demo-sampler)

(defun collecting-sink ()
  "A sink that keeps every snapshot, and a function returning them oldest first."
  (let ((seen '())
        (lock (sb-thread:make-mutex :name "test-sink")))
    (values (lambda (snapshot) (sb-thread:with-mutex (lock) (push snapshot seen)))
            (lambda () (sb-thread:with-mutex (lock) (reverse seen))))))

(defun call-with-sampler (sinks fn)
  "Call FN while a sampler thread feeds SINKS every millisecond."
  (let* ((running (list t))
         (thread (sb-thread:make-thread
                  (lambda () (d:run-sampler sinks :period 0.001
                                                  :running (lambda () (car running))))
                  :name "test-sampler")))
    (unwind-protect (funcall fn)
      (setf (car running) nil)
      (sb-thread:join-thread thread :default :not-joined :timeout 5))))

(defmacro with-sampler ((sinks) &body body)
  "Run BODY inside CALL-WITH-SAMPLER, returning BODY's values."
  `(call-with-sampler ,sinks (lambda () ,@body)))

(defun forward-migrations (path)
  "How many forward migrations the log at PATH records."
  (let ((count 0))
    (splice::map-audit-entries
     path
     (lambda (entry)
       (when (and (eq (getf entry :event) :instance-migration)
                  (eq (getf entry :direction) :forward))
         (incf count)))
     :verify nil)
    count))

(defun untouched-session ()
  "A seed 1001 session whose tasks never touch a pre-existing order."
  (orders:run-canary-session :seed 1001 :quiet t
                        :touch-pre-existing-every most-positive-fixnum))

(defun all-pending-p (snapshot)
  (every (lambda (state) (eq state :pending)) (getf snapshot :orders)))

(defun touching-sink (snapshot)
  "A deliberately broken sink: it reads a slot of the first order."
  (declare (ignore snapshot))
  (let ((session orders:*live-session*))
    (when session
      (orders:order-id (first (orders:live-session-orders session))))))

(test sampling-touches-nothing
  "Nothing in the session touches a pre-existing order, so any migration
would be the sampler's."
  (with-demo-log (path)
    (multiple-value-bind (sink seen) (collecting-sink)
      (with-sampler ((list sink)) (untouched-session))
      (is (= 0 (forward-migrations path)))
      (is (plusp (length (funcall seen))))
      (is (every #'all-pending-p (funcall seen))))))

(test the-no-touch-test-is-live
  "The same check, with a sink that reads one slot, must fail."
  (with-demo-log (path)
    (multiple-value-bind (sink seen) (collecting-sink)
      (with-sampler ((list #'touching-sink sink)) (untouched-session))
      (is (= 1 (forward-migrations path)))
      (is (notevery #'all-pending-p (funcall seen))))))

(test nothing-prints-an-order
  "Probe claim 7: a full sampler run over a live session never prints an order."
  (let ((method (defmethod print-object :before ((o orders:order) stream)
                  (declare (ignore stream))
                  (error "printed an order"))))
    (unwind-protect
         (with-demo-log (path)
           (declare (ignore path))
           (multiple-value-bind (sink seen) (collecting-sink)
             (with-sampler ((list sink)) (untouched-session))
             (is (plusp (length (funcall seen))))
             (is (every (lambda (s) (null (getf s :faults))) (funcall seen)))))
      (remove-method #'print-object method))))

(test the-shipped-reader-is-the-probed-one
  "Probe claim 1, against LAYOUT-PENDING-P itself."
  (with-demo-log (path)
    (declare (ignore path))
    (orders:reset-workload)
    (unwind-protect
         (let ((orders (orders:make-pre-existing-orders (orders:make-rng 42) 40)))
           (splice:install (orders:register-currency-patch-set))
           (dotimes (i 1000) (mapc #'d::layout-pending-p orders))
           (is (= 0 (splice:migration-journal-count)))
           (is (every #'d::layout-pending-p orders)))
      (orders:reset-workload))))

(defun broken-session ()
  "A live session with no patch set, so reading a frame from it signals."
  (orders::make-live-session
   :patch-set nil :orders '() :started 1 :audit-start-seq 0
   :pacer (orders::make-pacer)))

(test an-unreadable-frame-is-skipped
  (let* ((broken (broken-session))
         (orders:*live-session* broken)
         (snapshot (d:empty-snapshot))
         (called nil)
         (next (d::sample-session (d::sampler-state snapshot '() :none) broken
                                  (list (lambda (s) (setf called s))))))
    (is (eq snapshot (d::sampler-state-snapshot next)))
    (is (= 1 (length (d::sampler-state-faults next))))
    (is (eq :none (d::sampler-state-seen next)))
    (is (null called))))

(test a-withdrawn-sessions-fault-is-dropped
  "A read that fails after its session was withdrawn carries no fault into the next act."
  (let* ((orders:*live-session* nil)
         (state (d::sampler-state (d:empty-snapshot) '("older") :none))
         (called nil))
    (is (eq state (d::sample-session state (broken-session)
                                     (list (lambda (s) (setf called s))))))
    (is (null called))))

(test between-sessions-calls-no-sink
  (let* ((orders:*live-session* nil)
         (state (d::sampler-state :previous '(:old) :none))
         (called nil))
    (is (eq state (d:sample-once state (list (lambda (s) (setf called s))))))
    (is (null called))))

(test a-replaced-stage-is-the-one-that-passed
  "Splice replaces a stage only by advancing, so the stage seen before is final and passed"
  (with-demo-log (path)
    (declare (ignore path))
    (orders:reset-workload)
    (unwind-protect
         (let* ((ps (splice:install (orders:register-currency-patch-set)))
                (first-stage (splice::patch-set-stage ps))
                (seen (cons 100 first-stage)))
           (is (eq :none (d::finished-stage seen 100 first-stage)))
           (is (eq :none (d::finished-stage (cons 99 first-stage) 100 :other-stage)))
           (is (eq :none (d::finished-stage :none 100 first-stage)))
           (let ((finished (d::finished-stage seen 100 :other-stage)))
             (is (= 5 (getf finished :fraction)))
             (is (eq :two-sample (getf (getf finished :errors) :kind)))
             (is (eq :unscored (getf finished :latency)))))
      (orders:reset-workload))))

(test a-stage-reads-as-plain-data
  (with-demo-log (path)
    (declare (ignore path))
    (orders:reset-workload)
    (unwind-protect
         (let* ((ps (splice:install (orders:register-currency-patch-set)))
                (stage (d::read-stage ps)))
           (is (eq (splice::patch-set-stage ps) (getf stage :object)))
           (is (plain-data-p (getf stage :summary)))
           (is (= 0 (getf (getf stage :summary) :observations))))
      (orders:reset-workload))))

(test a-failing-sink-stops-nothing
  (multiple-value-bind (sink seen) (collecting-sink)
    (let ((faults (d::call-sinks (list (lambda (s) (error "boom ~a" s)) sink)
                                 '(:seq 0))))
      (is (= 1 (length faults)))
      (is (equal '((:seq 0)) (funcall seen))))))

(test lanes-are-filtered
  (let* ((gate (sb-thread:make-semaphore))
         (threads (mapcar (lambda (name)
                            (sb-thread:make-thread (lambda () (sb-thread:wait-on-semaphore gate))
                                                   :name name))
                          '("CLOG event handler next:click" "orders-worker-9"))))
    (unwind-protect
         (let ((names (mapcar (lambda (lane) (getf lane :name)) (d::read-lanes))))
           (is (member "orders-worker-9" names :test #'string=))
           (is (not (member "CLOG event handler next:click" names :test #'string=))))
      (sb-thread:signal-semaphore gate 2)
      (mapc #'sb-thread:join-thread threads))))

(test the-tail-is-read-down-to-the-cursor
  (let ((lines '("(:seq 105)" "(:seq 104)" "(:seq 103)" "not lisp (")))
    (multiple-value-bind (entries status) (d::collect-newer lines 103)
      (is (equal '((:seq 104) (:seq 105)) entries))
      (is (eq :complete status))))
  (multiple-value-bind (entries status)
      (d::collect-newer '("(:seq 105)" "(:seq 104)") 50)
    (is (= 2 (length entries)))
    (is (eq :trimmed status))))

(test detection-reads-the-lines-under-the-lock
  "Detection waits for the log's lock, since AUDIT trims the lines in place.
The test holds the lock while detection starts, then adds a reject line and
lets go, so detection sees the line only if it read under the lock."
  (with-demo-log (path)
    (declare (ignore path))
    (let* ((log splice:*audit-log*)
           (lock (splice::audit-log-lock log))
           (started (sb-thread:make-semaphore :name "test-detection-started"))
           (reader nil))
      (unwind-protect
           (progn
             (sb-thread:with-mutex (lock)
               (setf reader (sb-thread:make-thread
                             (lambda ()
                               (sb-thread:signal-semaphore started)
                               (let ((splice:*audit-log* log))
                                 (orders::detection-observations-from-audit)))
                             :name "test-detection"))
               (is (sb-thread:wait-on-semaphore started :timeout 60))
               (push "(:seq 999999 :event :rollback-decision :trigger (:sprt-reject (:n 17)))"
                     (splice::audit-log-lines log)))
             (is (eql 17 (sb-thread:join-thread reader :default :not-joined :timeout 60))))
        (sb-thread:with-mutex (lock)
          (pop (splice::audit-log-lines log)))))))

(test detection-refuses-a-line-that-is-not-an-entry
  "A corrupt line is an error, not a session with no reject. Reading it never
evaluates what it holds"
  (with-demo-log (path)
    (declare (ignore path))
    (let ((log splice:*audit-log*))
      (dolist (line '("(:seq 99 :event" "(:seq #.(+ 1 2) :event :rollback-decision)"))
        (sb-thread:with-mutex ((splice::audit-log-lock log))
          (push line (splice::audit-log-lines log)))
        (signals error (orders::detection-observations-from-audit))
        (sb-thread:with-mutex ((splice::audit-log-lock log))
          (pop (splice::audit-log-lines log)))))))

(test classify-order-states
  (is (eq :pending (d::classify-order t t)))
  (is (eq :pending (d::classify-order t nil)))
  (is (eq :migrated (d::classify-order nil t)))
  (is (eq :current (d::classify-order nil nil))))

(test one-sampler-at-a-time
  (unwind-protect
       (progn
         (is (typep (d:start-sampler '()) 'sb-thread:thread))
         (is (eq :already-running (d:start-sampler '())))
         (is (eq :stopped (d:stop-sampler)))
         (is (eq :not-running (d:stop-sampler))))
    (d:stop-sampler)))
