;;;; cluster-member.lisp: orders workload as a TCP cluster member's host
;;;; (system splice-orders/cluster)

(in-package #:splice-orders)

(defstruct (orders-workload
            (:constructor make-orders-workload (port orders)))
  (port nil :read-only t)
  (orders nil :read-only t)
  ;; mutable
  (stopping nil)
  (worker :none))

(defconstant +workload-stop-seconds+ 10
  "How long the final report waits for the orders thread to see it should stop")

;;; ---------------------------------------------------------------------
;;; Workload

(defun prepare-harness (port fault)
  "Reset the workload, inject FAULT into the image if given, and make
the pre-existing orders that must survive the migration. Returns the orders"
  (reset-workload)
  (setf *fault* (when fault (make-fault :kind fault)))
  (make-pre-existing-orders (make-rng port) 20))

(defun workload-order (rng i orders)
  "Take I's order. Every eleventh a pre-existing one, otherwise a fresh one"
  (if (zerop (mod i 11))
      (nth (mod (rng-next rng) (length orders)) orders)
      (make-instance 'order
                     :id i
                     :item-count (rng-range rng 1 9)
                     :unit-price (/ (rng-range rng 100 9999) 100.0)
                     :discount-code (case (mod (rng-next rng) 5)
                                      (0 "TEN") (1 "VIP") (t nil)))))

(defun workload-done-p (ps)
  "True once PS has left canary stages"
  (not (splice::canary-stage-p (splice:patch-set-state ps))))

(defun run-member-workload (workload cluster-member ps)
  "Drive orders until PS leaves canary stages or WORKLOAD is stopping,
sending the conductor CLUSTER-MEMBER's health every 200 tasks. Fault draws
come from a seeded RNG of this thread's own, as in a local session"
  (let ((rng (make-rng (+ 1000 (orders-workload-port workload))))
        (*fault-rng* (make-rng (+ 2000 (orders-workload-port workload))))
        (orders (orders-workload-orders workload)))
    (loop for i from 1
          until (or (orders-workload-stopping workload)
                    (workload-done-p ps)
                    (> i 50000))
          do (splice:with-task (:id i :swallow-errors t)
               (process-order (workload-order rng i orders)))
             (when (zerop (mod i 200))
               (ignore-errors (splice/cluster:member-send-health cluster-member))))))

;;; ---------------------------------------------------------------------
;;; Cluster member host

(defmethod splice/cluster:member-committed ((workload orders-workload) cluster-member ps)
  "Start the orders workload on its own thread"
  (setf (orders-workload-worker workload)
        (sb-thread:make-thread (lambda () (run-member-workload workload cluster-member ps))
                               :name "member-workload")))

(defun stop-workload (workload)
  "Tell WORKLOAD's orders thread to stop and join it within
+WORKLOAD-STOP-SECONDS+. Returns :JOINED, :TIMED-OUT, or :NOT-STARTED when
nothing committed"
  (setf (orders-workload-stopping workload) t)
  (let ((worker (orders-workload-worker workload)))
    (if (eq worker :none)
        :not-started
        (progn
          (sb-thread:join-thread worker :default :not-joined :timeout +workload-stop-seconds+)
          (if (sb-thread:thread-alive-p worker) :timed-out :joined)))))

(defmethod splice/cluster:final-report-fields ((workload orders-workload) ps)
  "Stop the workload, auditing one still running past its deadline. It adds
no fields of its own"
  (declare (ignore ps))
  (when (eq :timed-out (stop-workload workload))
    (splice:audit :member-workload-stuck))
  '())

(defun orders-host (listener fault)
  "The orders workload for LISTENER's port, closing LISTENER when it cannot be made"
  (let ((port (splice/cluster:member-listener-port listener))
        (host :none))
    (unwind-protect
         (setf host (make-orders-workload port (prepare-harness port fault)))
      (when (eq host :none)
        (splice/cluster:close-member-listener listener)))))

(defun run-orders-member (&key (port 7801)
                            (key-file (splice/cluster:cluster-key-path))
                            fault)
  "Serve cluster on loopback PORT, driving the orders workload once committed,
and log to MEMBER-LOG-PATH for that port. FAULT (a fault kind) is injected
into this member only. Signals CLUSTER-PORT-TAKEN when another socket holds PORT"
  (let ((listener (splice/cluster:open-member-listener :port port)))
    (splice/cluster:run-member listener
                               :key-file key-file
                               :host (orders-host listener fault))))
