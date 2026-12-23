;;;; cluster-member.lisp: the orders workload as a cluster member's host.

(in-package #:splice-orders/tests)

(def-suite cluster-member :in splice-orders-tests)
(in-suite cluster-member)

(test stopping-a-workload-gives-up-on-a-worker-past-its-deadline
  (let ((workload (orders::make-orders-workload 7801 '()))
        (release (sb-thread:make-semaphore :name "stuck workload release")))
    (is (eq :not-started (orders::stop-workload workload)))
    (setf (orders::orders-workload-worker workload)
          (sb-thread:make-thread (lambda () (sb-thread:wait-on-semaphore release :timeout 120))
                                 :name "test-stuck-workload"))
    (unwind-protect
         (is (eq :timed-out (orders::stop-workload workload)))
      (sb-thread:signal-semaphore release))
    (is (eq :joined (orders::stop-workload workload)))))
