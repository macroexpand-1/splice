;;;; gate.lisp: tests for the demo's presenter gate

(in-package #:splice-orders/demo-tests)

(def-suite demo-gate :in demo :description "One click, one release.")
(in-suite demo-gate)

(defun await-condition (holds &key (seconds 2))
  "Wait until HOLDS/0 returns true. Returns :holds or :timed-out"
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        until (funcall holds)
        when (> (get-internal-real-time) deadline)
          do (return :timed-out)
        do (sleep 0.01)
        finally (return :holds)))

(defun await-waiters (gate key count)
  "Wait until COUNT threads wait on KEY at GATE. Returns :waiting or :timed-out"
  (if (eq :holds (await-condition (lambda () (= count (d:gate-waiters gate key)))))
      :waiting
      :timed-out))

(defun start-waiter (gate key)
  "A thread waiting on KEY at GATE. Returns once the wait has begun"
  (let ((thread (sb-thread:make-thread (lambda () (d:await-gate gate key)))))
    (await-waiters gate key 1)
    thread))

(test gate-one-click-one-release
  (let* ((gate (d:make-gate))
         (passed (list 0))
         (waiters (loop repeat 2
                        collect (sb-thread:make-thread
                                 (lambda ()
                                   (d:await-gate gate :next-stage)
                                   (sb-ext:atomic-incf (car passed)))))))
    (is (eq :waiting (await-waiters gate :next-stage 2)))
    (is (eq :opened (d:open-gate gate :next-stage)))
    (is (eq :holds (await-condition (lambda () (= 1 (car passed))))))
    (is (eq :waiting (await-waiters gate :next-stage 1)))
    (is (eq :opened (d:open-gate gate :next-stage)))
    (mapc #'sb-thread:join-thread waiters)
    (is (= 2 (car passed)))))

(test a-click-with-nobody-waiting-opens-nothing
  (let ((gate (d:make-gate)))
    (is (eq :nobody-waiting (d:open-gate gate :next-stage)))
    (let ((waiter (start-waiter gate :next-stage)))
      (sleep 0.1)
      (is (sb-thread:thread-alive-p waiter))
      (d:open-gate gate :next-stage)
      (is (eq :next-stage (sb-thread:join-thread waiter :timeout 2 :default :timed-out))))))

(test a-double-click-opens-one-pause
  (let* ((gate (d:make-gate))
         (first-pause (start-waiter gate :next-stage)))
    (is (eq :opened (d:open-gate gate :next-stage)))
    (is (eq :nobody-waiting (d:open-gate gate :next-stage)))
    (sb-thread:join-thread first-pause)
    (let ((second-pause (start-waiter gate :next-stage)))
      (sleep 0.1)
      (is (sb-thread:thread-alive-p second-pause))
      (d:release-gate gate)
      (sb-thread:join-thread second-pause))))

(test a-released-gate-lets-every-wait-through
  (let* ((gate (d:make-gate))
         (waiter (sb-thread:make-thread (lambda () (d:await-gate gate :release-held)))))
    (is (eq :released (d:release-gate gate)))
    (is (eq :release-held (sb-thread:join-thread waiter :timeout 2 :default :timed-out)))
    (is (eq :next-stage (d:await-gate gate :next-stage)))
    (is (eq :next-stage (d:await-gate gate :next-stage)))))
