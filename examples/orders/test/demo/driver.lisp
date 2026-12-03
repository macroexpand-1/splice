;;;; driver.lisp: tests for the demo's act driver

(in-package #:splice-orders/demo-tests)

(def-suite demo-driver :in demo :description "Act settings, refusal over a live act, recordings, the late gate.")
(in-suite demo-driver)

(test act-settings-passed
  (is (= 200 (getf (d::act-settings 1) :pre-existing)))
  (is (= 200 (getf (d::act-settings 2) :pre-existing)))
  (is (= 120 (getf (d::act-settings 1) :drain))))

(test an-act-refuses-to-start-without-pre-flight
  (let ((d::*session-thread* nil))
    (let ((d:*demo-log-path* nil))
      (is (eq :no-audit-log (d:start-act 1 '()))))
    (let ((d:*demo-log-path* #p"/tmp/never-opened.log")
          (splice:*audit-log* nil))
      (is (eq :no-audit-log (d:start-act 1 '()))))
    (with-demo-log (path)
      (let ((d:*demo-log-path* path)
            (splice::*audit-sprt-steps* nil))
        (is (eq :sprt-steps-off (d:start-act 1 '())))))))

(test refuse-over-live-session
  (let* ((gate d:*gate*)
         (recorder d::*recorder*)
         (act d:*current-act*)
         (old d::*session-thread*)
         (hold (sb-thread:make-semaphore))
         (thread (sb-thread:make-thread (lambda () (sb-thread:wait-on-semaphore hold)))))
    (setf d::*session-thread* thread)
    (unwind-protect
         (progn
           (is (eq :session-running (d:start-act 1 '())))
           (is (eq thread d::*session-thread*))
           (is (eq recorder d::*recorder*))
           (is (eq act d:*current-act*))
           (is (eq :session-running (d:reset-between-acts)))
           (is (eq gate d:*gate*)))
      (sb-thread:signal-semaphore hold)
      (sb-thread:join-thread thread)
      (setf d::*session-thread* old))))

(test a-stranded-held-task-blocks-the-reset
  (let ((gate d:*gate*)
        (old d::*session-thread*)
        (drain splice::*drain-timeout-seconds*))
    (setf d:*gate* (d:make-gate)
          d::*session-thread* nil)
    (unwind-protect
         (let ((straggler (sb-thread:make-thread #'d::await-release :name "orders-straggler")))
           (is (eq :session-running (d:reset-between-acts)))
           (await-waiters d:*gate* :release-held 1)
           (d:open-gate d:*gate* :release-held)
           (sb-thread:join-thread straggler)
           (is (eq :reset (d:reset-between-acts))))
      (setf d:*gate* gate
            d::*session-thread* old
            splice::*drain-timeout-seconds* drain))))

(test one-recording-per-act
  (let ((old d::*recorder*)
        (path nil))
    (setf d::*recorder* nil)
    (unwind-protect
         (progn
           (setf path (d:start-recording 2))
           (is (equal path (d:stop-recording)))
           (is (eq :none (d:stop-recording)))
           (let ((header (with-open-file (in path) (d:read-snapshot in))))
             (is (eql 2 (getf header :act)))
             (is (eql 2002 (getf header :seed)))
             (is (eql 3 (getf header :threads)))
             (is (equal splice::*boot-id* (getf header :boot-id)))
             (is (equal (and d:*demo-log-path* (namestring d:*demo-log-path*))
                        (getf header :audit-log)))))
      (d::close-recording)
      (when path (uiop:delete-file-if-exists path))
      (setf d::*recorder* old))))

(test a-recording-stops-one-frame-after-its-act-ends
  (let ((outcome d:*act-outcome*)
        (path (temp-recording-path))
        (frame (load-fixture "act-1-canary-25")))
    (unwind-protect
         (let ((act-recording (d::make-act-recording
                               :act 1 :first-path path :part 1
                               :recorder (d:make-recorder path (test-header)))))
           (setf d:*act-outcome* :running)
           (dotimes (i 3)
             (is (eq :recording (d:take-snapshot act-recording frame))))
           (setf d:*act-outcome* :finished)
           (is (eq :last-frame (d:take-snapshot act-recording frame)))
           (is (eq :ended (d:take-snapshot act-recording frame)))
           (is (eq :ended (d:take-snapshot act-recording frame)))
           (d:close-recorder (d::act-recording-recorder act-recording))
           (is (= 5 (length (nth-value 2 (d:load-recording path :commit nil))))))
      (setf d:*act-outcome* outcome)
      (uiop:delete-file-if-exists path))))

(test a-crashed-act-also-ends-its-recording
  (is (eq :last-frame (d::next-recording-phase :recording "act crashed: SIMPLE-ERROR")))
  (is (eq :recording (d::next-recording-phase :recording :running)))
  (is (eq :ended (d::next-recording-phase :last-frame :running)))
  (is (eq :ended (d::next-recording-phase :ended :running))))

(defun recording-header-at (path)
  (with-open-file (in path) (d:read-snapshot in)))

(test a-restarted-sampler-writes-a-new-part
  (let ((old d::*recorder*)
        (paths '()))
    (setf d::*recorder* nil)
    (unwind-protect
         (let ((first-path (d:start-recording 2)))
           (push first-path paths)
           (d:restart-sampler '())
           (push (d::act-recording-path d::*recorder*) paths)
           (d:restart-sampler '())
           (let ((third-path (d::act-recording-path d::*recorder*)))
             (push third-path paths)
             (is (equal third-path (d:stop-recording)))
             (is (= 3 (length (remove-duplicates paths :test #'equal))))
             (is (equal (format nil "~a-part-3" (pathname-name first-path))
                        (pathname-name third-path)))
             (is (eql 1 (getf (recording-header-at first-path) :part)))
             (is (null (getf (recording-header-at first-path) :resumes)))
             (is (eql 3 (getf (recording-header-at third-path) :part)))
             (is (equal (namestring (second paths))
                        (getf (recording-header-at third-path) :resumes)))))
      (d:stop-sampler)
      (d::close-recording)
      (mapc #'uiop:delete-file-if-exists paths)
      (setf d::*recorder* old))))

(test gate-read-late
  (let ((old d:*gate*))
    (unwind-protect
         (progn
           (setf d:*gate* (d:make-gate))
           (let ((waiter (sb-thread:make-thread (lambda () (d::stage-pace 0)))))
             (await-waiters d:*gate* :next-stage 1)
             (d:open-gate d:*gate* :next-stage)
             (is (eq :next-stage (sb-thread:join-thread waiter :timeout 2 :default :timed-out)))))
      (setf d:*gate* old))))

(test a-crashed-act-is-kept-and-shown
  (let ((outcome d:*act-outcome*))
    (unwind-protect
         (progn
           (is (eq :crashed (d:run-act 3)))
           (is (stringp d:*act-outcome*))
           (is (equal (list d:*act-outcome* "sink failed: X")
                      (d::with-act-fault (list "sink failed: X")))))
      (setf d:*act-outcome* outcome))))

(test stopping-an-act-releases-its-waits
  (let ((gate d:*gate*)
        (old d::*session-thread*)
        (act d:*current-act*)
        (recorder d::*recorder*))
    (setf d:*gate* (d:make-gate)
          d:*current-act* 1
          d::*recorder* nil
          d::*session-thread* (sb-thread:make-thread (lambda () (d::act-1-pace 0))))
    (unwind-protect
         (progn
           (is (eq :none (d:stop-act)))
           (is (not (sb-thread:thread-alive-p d::*session-thread*))))
      (setf d:*gate* gate
            d::*session-thread* old
            d:*current-act* act
            d::*recorder* recorder))))

(test act-1-unattended
  (with-demo-log (path)
    (declare (ignore path))
    (d:reset-between-acts)
    (d:release-gate d:*gate*)
    ;; act 1's code is healthy, but its 5% and 25% stages test wall-clock
    ;; latency, which rejects a healthy canary some of the time. Unattended
    ;; means the act settles on its own, either way.
    (is (member (orders:session-result-final-state (d:run-act 1))
                '(:promoted :rolled-back)))
    (is (= 120 splice::*drain-timeout-seconds*))
    (d:reset-between-acts)))
