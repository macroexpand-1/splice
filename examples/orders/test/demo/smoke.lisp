;;;; smoke.lisp: an opt-in check that the CLOG view serves its page

(in-package #:splice-orders/demo-tests)

(def-suite demo-smoke :description "Starts CLOG; loaded only by splice-orders/demo-clog-tests.")
(in-suite demo-smoke)

(defun connect-when-listening (port &key (tries 50))
  "A socket connected to 127.0.0.1:PORT, retrying every 0.1 s while nothing listens yet."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (handler-case (progn (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port)
                         socket)
      (sb-bsd-sockets:connection-refused-error (condition)
        (sb-bsd-sockets:socket-close socket)
        (when (<= tries 1)
          (error condition))
        (sleep 0.1)
        (connect-when-listening port :tries (1- tries))))))

(defun http-get (port)
  "The whole response to GET / on 127.0.0.1:PORT, status line first."
  (let ((socket (connect-when-listening port)))
    (let ((stream (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                                            :external-format :latin-1)))
      (unwind-protect
           (progn (format stream "GET / HTTP/1.0~c~c~c~c" #\Return #\Newline #\Return #\Newline)
                  (finish-output stream)
                  (with-output-to-string (out)
                    (loop for line = (read-line stream nil)
                          while line
                          do (write-line line out))))
        (close stream)))))

(test a-render-error-fails-only-its-page
  "Write-frame renders inside deliver, so a render error counts against one page."
  (let ((splice-orders/demo-clog::*connections* (list (cons :page-1 nil) (cons :page-2 nil))))
    (is (eql 0 (splice-orders/demo-clog:write-frame :not-a-snapshot)))))

(test a-page-that-signals-is-forgotten
  "The registry drops a page even when clog:run exits by signaling."
  (let ((splice-orders/demo-clog::*connections* '()))
    (signals error (splice-orders/demo-clog::run-registered :not-a-body))
    (is (null splice-orders/demo-clog::*connections*))))

(defun bound-socket ()
  "A TCP socket bound to a port the OS picked on 127.0.0.1. Returns it and the port"
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
    (values socket (nth-value 1 (sb-bsd-sockets:socket-name socket)))))

(defun free-port ()
  "A port nothing on 127.0.0.1 holds right now, picked by the OS"
  (multiple-value-bind (socket port) (bound-socket)
    (sb-bsd-sockets:socket-close socket)
    port))

(test view-serves-page
  (let ((port (free-port)))
    (is (eq :started (splice-orders/demo-clog:start-view :port port)))
    (unwind-protect
         (let ((response (http-get port)))
           (is (search "200" response :end2 (position #\Newline response)))
           (is (search "/js/boot.js" response))
           (is (eq :already-running (splice-orders/demo-clog:start-view :port port))))
      (is (eq :stopped (splice-orders/demo-clog:stop-view))))
    (is (eq :not-running (splice-orders/demo-clog:stop-view)))))

(test a-busy-port-is-reported-and-leaves-clog-stopped
  (multiple-value-bind (listener port) (bound-socket)
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-listen listener 1)
           (is (eq :port-busy (splice-orders/demo-clog:start-view :port port)))
           (is (not (clog:is-running-p))))
      (sb-bsd-sockets:socket-close listener))))

(test stopping-the-view-stops-the-sampler
  (let ((recorder d::*recorder*))
    (setf d::*recorder* nil)
    (unwind-protect
         (progn
           (is (eq :started (splice-orders/demo-clog:start-view :port (free-port))))
           (d:start-sampler '())
           (is (eq :stopped (splice-orders/demo-clog:stop-view)))
           (is (not (d::thread-alive-p d::*sampler-thread*))))
      (splice-orders/demo-clog:stop-view)
      (setf d::*recorder* recorder))))

;;; ---------------------------------------------------------------------
;;; The page side, against fake pages

(defstruct fake-page
  ;; mutable
  (frames '())                          ; script lists received, newest first
  (fails nil))                          ; true to signal on every send

(defmethod splice-orders/demo-clog::send-frame ((page fake-page) scripts)
  (when (fake-page-fails page)
    (error "connection closed"))
  (push scripts (fake-page-frames page)))

(defun call-with-pages (pages fn)
  "Call FN with PAGES as the only open pages, then put the registry back.
Sets the global registry, since the player and sampler threads read it"
  (let ((previous splice-orders/demo-clog::*connections*))
    (setf splice-orders/demo-clog::*connections* (mapcar (lambda (page) (cons page nil)) pages))
    (unwind-protect (funcall fn)
      (setf splice-orders/demo-clog::*connections* previous))))

(defun shown (page)
  "The snapshot the registry says PAGE shows, or NIL"
  (cdr (assoc page splice-orders/demo-clog::*connections*)))

(test a-new-page-gets-a-full-frame-then-changes
  (let ((page (make-fake-page))
        (first-frame (load-fixture "act-1-paused-stage-0"))
        (second-frame (load-fixture "act-1-canary-25")))
    (call-with-pages
     (list page)
     (lambda ()
       (is (= 1 (splice-orders/demo-clog:write-frame first-frame)))
       (is (equal (d:render-frame nil first-frame) (first (fake-page-frames page))))
       (is (= 1 (splice-orders/demo-clog:write-frame second-frame)))
       (is (equal (d:render-frame first-frame second-frame) (first (fake-page-frames page))))
       (is (eq second-frame (shown page)))))))

(test a-failed-send-makes-the-next-frame-full
  (let ((page (make-fake-page :fails t))
        (first-frame (load-fixture "act-1-paused-stage-0"))
        (second-frame (load-fixture "act-1-canary-25")))
    (call-with-pages
     (list page)
     (lambda ()
       (is (eq :failed (splice-orders/demo-clog::deliver
                        page (lambda () (d:render-frame nil first-frame)) first-frame)))
       (is (null (shown page)))
       (setf (fake-page-fails page) nil)
       (is (= 1 (splice-orders/demo-clog:write-frame second-frame)))
       (is (equal (d:render-frame nil second-frame) (first (fake-page-frames page))))))))

(test forgetting-snapshots-makes-every-next-frame-full
  (let ((pages (list (make-fake-page) (make-fake-page)))
        (first-frame (load-fixture "act-1-paused-stage-0"))
        (second-frame (load-fixture "act-1-canary-25")))
    (call-with-pages
     pages
     (lambda ()
       (splice-orders/demo-clog:write-frame first-frame)
       (splice-orders/demo-clog::forget-snapshots)
       (is (every #'null (mapcar #'shown pages)))
       (is (= 2 (splice-orders/demo-clog:write-frame second-frame)))
       (dolist (page pages)
         (is (equal (d:render-frame nil second-frame) (first (fake-page-frames page)))))))))

(defun call-with-recording (snapshots fn)
  "Call FN with the path of a recording of SNAPSHOTS made at this checkout's commit"
  (let ((path (temp-recording-path)))
    (let ((recorder (d:make-recorder path (test-header :splice-commit (d:splice-commit)))))
      (dolist (snapshot snapshots) (d:record-snapshot recorder snapshot))
      (d:close-recorder recorder))
    (unwind-protect (funcall fn path)
      (uiop:delete-file-if-exists path))))

(defun call-without-recorder (fn)
  "Call FN with no act recording open, so a restarted sampler writes no file"
  (let ((recorder d::*recorder*))
    (setf d::*recorder* nil)
    (unwind-protect (funcall fn)
      (setf d::*recorder* recorder))))

(defun short-recording ()
  "Two fixtures 1.7 seconds apart, so a replay at speed 1 ends quickly"
  (list (load-fixture "act-1-paused-stage-0") (load-fixture "act-1-canary-25")))

(test a-replay-reaches-every-page-and-stops
  (let ((page (make-fake-page)))
    (call-with-pages
     (list page)
     (lambda ()
       (is (eq :missing (splice-orders/demo-clog:switch-to-replay (temp-recording-path))))
       (call-with-recording
        (short-recording)
        (lambda (path)
          (unwind-protect
               (progn
                 (is (eq :started (splice-orders/demo-clog:switch-to-replay path)))
                 (is (eq :holds (await-condition
                                 (lambda () (= 2 (length (fake-page-frames page))))
                                 :seconds 10)))
                 (is (getf (shown page) :replay)))
            (is (eq :stopped (splice-orders/demo-clog::stop-frame-sources)))
            (is (not (d::player-alive-p))))))))))

(test live-view-comes-back-after-a-replay
  (call-with-pages
   (list (make-fake-page))
   (lambda ()
     (call-without-recorder
      (lambda ()
        (call-with-recording
         (short-recording)
         (lambda (path)
           (unwind-protect
                (progn
                  (splice-orders/demo-clog:switch-to-replay path)
                  (is (typep (splice-orders/demo-clog:restart-live-view) 'sb-thread:thread))
                  (is (not (d::player-alive-p)))
                  (is (d::thread-alive-p d::*sampler-thread*)))
             (splice-orders/demo-clog::stop-frame-sources)))))))))

(test stopping-frame-sources-with-none-running
  (is (eq :stopped (splice-orders/demo-clog::stop-frame-sources))))
