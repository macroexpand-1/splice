(require :asdf)
(asdf:load-asd (truename "splice.asd"))
(asdf:load-asd (truename "examples/orders/splice-orders.asd"))
(ql:quickload "splice-orders/demo-clog")

(in-package :splice-orders/demo-clog)

(defparameter *log* (merge-pathnames "examples/orders/recordings/live-audit.log" (uiop:getcwd)))

(defparameter *beats* '(:act-1 :act-2 :chain-check :tamper-check :stop-view)
  "What each call to NEXT runs, in order")

(defun run-beat (beat)
  (ecase beat
    (:act-1 (start-live-act 1))
    (:act-2 (start-live-act 2))
    (:chain-check
     (d:stop-recording)
     (splice:close-audit-log)
     (show-chain-check *log*))
    (:tamper-check (show-tamper-check *log*))
    (:stop-view (stop-view))))

(defun retry-p (beat result)
  "An act that returns a keyword (:SESSION-RUNNING and the like) never started"
  (and (member beat '(:act-1 :act-2)) (keywordp result)))

(defun next ()
  "Run the next demo beat, or retry an act that didn't start"
  (if (null *beats*)
      :demo-over
      (let* ((beat (first *beats*))
             (result (run-beat beat)))
        (unless (retry-p beat result)
          (pop *beats*))
        (list result :up-next (or (first *beats*) :nothing)))))

(unless (port-free-p 8417)
  (format t "~&Port 8417 is taken, most likely by an earlier demo SBCL still writing the audit log. Quit it, then run bin/demo again.~%")
  (uiop:quit 1))

(ensure-directories-exist *log*)
(splice:delete-audit-log *log*)
(splice:open-audit-log *log*)
(setf d:*demo-log-path* *log*
      splice::*audit-sprt-steps* t)

(format t "~&start-view: ~S~%Page: http://127.0.0.1:8417~%Run (next) for each beat.~%"
        (start-view))
