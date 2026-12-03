;;;; view.lisp: The CLOG page for the demo.

(defpackage #:splice-orders/demo-clog
  (:use #:common-lisp)
  (:local-nicknames (#:d #:splice-orders/demo))
  (:export #:start-view #:stop-view #:write-frame
           #:show-chain-check #:show-tamper-check
           #:switch-to-replay #:start-live-act
           #:restart-live-view))

(in-package #:splice-orders/demo-clog)

(defvar *connections* '()
  "Open pages as (body . last-snapshot), newest first")

(defvar *connections-lock* (sb-thread:make-mutex :name "demo-connections"))

;;; ---------------------------------------------------------------------
;;; Page

(defun on-new-window (body)
  "Build one tab's page, put it into the registry, and drop it when the tab closes."
  (build-page body)
  (run-registered body))

(defun run-registered (body)
  "Run BODY's page with BODY in the registry, and forget it however clog:run exits"
  (register-connection body)
  (unwind-protect (clog:run body)
    (forget-connection body)))

(defun build-page (body)
  "Lay out BODY and wire its buttons. Runs on the tab's connection thread, before registering"
  (clog:create-div body :content (d:page-html))
  (clog:js-execute body (d:page-script))
  (wire-buttons body)
  (wire-scrubber body))

(defun wire-buttons (body)
  (on-click body "next" (lambda () (d:open-gate d:*gate* :next-stage)))
  (on-click body "release" (lambda () (d:open-gate d:*gate* :release-held))))

(defun on-click (body id action)
  "Call ACTION/0 when the element ID in BODY is clicked"
  (clog:set-on-click (clog:attach-as-child body id)
                     (lambda (element)
                       (declare (ignore element))
                       (funcall action))))

;;; ---------------------------------------------------------------------
;;; Connection registry

(defun register-connection (body)
  (sb-thread:with-mutex (*connections-lock*)
    (push (cons body nil) *connections*)))

(defun forget-connection (body)
  (sb-thread:with-mutex (*connections-lock*)
    (setf *connections* (remove body *connections* :key #'car))))

(defun live-connections ()
  "Copy of the registry, safe to walk outside the lock!"
  (sb-thread:with-mutex (*connections-lock*)
    (copy-alist *connections*)))

(defun remember-snapshot (body snapshot)
  "Record SNAPSHOT as what BODY now shows. NIL means next frame is a full one"
  (sb-thread:with-mutex (*connections-lock*)
    (setf *connections*
          (mapcar (lambda (entry) (if (eq (car entry) body) (cons body snapshot) entry))
                  *connections*))))

(defun forget-snapshots ()
  "Make every page's next frame a full one. Player calls this after a jump"
  (sb-thread:with-mutex (*connections-lock*)
    (setf *connections* (mapcar (lambda (entry) (cons (car entry) nil)) *connections*))))

;;; ---------------------------------------------------------------------
;;; Frames

(defgeneric send-frame (page scripts)
  (:documentation "Send SCRIPTS to PAGE as one message"))

(defmethod send-frame ((body clog:clog-obj) scripts)
  (clog:with-connection-cache (body)
    (dolist (script scripts)
      (clog:js-execute body script))))

(defun deliver (body render snapshot)
  "Send the scripts RENDER/0 returns to BODY and remember SNAPSHOT as what it shows.
RENDER runs here, so its error fails only this page. :sent or :failed"
  (handler-case (progn (send-frame body (funcall render))
                       (remember-snapshot body snapshot)
                       :sent)
    (error ()
      (remember-snapshot body nil)
      :failed)))

(defun write-frame (snapshot)
  "The sink: bring every open page up to SNAPSHOT. Return how many pages took it"
  (count :sent (mapcar (lambda (entry)
                         (deliver (car entry)
                                  (lambda () (d:render-frame (cdr entry) snapshot))
                                  snapshot))
                       (live-connections))))

;;; ---------------------------------------------------------------------
;;; Server

(defun start-view (&key (port 8417))
  "Serve demo on 127.0.0.1:PORT. Returns :started, :already-running, or :port-busy
when something else holds PORT"
  (cond ((clog:is-running-p) :already-running)
        ((not (port-free-p port)) :port-busy)
        (t (setf clog-connection:*break-on-error* nil)
           (clog:initialize #'on-new-window :host "127.0.0.1" :port port)
           :started)))

(defun port-free-p (port)
  "True when 127.0.0.1:PORT can be bound. Checked before clog:initialize, which marks
CLOG running before it binds and binds on a thread the caller can't see fail"
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
    (unwind-protect
         (handler-case (progn (sb-bsd-sockets:socket-bind socket #(127 0 0 1) port) t)
           (sb-bsd-sockets:address-in-use-error () nil))
      (sb-bsd-sockets:socket-close socket))))

(defun stop-view ()
  "Stop the sampler and the player, then CLOG. Returns :stopped, :not-running, or
:sampler-stuck / :player-stuck when a frame source didn't stop"
  (let ((stopped (stop-frame-sources)))
    (cond ((not (eq :stopped stopped)) stopped)
          ((not (clog:is-running-p)) :not-running)
          (t (clog:shutdown)
             :stopped))))

(defun stop-frame-sources ()
  "Stop the sampler + player and wait. :stopped, or :sampler-stuck / :player-stuck
when that thread did not join and may be still writing"
  (cond ((eq :not-joined (d:stop-sampler)) :sampler-stuck)
        ((eq :not-joined (d:stop-player)) :player-stuck)
        (t :stopped)))

(defun send-to-pages (script)
  "Send SCRIPT to every open page from this thread. Each page's next frame is a full one"
  (count :sent (mapcar (lambda (entry) (deliver (car entry) (lambda () (list script)) nil))
                       (live-connections))))

(defun show-chain-check (path)
  "Verify the closed audit log at PATH and draw its strip + reconstruction line.
Returns the chain-result plist, or what stop-frame-sources said when it didn't stop"
  (let ((stopped (stop-frame-sources)))
    (if (eq :stopped stopped)
        (draw-chain-check "The audit log" (d:chain-result path) (d:reconstruction-text path))
        stopped)))

(defun show-tamper-check (path)
  "Tamper with a copy of the log at PATH, verify the copy and draw its strip.
Returns the copy's chain-result plist, or what stop-frame-sources said when it didn't stop"
  (let ((stopped (stop-frame-sources)))
    (if (eq :stopped stopped)
        (draw-chain-check "A copy with one digit changed"
                          (d:call-with-tampered-copy path #'d:chain-result)
                          "Reconstruction runs only on the original log")
        stopped)))

(defun draw-chain-check (label result reconstruction)
  (send-to-pages (d:chain-check-js label result reconstruction))
  result)

;;; ---------------------------------------------------------------------
;;; Replay

(defun switch-to-replay (path)
  "Replace live frames with the recording at PATH. On stage a recording made at another
commit still plays, with a warning. Returns :started, the status that refused the
recording, or :sampler-stuck / :player-stuck."
  (multiple-value-bind (status header snapshots) (d:load-recording path :commit nil)
    (if (eq status :loaded)
        (progn (warn-on-other-commit path header)
               (play-instead header snapshots))
        status)))

(defun warn-on-other-commit (path header)
  "Warn when the recording at PATH was made at a commit other than this checkout's.
Returns :same-commit or :other-commit"
  (let ((recorded (getf header :splice-commit))
        (current (d:splice-commit)))
    (if (equal recorded current)
        :same-commit
        (progn (warn "recording ~a was made at ~a; this checkout is ~a" path recorded current)
               :other-commit))))

(defun play-instead (header snapshots)
  "Stop every live frame source, then play SNAPSHOTS into the page."
  (let ((stopped (stop-frame-sources)))
    (if (eq :stopped stopped)
        (progn (forget-snapshots)
               (d:start-player header snapshots #'write-frame :reset #'forget-snapshots))
        stopped)))

(defun wire-scrubber (body)
  "Connect the replay row's scrubber and buttons in BODY to the player."
  (on-click body "pause" (lambda () (d:pause-player t)))
  (on-click body "play" (lambda () (d:pause-player nil)))
  (clog:set-on-change (clog:attach-as-child body "scrub" :clog-type 'clog:clog-form-element)
                      (lambda (element)
                        (d:jump-player (parse-integer (or (clog:value element) "") :junk-allowed t)))))

(defun start-live-act (act)
  "Start ACCT with the page as a sink. Returns recording path, :session-running
or :player-stuck / :sampler-stuck"
  (d:start-act act (list #'write-frame)))

(defun restart-live-view ()
  "Draw live frames again after a replay or a dead sampler in the same recording"
  (d:restart-sampler
   (list #'write-frame)))
