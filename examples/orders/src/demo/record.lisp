;;;; record.lisp - records snapshots to a file. it also replays
;;;;               them and checks them against the audit log.

(in-package #:splice-orders/demo)

(defconstant +recording-version+ 1
  "Changes whenever the recording header changes meaning or shape")

(defstruct (play-position (:constructor make-position (&key hold jump until)))
  (lock (sb-thread:make-mutex :name "demo-player-position") :read-only t)
  (hold nil :read-only t)
  ;; mutable
  (index 0)
  (jump nil)
  (until nil)                           ; the last frame to play before holding, or NIL
  (paused nil))

(defstruct player
  (position nil :read-only t)
  ;; mutable
  (thread nil)
  (running t))

(defstruct (recorder (:constructor recorder-on (path stream)))
  (path nil :read-only t)
  (stream nil :read-only t))

(defvar *player* nil
  "Replay player: its thread, position, and stop flag. NIL before first replay")

;;; ---------------------------------------------------------------------
;;; Recording

(defun make-recorder (path header)
  "Open PATH and write the HEADER. Returns the recorder"
  (ensure-directories-exist path)
  (let ((stream (open path :direction :output :if-exists :supersede)))
    (write-snapshot header stream)
    (finish-output stream)
    (recorder-on path stream)))

(defun record-snapshot (recorder snapshot)
  "Append SNAPSHOT to RECORDER's file and flush it. Returns :recorded"
  (write-snapshot snapshot (recorder-stream recorder))
  (finish-output (recorder-stream recorder))
  :recorded)

(defun close-recorder (recorder)
  "Close RECORDER's file. Returns :closed"
  (close (recorder-stream recorder))
  :closed)

(defmethod take-snapshot ((recorder recorder) snapshot)
  (record-snapshot recorder snapshot))

(defun recording-path (act seed)
  "Where a new recording of ACT goes. It looks like:
recordings/act-2-seed-2002-20261028T170211.sexp in placed in the example's tree."
  (asdf:system-relative-pathname
   "splice-orders" (format nil "recordings/act-~d-seed-~d-~a.sexp" act seed (compact-utc-stamp))))

(defun part-path (first-path part)
  "Where PART of the recording that began at FIRST-PATH goes: act-2-...-part-2.sexp beside it"
  (make-pathname :name (format nil "~a-part-~d" (pathname-name first-path) part)
                 :defaults first-path))

(defun compact-utc-stamp ()
  (multiple-value-bind (sec min hour day month year) (decode-universal-time (get-universal-time) 0)
    (format nil "~4,'0d~2,'0d~2,'0dT~2,'0d~2,'0d~2,'0d" year month day hour min sec)))

(defun splice-commit ()
  "Short commit from splice's checkout with -dirty if necessary or \"unknown\""
  (handler-case
      (string-trim '(#\Newline #\Space)
                   (uiop:run-program (list "git" "-C" (namestring (asdf:system-source-directory "splice"))
                                           "describe" "--always" "--dirty" "--abbrev=7")
                                     :output :string))
    (error () "unknown")))

;;; TODO - Rework this. I really hate a lot of this
(defun recording-header (act settings log-path part resumes)
  "First line of recording of ACT run with SETTINGS, written to the audit log at LOG-PATH.
It's a plist of :seed :fault :threads :pre-existing, plus the log's path and this boot's id
so a recording can be matched to its log. PART counts from 1; RESUMES is the previous
part's path or NIL"
  (list :recording +recording-version+
        :part part
        :resumes (and resumes (namestring resumes))
        :snapshot-version +snapshot-version+
        :splice-commit (splice-commit)
        :started (splice::timestamp-string)
        :audit-log (and log-path (namestring log-path))
        :boot-id splice::*boot-id*
        :act act
        :seed (getf settings :seed)
        :fault (getf settings :fault)
        :threads (getf settings :threads)
        :pre-existing (getf settings :pre-existing)))

;;; ---------------------------------------------------------------------
;;; Loading

(defun load-recording (path &key (commit (splice-commit)))
  "Read the recording at PATH. Returns (values status header snapshots), STATUS one of
:loaded, :missing, :wrong-recording-version, :empty, :wrong-snapshot-version or :wrong-commit.
COMMIT NIL skips the commit check."
  (if (probe-file path)
      (read-recording path commit)
      (values :missing nil nil)))

(defun read-recording (path commit)
  (with-open-file (in path)
    (let* ((header (read-snapshot in))
           (snapshots (coerce (read-all-snapshots in) 'vector)))
      (values (recording-status header snapshots commit) header snapshots))))

(defun recording-status (header snapshots commit)
  (cond ((not (and (consp header) (eql +recording-version+ (getf header :recording)))) :wrong-recording-version)
        ((zerop (length snapshots)) :empty)
        ((notevery #'current-version-p (cons header (coerce snapshots 'list)))
         :wrong-snapshot-version)
        ((and commit (not (equal commit (getf header :splice-commit)))) :wrong-commit)
        (t :loaded)))

(defun current-version-p (form)
  "True when FORM (a header or snapshot) is at this image's snapshot version."
  (eql +snapshot-version+ (or (getf form :snapshot-version) (getf form :version))))

;;; ---------------------------------------------------------------------
;;; Replay

(defun next-step (position count)
  "What the player does next - (:play i), (:jump i), :paused or :done"
  (sb-thread:with-mutex ((play-position-lock position))
    (let ((step (command-for position count)))
      (when (consp step)
        (setf (play-position-index position) (1+ (second step))
              (play-position-jump position) nil))
      step)))

(defun command-for (position count)
  (let ((jump (play-position-jump position))
        (index (play-position-index position))
        (until (play-position-until position)))
    (cond (jump (list :jump (max 0 (min jump (1- count)))))
          ((play-position-paused position) :paused)
          ((and until (> index until)) :paused)
          ((< index count) (list :play index))
          ((play-position-hold position) :paused)
          (t :done))))

(defun frame-delay (snapshots index speed)
  "Seconds frmo snapshot INDEX to the next at SPEED.
0 at speed 0 or after the last frame."
  (if (or (zerop speed) (>= (1+ index) (length snapshots)))
      0
      (max 0 (/ (- (getf (aref snapshots (1+ index)) :elapsed-ms)
                   (getf (aref snapshots index) :elapsed-ms))
                1000 speed))))

(defun play-step (step snapshots sink speed on-jump position running)
  "Carry out one STEP from next-ste, wait while paused or send one frame and wait for the next"
  (if (eq step :paused)
      (sleep 0.05)
      (destructuring-bind (kind index) step
        (when (eq kind :jump) (funcall on-jump))
        (funcall sink (aref snapshots index) index)
        (wait-for-next-frame (frame-delay snapshots index speed) position running))))

(defun wait-for-next-frame (seconds position running)
  "Sleep up to SECONDS in slices of at most 50 ms.
Returns :due when the time is up.
Returns :stopped when RUNNING turns false.
Returns :interrupted when POSITION holds a jump or a pause."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* seconds internal-time-units-per-second)))))
    (loop
      (let ((outcome (wait-outcome deadline position running)))
        (unless (eq outcome :waiting)
          (return outcome))
        (sleep (slice-seconds deadline))))))

(defun wait-outcome (deadline position running)
  "What ends the wait for DEADLINE now: :stopped, :interrupted, :due or :waiting"
  (cond ((not (funcall running)) :stopped)
        ((interrupted-p position) :interrupted)
        ((>= (get-internal-real-time) deadline) :due)
        (t :waiting)))

(defun interrupted-p (position)
  "True when POSITION holds a jump or a pause"
  (sb-thread:with-mutex ((play-position-lock position))
    (or (play-position-jump position)
        (play-position-paused position))))

(defun slice-seconds (deadline)
  "Seconds to sleep before looking again: what's left until DEADLINE, at most 50 ms"
  (min 0.05 (max 0 (/ (- deadline (get-internal-real-time))
                      internal-time-units-per-second))))

(defun replay-recording (snapshots sink &key (speed 1) (position (make-position))
                                          (on-jump (constantly :ignore))
                                          (running (constantly t)))
  "Feed SNAPSHOTS to SINK. Honors POSITION's jumps and pauses/calls ON-JUMP before jumping-to frames.
   Returns :finished or :stopped"
  (loop
    (unless (funcall running) (return :stopped))
    (let ((step (next-step position (length snapshots))))
      (when (eq step :done) (return :finished))
      (play-step step snapshots sink speed on-jump position running))))

;;; ---------------------------------------------------------------------
;;; Player

(defun mark-replay (snapshot header index count faults)
  "SNAPSHOT with :replay plist for the replay row, and the player's FAULTS in
of any it was recorded with. Never recorded."
  (list* :replay (list :started (getf header :started) :index index :frames count)
         :faults (append faults (getf snapshot :faults))
         snapshot))

(defun player-alive-p ()
  (and *player* (sb-thread:thread-alive-p (player-thread *player*))))

(defun start-player (header snapshots sink &key (reset (constantly :ignored)) (speed 1)
                                              (start 0) until)
  "Play SNAPSHOTS into SINK from frame START, holding after frame UNTIL, or at the end
when UNTIL is NIL. RESET is called after every jump. Returns :started or :already-running"
  (if (player-alive-p)
      :already-running
      (let ((player (make-player :position (make-position :hold t :jump start :until until))))
        (setf (player-thread player)
              (sb-thread:make-thread (lambda () (run-player player header snapshots sink reset speed))
                                     :name "demo-player"))
        (setf *player* player)
        :started)))

(defun run-player (player header snapshots sink reset speed)
  (let ((faults '()))
    (replay-recording snapshots
                      (lambda (snapshot index)
                        (setf faults (call-player-sink
                                      sink (mark-replay snapshot header index (length snapshots) faults))))
                      :speed speed
                      :position (player-position player)
                      :on-jump reset
                      :running (lambda () (player-running player)))))

(defun call-player-sink (sink frame)
  "Call SINK on FRAME. Returns faults for next frame: () or a list holding the error string"
  (handler-case (progn (funcall sink frame) '())
    (error (e) (list (fault-string "replay sink failed" e)))))

(defun stop-player ()
  "Stop player + wait for thread to exit.
Returns :stopped, :not-joined (didn't finish in 5 seconds) or :not-running"
  (if (player-alive-p)
      (let ((thread (player-thread *player*)))
        (setf (player-running *player*) nil)
        (sb-thread:join-thread thread :default :aborted :timeout 5)
        (if (sb-thread:thread-alive-p thread) :not-joined :stopped))
      :not-running))

(defun jump-player (index)
  "Ask player to show frame INDEX.
Returns :jumping, :ignored, or :no-player"
  (cond ((not (player-alive-p)) :no-player)
        ((not (integerp index)) :ignored)
        (t (let ((position (player-position *player*)))
             (sb-thread:with-mutex ((play-position-lock position))
               (setf (play-position-jump position) index)))
           :jumping)))

(defun play-span (start until)
  "Ask the player to show frame START, play on through frame UNTIL, and hold there.
Returns :jumping or :no-player"
  (if (player-alive-p)
      (let ((position (player-position *player*)))
        (sb-thread:with-mutex ((play-position-lock position))
          (setf (play-position-jump position) start
                (play-position-until position) until
                (play-position-paused position) nil))
        :jumping)
      :no-player))

(defun pause-player (paused)
  "Hold when PAUSED is true, play when false.
Returns :paused, :playing, or :no-player"
  (if (player-alive-p)
      (let ((position (player-position *player*)))
        (sb-thread:with-mutex ((play-position-lock position))
          (setf (play-position-paused position) paused))
        (if paused :paused :playing))
      :no-player))

;;; ---------------------------------------------------------------------
;;; Checking a recording against its audit log

(defun check-recording (snapshots audit-path)
  "Whether every SPRT point in SNAPSHOTS is an :sprt-step entry of AUDIT-PATH in the recording's
seq range. Returns :consistent, :inconsistent, :broken-log, or :no-points when the recording
draws no SPRT point and so can't be checked against any log."
  (multiple-value-bind (ok logged) (sprt-points-in-log audit-path (seq-range snapshots))
    (let ((recorded (recorded-sprt-points snapshots)))
      (cond ((not ok) :broken-log)
            ((null recorded) :no-points)
            ((subsetp recorded logged :test #'equal) :consistent)
            (t :inconsistent)))))

(defun seq-range (snapshots)
  "(start . end): the session's audit start seq and the last snapshot's :audit-seq."
  (cons (getf (getf (aref snapshots 0) :session) :audit-start-seq)
        (getf (aref snapshots (1- (length snapshots))) :audit-seq)))

(defun sprt-points-in-log (path range)
  "The stream-tagged points of every :sprt-step entry in RANGE, and whether the chain verified."
  (let ((points '()))
    (let ((ok (splice::map-audit-entries
               path (lambda (entry)
                      (when (sprt-step-in-range-p entry range)
                        (setf points (append (entry-points entry) points)))))))
      (values ok points))))

(defun sprt-step-in-range-p (entry range)
  (and (eq :sprt-step (getf entry :event))
       (< (car range) (getf entry :seq) (1+ (cdr range)))))

(defun entry-points (entry)
  (list (cons :errors (getf entry :errors))
        (cons :slow (getf entry :slow))))

(defun recorded-sprt-points (snapshots)
  "Every SPRT point any snapshot draws, tagged with its stream, without repeats."
  (remove-duplicates
   (loop for snapshot across snapshots
         for sprt = (getf snapshot :sprt)
         append (mapcar (lambda (point) (cons :errors point)) (getf sprt :errors))
         append (mapcar (lambda (point) (cons :slow point)) (getf sprt :slow)))
   :test #'equal))
