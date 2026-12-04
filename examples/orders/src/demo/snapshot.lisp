;;;; snapshot.lisp

(in-package #:splice-orders/demo)

(defconstant +snapshot-version+ 3
  "Changes whenever a snapshot field changes meaning or shape")

(defparameter *snapshot-fields*
  '(:version :seq :elapsed-ms :audit-seq :paused-at :session :set :functions
    :class :orders :canary-born :threads :sprt :stage :passed :rollback :anomaly
    :faults :replay)
  "Every top-level field of a version 3 snapshot, in printed order, then
:REPLAY, which only the player adds and nothing records.")

(defvar *current-act* nil
  "The act on screen for the snapshot's :session. Set by the act driver")

(defvar *act-outcome* :none
  "How the current or last act's session ended: :none before the first act, :running,
:finished, or the fault string of the error that ended it. Set by the act driver;
the sampler shows a crash in every frame's faults")

(defun snapshot-get (snapshot field)
  "FIELD of SNAPSHOT. It signals on the field the contract doesn't have so it
fails loudly instead of reading NIL"
  (assert (member field *snapshot-fields*) (field)
          "~s is not a snapshot field" field)
  (getf snapshot field))

;;; ---------------------------------------------------------------------
;;; SPRT walk

;;; A walk is a plist: :stage, :trimmed, :upper, :budget, :first-ms (when the
;;; stage's first step was logged, or :none before it), then the :errors and
;;; :slow points.

(defun make-walk (stage trimmed bounds first-ms errors slow)
  (list :stage stage
        :trimmed trimmed
        :upper (getf bounds :upper)
        :budget (getf bounds :budget)
        :first-ms first-ms
        :errors errors
        :slow slow))

(defun start-walk (stage)
  "An empty walk for STAGE. Bounds are filled in when the frame finishes"
  (make-walk stage nil '() :none '() '()))

(defun walk-first-ms (walk step)
  "When WALK's stage logged its first step: WALK's own time, otherwise STEP's"
  (let ((first-ms (getf walk :first-ms)))
    (if (eq first-ms :none)
        (ts-ms (getf step :ts))
        first-ms)))

(defun add-point (points point)
  "POINTS with POINT, which is a (n . log-odds) pair. Unchanged when POINT is 0
   (the stream hasn't started or already drawn"
  (if (or (zerop (car point))
          (eql (car point) (car (first (last points)))))
      points
      (append points (list point))))

(defun extend-walk (walk step)
  "WALK with the two points one :SPRT-STEP entry"
  (make-walk (getf walk :stage) (getf walk :trimmed) '() (walk-first-ms walk step)
             (add-point (getf walk :errors) (getf step :errors))
             (add-point (getf walk :slow) (getf step :slow))))

(defun fold-step (walk step)
  "Extend WALK with STEP (or start a fresh walk when STEP is from another stage)"
  (extend-walk (if (eql (getf step :stage) (getf walk :stage))
                   walk
                   (start-walk (getf step :stage)))
               step))

(defun finish-walk (walk bounds tail)
  "WALK with this frame's BOUNDS. Mark trimmed if TAIL says the audit tail no longer
   reached back to the cursor"
  (make-walk (getf walk :stage)
             (or (getf walk :trimmed) (eq tail :trimmed))
             bounds
             (getf walk :first-ms)
             (getf walk :errors)
             (getf walk :slow)))

(defun next-sprt (walk readings)
  "WALK advanced by the frame's :SPRT-STEP. Each step's :STAGE decides whether it
   extends the walk or starts a new one."
  (finish-walk (reduce #'fold-step (getf readings :sprt-steps) :initial-value walk)
               (getf readings :bounds)
               (getf readings :tail)))

;;; ---------------------------------------------------------------------
;;; Passed stages
;;; A stage summary is a plist: :fraction :budget :observations :scored, then
;;; :errors, a test plist, and :latency, a test plist with :threshold-ms or
;;; :unscored or :untested. A test plist is splice's mixture snapshot:
;;; :signal :kind :hits :misses :null-share :log-odds :log-reject.

(defun fold-passed (passed finished)
  "PASSED, oldest first, with FINISHED, a stage summary or :none, added at the end"
  (if (eq finished :none)
      passed
      (append passed (list finished))))

;;; ---------------------------------------------------------------------
;;; Rollback
;;; :none until a :rollback-decision entry, then a plist: :cause (the trigger's
;;; kind), :test (the rejecting test's plist with its :n, or :none for a trigger
;;; that is not a test), :decided-ms, and :restored, which is :pending until a
;;; :rollback-complete entry and then (:ms :verified :reversal).

(defun ts-digits (ts start end)
  (parse-integer ts :start start :end end))

(defun ts-ms (ts)
  "Milliseconds since 1900 for TS, an audit timestamp like 2026-12-03T22:09:42.403Z"
  (+ (* 1000 (encode-universal-time (ts-digits ts 17 19) (ts-digits ts 14 16) (ts-digits ts 11 13)
                                    (ts-digits ts 8 10) (ts-digits ts 5 7) (ts-digits ts 0 4) 0))
     (ts-digits ts 20 23)))

(defun make-rollback (cause test decided-ms restored)
  (list :cause cause :test test :decided-ms decided-ms :restored restored))

(defun decided-rollback (entry)
  "The rollback a :ROLLBACK-DECISION ENTRY starts. Its :TRIGGER is like
(:SPRT-REJECT (:N 37 :SIGNAL :ERRORS ...)) for a test, otherwise (kind ...)"
  (let ((trigger (getf entry :trigger)))
    (make-rollback (first trigger)
                   (if (eq :sprt-reject (first trigger)) (second trigger) :none)
                   (ts-ms (getf entry :ts))
                   :pending)))

(defun restoration (entry)
  (list :ms (ts-ms (getf entry :ts))
        :verified (getf entry :restoration-verified)
        :reversal (getf entry :reversal)))

(defun restored-rollback (rollback entry)
  "ROLLBACK finished by a :ROLLBACK-COMPLETE ENTRY. A decision this session never saw
is :unknown, so a missed entry shows as unknown and never as a wrong number"
  (if (eq rollback :none)
      (make-rollback :unknown :none :unknown (restoration entry))
      (make-rollback (getf rollback :cause) (getf rollback :test) (getf rollback :decided-ms)
                     (restoration entry))))

(defun fold-rollback (rollback entry)
  "ROLLBACK after one :ROLLBACK-DECISION or :ROLLBACK-COMPLETE ENTRY"
  (ecase (getf entry :event)
    (:rollback-decision (decided-rollback entry))
    (:rollback-complete (restored-rollback rollback entry))))

;;; ---------------------------------------------------------------------
;;; Anomalies
;;; :none until the first :canary-anomaly entry, then (:count :cause): how many
;;; failed tasks on new code the session logged, and the newest one's error text.

(defun fold-anomaly (anomaly entry)
  "ANOMALY after one :CANARY-ANOMALY ENTRY"
  (list :count (if (eq anomaly :none) 1 (1+ (getf anomaly :count)))
        :cause (getf entry :cause)))

;;; ---------------------------------------------------------------------
;;; Snapshots

(defun empty-snapshot ()
  "Session's first frame folds from. Empty stage 0 walk, no stage, nothing passed"
  (list :version +snapshot-version+ :seq -1 :audit-seq 0 :session '()
        :sprt (start-walk 0) :stage :none :passed '() :rollback :none :anomaly :none))

(defun snapshot-for-session (snapshot started)
  "SNAPSHOT if it belongs to the sesion published at STARTED. Otherwsie a fresh
   empty snapshot, so one session's walk never runs into the next one's"
  (if (eql started (getf (getf snapshot :session) :started))
      snapshot
      (empty-snapshot)))

(defun next-snapshot (previous readings)
  "Snapshot after PREVIOUS, given READINGS taken from the image"
  (list :version +snapshot-version+
        :seq (1+ (getf previous :seq))
        :elapsed-ms (getf readings :elapsed-ms)
        :audit-seq (getf readings :audit-seq)
        :paused-at (getf readings :paused-at)
        :session (getf readings :session)
        :set (getf readings :set)
        :functions (getf readings :functions)
        :class (getf readings :class)
        :orders (getf readings :orders)
        :canary-born (getf readings :canary-born)
        :threads (getf readings :threads)
        :sprt (next-sprt (getf previous :sprt) readings)
        :stage (getf readings :stage)
        :passed (fold-passed (getf previous :passed) (getf readings :finished))
        :rollback (reduce #'fold-rollback (getf readings :rollback-entries)
                          :initial-value (getf previous :rollback))
        :anomaly (reduce #'fold-anomaly (getf readings :anomaly-entries)
                         :initial-value (getf previous :anomaly))
        :faults (getf readings :faults)))

;;; ---------------------------------------------------------------------
;;; Text form
;;; One snapshot per line.

(defun write-snapshot (form stream)
  "Print FORM readably on the one line of STREAM"
  (with-standard-io-syntax
    (let ((*package* (find-package '#:splice-orders/demo))
          (*print-readably* t)
          (*print-pretty* nil))
      (prin1 form stream)
      (terpri stream))))


(defun read-snapshot (stream)
  "Next form on STREAM. :EOF at the end or a line cut short"
  (with-standard-io-syntax
    (let ((*package* (find-package '#:splice-orders/demo))
          (*read-eval* nil))
      (handler-case (read stream nil :eof)
        (end-of-file () :eof)))))

(defun read-all-snapshots (stream)
  "Every form left on STREAM (in order)"
  (loop for form = (read-snapshot stream)
        until (eq form :eof)
        collect form))
