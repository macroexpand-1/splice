;;;; deck.lisp: the talk as a list of beats, for stepping forwards and backwards through
;;;; recorded runs. Pure: the view carries out what these functions decide.

(in-package #:splice-orders/demo)

(defparameter *beat-statuses* '(:paused :draining :promoted :rolled-back)
  "Statuses whose first frame starts a beat. The first frame of a recording starts one too")

(defparameter *waiting-statuses* '(:paused :draining)
  "Statuses that wait on the presenter. Stepping forward skips the rest of the wait")

;;; ---------------------------------------------------------------------
;;; Beats within one recording

(defun beat-key (snapshot)
  "What tells two beats apart: the status and which stage a pause is at"
  (list (status-of snapshot) (getf snapshot :paused-at)))

(defun beat-start-p (previous snapshot)
  "True when SNAPSHOT starts a beat, given the frame before it, PREVIOUS, or NIL"
  (or (null previous)
      (and (member (status-of snapshot) *beat-statuses*)
           (not (equal (beat-key previous) (beat-key snapshot))))))

(defun recording-holds (snapshots)
  "The index of every frame in SNAPSHOTS, a vector, that starts a beat, in order"
  (loop for index from 0 below (length snapshots)
        for previous = nil then snapshot
        for snapshot = (aref snapshots index)
        when (beat-start-p previous snapshot)
          collect index))

(defun resume-index (snapshots hold)
  "The frame to play from when leaving the beat held at HOLD: the first after the wait,
when HOLD waits on the presenter, otherwise the next one. Never past the last frame"
  (let ((last (1- (length snapshots)))
        (key (beat-key (aref snapshots hold))))
    (if (member (status-of (aref snapshots hold)) *waiting-statuses*)
        (or (loop for index from (1+ hold) to last
                  unless (equal key (beat-key (aref snapshots index)))
                    return index)
            last)
        (min last (1+ hold)))))

;;; ---------------------------------------------------------------------
;;; The deck: every recording's beats, then the audit trail's two

(defun deck-beats (recordings)
  "A vector of beats: each of RECORDINGS' holds, in order, then the chain check and the
tamper check. RECORDINGS are plists of :header and :snapshots"
  (coerce (append (mapcan #'frame-beats recordings)
                  (list (list :kind :chain) (list :kind :tamper)))
          'vector))

(defun frame-beats (recording)
  (mapcar (lambda (hold) (list :kind :frames :recording recording :hold hold))
          (recording-holds (getf recording :snapshots))))

(defun beat-action (beats from to)
  "What moving from beat FROM to beat TO of BEATS shows. Stepping one beat forward within a
recording plays the frames between; any other move shows TO's first frame and holds.
Returns (:frames recording start until), (:chain) or (:tamper)"
  (let ((target (aref beats to)))
    (ecase (getf target :kind)
      (:chain (list :chain))
      (:tamper (list :tamper))
      (:frames (list :frames (getf target :recording)
                     (if (playable-step-p beats from to)
                         (resume-index (getf (getf target :recording) :snapshots)
                                       (getf (aref beats from) :hold))
                         (getf target :hold))
                     (getf target :hold))))))

(defun playable-step-p (beats from to)
  "True when TO is the beat right after FROM in the same recording"
  (and (= to (1+ from))
       (eq :frames (getf (aref beats from) :kind))
       (eq (getf (aref beats from) :recording) (getf (aref beats to) :recording))))

(defun step-index (beats at direction)
  "The beat one step in DIRECTION, :forward or :back, from AT, kept within BEATS"
  (ecase direction
    (:forward (min (1- (length beats)) (1+ at)))
    (:back (max 0 (1- at)))))
