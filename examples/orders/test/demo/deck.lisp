;;;; deck.lisp: tests for stepping through recorded runs beat by beat

(in-package #:splice-orders/demo-tests)

(def-suite demo-deck :in demo :description "Beats, and what each step shows.")
(in-suite demo-deck)

(defun frame-at (state &key paused-at (pinned-old 0))
  "A snapshot with just enough for status-of: act 1, STATE, and PAUSED-AT or :none"
  (list :session (list :act 1)
        :paused-at (or paused-at :none)
        :set (list :state state :pinned-old pinned-old)))

(defun act-1-frames ()
  "A short act 1: a pause before each stage, the stage running, a drain, then promoted.
The pauses and the drain run several frames, as a rehearsal does"
  (vector (frame-at :staged :paused-at 0)      ; 0  beat
          (frame-at :staged :paused-at 0)
          (frame-at :canary-5)                 ; 2
          (frame-at :canary-5)
          (frame-at :canary-5 :paused-at 1)    ; 4  beat
          (frame-at :canary-25)                ; 5
          (frame-at :promoting :pinned-old 1)  ; 6  beat
          (frame-at :promoting :pinned-old 1)
          (frame-at :swapping)                 ; 8
          (frame-at :promoted)                 ; 9  beat
          (frame-at :promoted)))

(test each-pause-drain-and-ending-starts-a-beat
  (is (equal '(0 4 6 9) (d:recording-holds (act-1-frames)))))

(test stepping-forward-skips-the-rest-of-a-wait
  (let ((frames (act-1-frames)))
    (is (= 2 (d:resume-index frames 0)))
    (is (= 5 (d:resume-index frames 4)))
    (is (= 8 (d:resume-index frames 6)))
    (is (= 10 (d:resume-index frames 9)))))

(test forward-plays-to-the-next-beat-and-back-shows-a-beat
  (let* ((recording (list :header '() :snapshots (act-1-frames)))
         (beats (d:deck-beats (list recording))))
    (is (= 6 (length beats)))
    (is (equal (list :frames recording 2 4) (d:beat-action beats 0 1)))
    (is (equal (list :frames recording 4 4) (d:beat-action beats 2 1)))
    (is (equal (list :frames recording 6 6) (d:beat-action beats 0 2)))
    (is (equal '(:chain) (d:beat-action beats 3 4)))
    (is (equal '(:tamper) (d:beat-action beats 4 5)))
    (is (equal (list :frames recording 9 9) (d:beat-action beats 4 3)))))

(test a-new-recording-opens-on-its-first-beat
  (let* ((one (list :header '() :snapshots (act-1-frames)))
         (two (list :header '() :snapshots (act-1-frames)))
         (beats (d:deck-beats (list one two))))
    (is (equal (list :frames two 0 0) (d:beat-action beats 3 4)))))

(test steps-stay-inside-the-deck
  (let ((beats (d:deck-beats '())))
    (is (= 0 (d:step-index beats 0 :back)))
    (is (= 1 (d:step-index beats 0 :forward)))
    (is (= 1 (d:step-index beats 1 :forward)))))

(test the-player-holds-after-its-span
  (let* ((frames (act-1-frames))
         (shown '())
         (position (d::make-position :hold t :jump 2 :until 4))
         (running t))
    (let ((thread (sb-thread:make-thread
                   (lambda ()
                     (d:replay-recording frames (lambda (snapshot index)
                                                  (declare (ignore snapshot))
                                                  (push index shown))
                                         :speed 0 :position position
                                         :running (lambda () running))))))
      (sleep 0.3)
      (setf running nil)
      (sb-thread:join-thread thread :default :aborted)
      (is (equal '(2 3 4) (reverse shown))))))
