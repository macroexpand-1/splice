;;;; chain.lisp: act 3's reading of the audit log: the chain check, what the log
;;;; recorded, and the tampered copy.

(in-package #:splice-orders/demo)

(defparameter *tampered-line* 40
  "The zero-based line the tamper check edits, so entry 41")

(defparameter *routine-events*
  '(:sprt-step :task-sample :contract-result :instance-migration :canary-anomaly)
  "Events too frequent to list one by one. Act 3 counts them instead")

;;; ---------------------------------------------------------------------
;;; The chain check

(defun chain-result (path)
  "Does the log at PATH chains, how many entries it holds, and the first
one to not trust. :REASON is VERIFY-AUDIT-CHAIN's reason"
  (multiple-value-bind (ok verified break-seq reason) (splice:verify-audit-chain path)
    (declare (ignore verified))
    (list :ok ok
          :reason reason
          :entries (line-count path)
          :break-seq break-seq
          :first-bad-seq (first-bad-seq reason break-seq))))

(defun line-count (path)
  "How many lines the file at PATH holds, whether or not they read"
  (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
    (loop while (read-line in nil nil) count t)))

(defun first-bad-seq (reason break-seq)
  "The first entry not to trust, given VERIFY-AUDIT-CHAIN's REASON and BREAK-SEQ, or NIL.
A hash mismatch at BREAK-SEQ means the entry before it was changed; a line that
doesn't read is itself the bad entry; the anchor reasons name no entry"
  (ecase reason
    (:intact nil)
    (:hash-mismatch (1- break-seq))
    ((:unreadable :torn-tail) break-seq)
    ((:unanchored :truncated :unreadable-checkpoint) nil)))

(defun reconstruction-text (path)
  "One line saying whether state rebuilt from the log, at PATH, matches the live image"
  (multiple-value-bind (ok mismatches) (splice:verify-reconstruction path)
    (if ok
        "State rebuilt from the log matches the live image"
        (format nil "State rebuilt from the log differs in ~d place~:p" (length mismatches)))))

;;; ---------------------------------------------------------------------
;;; What the log recorded

(defun log-story (path)
  "What the log at PATH recorded: :ENTRIES, :ACTS (each a list of milestone plists,
starting at a registration) and :ROUTINE, an (event . count) per routine event"
  (let ((records (log-records path)))
    (list :entries (length records)
          :acts (split-acts (mapcar #'milestone (remove-if #'routine-p records)))
          :routine (routine-counts records))))

(defun log-records (path)
  "Every readable line of the log at PATH as (entry . line), oldest first"
  (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
    (loop for line = (read-line in nil) while line
          for entry = (splice::read-entry-or-unreadable line)
          unless (eq entry :unreadable)
            collect (cons entry line))))

(defun record-event (record)
  (getf (car record) :event))

(defun routine-p (record)
  (member (record-event record) *routine-events*))

(defun routine-counts (records)
  "One (event . count) per routine event in RECORDS, most frequent first"
  (let ((events (mapcar #'record-event (remove-if-not #'routine-p records))))
    (sort (mapcar (lambda (event) (cons event (count event events)))
                  (remove-duplicates events))
          #'> :key #'cdr)))

(defun milestone (record)
  "The row act 3 shows for RECORD, an (entry . line)"
  (let ((entry (car record)))
    (list :seq (getf entry :seq)
          :time (clock-time (getf entry :ts))
          :event (getf entry :event)
          :detail (milestone-detail entry)
          :hash (subseq (splice:sha256-hex (cdr record)) 0 8))))

(defun clock-time (timestamp)
  "HH:MM:SS from an ISO 8601 TIMESTAMP"
  (subseq timestamp 11 19))

(defun split-acts (milestones)
  "MILESTONES grouped into acts, a new act at each :PATCH-REGISTERED, oldest first"
  (reverse (mapcar #'reverse (reduce #'add-milestone milestones :initial-value '()))))

(defun add-milestone (acts milestone)
  "ACTS, newest first and each newest first, with MILESTONE added"
  (if (or (null acts) (eq :patch-registered (getf milestone :event)))
      (cons (list milestone) acts)
      (cons (cons milestone (first acts)) (rest acts))))

(defun milestone-detail (entry)
  "What ENTRY did, in a few plain words"
  (case (getf entry :event)
    (:patch-registered (format nil "~(~a~) · ~a"
                               (symbol-name (getf entry :patch-set)) (getf entry :ticket)))
    (:install (format nil "~d functions, ~d method~:p shimmed"
                      (length (getf entry :shimmed-functions))
                      (length (getf entry :shimmed-methods))))
    (:class-shape (shape-detail (getf entry :shape)))
    (:canary-transition (format nil "~(~a → ~a~)" (getf entry :from) (getf entry :to)))
    (:promotion "New code installed for good")
    (:rollback-decision (trigger-detail (getf entry :trigger)))
    (:rollback-complete (if (getf entry :restoration-verified)
                            "Restoration verified"
                            "Restoration not verified"))
    (t "")))

(defun shape-detail (shape)
  (case shape
    (:union "Order holds both shapes")
    (:new "Order takes the new shape")
    (:original "Order back to the old shape")
    (t (format nil "Order shape: ~(~a~)" shape))))

(defun trigger-detail (trigger)
  "What made the set roll back, from a :TRIGGER like (:SPRT-REJECT (:N 38 :SIGNAL :ERRORS ...))"
  (if (eq :sprt-reject (first trigger))
      (format nil "~:(~a~) test rejected at ~d"
              (getf (second trigger) :signal) (getf (second trigger) :n))
      (format nil "Triggered by ~(~a~)" (first trigger))))

;;; ---------------------------------------------------------------------
;;; The tampered copy

(defun tamper-position (text)
  "Where the tamper check edits TEXT, one log line: its first digit after the event name,
so the edit changes what the entry recorded rather than its seq"
  (let ((at (position-if #'digit-char-p text :start (or (search ":EVENT" text) (length text)))))
    (or at (error "No digit after :EVENT to tamper with in ~s" text))))

(defun bumped-digit (char)
  (digit-char (mod (1+ (digit-char-p char)) 10)))

(defun tamper-line (text)
  "TEXT with one digit changed: the one edit the tamper check makes"
  (let ((at (tamper-position text))
        (edited (copy-seq text)))
    (setf (char edited at) (bumped-digit (char text at)))
    edited))

(defun call-with-tampered-copy (path fn &key (line *tampered-line*))
  "Call FN with the path of a copy of the log at PATH that has one digit changed
on LINE. The copy has a fresh name and is deleted afterwards; PATH is only read.
Returns what FN returns."
  (let ((copy (fresh-temp-path "splice-demo-tampered")))
    (unwind-protect
         (progn (write-tampered-copy path copy line)
                (funcall fn copy))
      (uiop:delete-file-if-exists copy))))

(defun fresh-temp-path (prefix)
  "A path in the temp directory named PREFIX plus a random number, so two runs
on one machine never share it"
  (merge-pathnames (format nil "~a-~d.log" prefix
                           (random most-positive-fixnum (make-random-state t)))
                   (uiop:temporary-directory)))

(defun write-tampered-copy (path copy line)
  (with-open-file (in path)
    (with-open-file (out copy :direction :output :if-exists :error)
      (loop for text = (read-line in nil) while text
            for i from 0
            do (write-line (if (= i line) (tamper-line text) text) out)))))

(defun tamper-story (path &key (line *tampered-line*))
  "The link the tamper check breaks in the log at PATH: the edited entry before and after,
both of its hashes, and the hash the next entry still holds as its :PREV-HASH"
  (destructuring-bind (original next) (lines-from path line 2)
    (let ((edited (tamper-line original))
          (at (tamper-position original)))
      (list :seq (1+ line)
            :event (getf (splice::entry-of-line original) :event)
            :before (excerpt original at)
            :after (excerpt edited at)
            :old-hash (splice:sha256-hex original)
            :new-hash (splice:sha256-hex edited)
            :next-seq (+ 2 line)
            :next-prev-hash (getf (splice::entry-of-line next) :prev-hash)))))

(defun lines-from (path start count)
  "COUNT lines of the file at PATH from zero-based line START"
  (with-open-file (in path)
    (loop for text = (read-line in nil) while text
          for i from 0
          when (<= start i) collect text into lines
          until (= (length lines) count)
          finally (return lines))))

(defun excerpt (text at)
  "The characters of TEXT around position AT, as (:prefix :char :suffix)"
  (list :prefix (subseq text (max 0 (- at 34)) at)
        :char (string (char text at))
        :suffix (subseq text (1+ at) (min (length text) (+ at 30)))))
