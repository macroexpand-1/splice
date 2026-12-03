;;;; audit.lisp: log entries, the hash chain, repair and resume, and the
;;;; checkpoint. The reconstruction fold is tested in reconstruct.lisp.

(in-package #:splice-tests)

(def-suite audit :in splice-tests)
(in-suite audit)

;;; ---------------------------------------------------------------------
;;; Making values loggable

(test flatten-newlines
  (is (string= "a b c" (splice::flatten-newlines (format nil "a~%b~cc" #\Return)))))

(test sanitize-keeps-readable-atoms
  (dolist (value (list 1 2.5 :kw 'sym "plain" nil t))
    (is (equal value (splice::sanitize-for-log value)))))

(test sanitize-flattens-strings-inside-conses
  (is (equal '(:a ("x y") . "z w")
             (splice::sanitize-for-log
              (list* :a (list (format nil "x~%y")) (format nil "z~%w"))))))

(test sanitize-describes-conditions
  (is (equal '(:condition "SIMPLE-ERROR" "boom here")
             (splice::sanitize-for-log
              (make-condition 'simple-error :format-control "boom~%here")))))

(test sanitize-hashes-unreadable-objects
  (let ((logged (splice::sanitize-for-log (make-opaque-thing :x 1))))
    (is (eq :opaque (first logged)))
    (is (= 16 (length (second logged))))
    (is (equal logged (splice::sanitize-for-log (make-opaque-thing :x 1)))))
  (is (eq :opaque (first (splice::sanitize-for-log #'car)))))

(test timestamp-is-iso-8601-utc-with-milliseconds
  (let ((ts (splice::timestamp-string)))
    (is (= 24 (length ts)))
    (is (char= #\T (char ts 10)))
    (is (char= #\. (char ts 19)))
    (is (char= #\Z (char ts 23)))
    (is (every #'digit-char-p (remove-if (lambda (c) (find c "-T:.Z")) ts)))))

;;; ---------------------------------------------------------------------
;;; Writing entries

(test audit-without-a-log-is-a-no-op
  (let ((splice:*audit-log* nil))
    (is (eq :unlogged (splice:audit :probe :n 1)))))

(test audit-returns-sequence-numbers
  (with-audit-log (path)
    (is (= 1 (splice:audit :probe :n 1)))
    (is (= 2 (splice:audit :probe :n 2)))))

(test an-entry-carries-its-envelope-and-fields
  (with-audit-log (path)
    (splice:audit :probe :n 7 :note (format nil "two~%lines"))
    (let ((entry (first (log-entries path))))
      (is (= 1 (getf entry :seq)))
      (is (string= "genesis" (getf entry :prev-hash)))
      (is (= 12 (length (getf entry :boot-id))))
      (is (eq :probe (getf entry :event)))
      (is (= 7 (getf entry :n)))
      (is (string= "two lines" (getf entry :note))))
    (is (= 1 (length (log-lines path))))))

(test each-entry-hashes-the-previous-line
  (with-audit-log (path)
    (splice:audit :probe :n 1)
    (splice:audit :probe :n 2)
    (destructuring-bind (first-line second-line) (log-lines path)
      (declare (ignore second-line))
      (is (string= (splice:sha256-hex first-line)
                   (getf (second (log-entries path)) :prev-hash))))))

;;; ---------------------------------------------------------------------
;;; The chain

(test an-untouched-chain-verifies
  (with-audit-log (path)
    (three-entry-log)
    (is (equal '(t 3 nil :intact) (multiple-value-list (splice:verify-audit-chain path))))))

(test an-edited-entry-breaks-the-next-link
  (with-audit-log (path)
    (three-entry-log)
    (with-tampered-copy
      path
      (lambda (lines)
        (list (first lines)
              (uiop:frob-substrings (second lines) '(":N 2") ":N 9")
              (third lines)))
      (lambda (copy)
        (is (equal '(nil 2 3 :hash-mismatch) (multiple-value-list (splice:verify-audit-chain copy))))))))

(test a-deleted-entry-breaks-the-chain
  (with-audit-log (path)
    (three-entry-log)
    (with-tampered-copy path (lambda (lines) (list (first lines) (third lines)))
      (lambda (copy)
        (is (equal '(nil 1 3 :hash-mismatch) (multiple-value-list (splice:verify-audit-chain copy))))))))

;;; ---------------------------------------------------------------------
;;; Opening and resuming

(test opening-an-existing-log-refuses-and-leaves-it-alone
  (with-temp-log-path (path)
    (splice:open-audit-log path)
    (splice:audit :probe :n 1)
    (splice:close-audit-log)
    (signals error (splice:open-audit-log path))
    (is (= 1 (length (log-lines path))))))

(test deleting-a-log-says-what-it-found
  (with-temp-log-path (path)
    (is (eq :absent (splice:delete-audit-log path)))
    (splice:open-audit-log path)
    (splice:close-audit-log)
    (is (eq :deleted (splice:delete-audit-log path)))
    (is (null (probe-file path)))))

(test resuming-a-missing-log-starts-a-chain-with-a-boot
  (with-temp-log-path (path)
    (splice:resume-audit-log path)
    (splice:close-audit-log)
    (let ((entry (first (log-entries path))))
      (is (eq :boot (getf entry :event)))
      (is (= 1 (getf entry :seq)))
      (is (string= "genesis" (getf entry :prev-hash)))
      (is (string= splice::*boot-id* (getf entry :full-boot-id))))))

(test resuming-continues-the-chain
  (with-temp-log-path (path)
    (splice:open-audit-log path)
    (splice:audit :probe :n 1)
    (splice:audit :probe :n 2)
    (splice:close-audit-log)
    (splice:resume-audit-log path)
    (splice:audit :probe :n 3)
    (splice:close-audit-log)
    (let ((entries (log-entries path)))
      (is (equal '(1 2 3 4) (mapcar (lambda (e) (getf e :seq)) entries)))
      (is (eq :boot (getf (third entries) :event))))
    (is-true (splice:verify-audit-chain path))))

(test resuming-refuses-a-broken-chain
  (with-temp-log-path (path)
    (splice:open-audit-log path)
    (splice:audit :probe :n 1)
    (splice:close-audit-log)
    (with-open-file (out path :direction :output :if-exists :append)
      (write-line "(:SEQ 2 :PREV-HASH \"forged\" :EVENT :PROBE)" out))
    (signals error (splice:resume-audit-log path))))

;;; ---------------------------------------------------------------------
;;; Closing under writers

(test auditing-a-closed-log-is-unlogged
  (with-temp-log-path (path)
    (let ((log (splice:open-audit-log path)))
      (splice:close-audit-log)
      (let ((splice:*audit-log* log))
        (is (eq :unlogged (splice:audit :probe :n 1)))))))

(test closing-under-writers-loses-no-line-and-signals-nothing
  (with-temp-log-path (path)
    (let* ((log (splice:open-audit-log path))
           (threads (loop repeat 4
                          collect (sb-thread:make-thread
                                   (lambda () (audit-until-closed log))))))
      (sleep 0.005)
      (splice:close-audit-log)
      (let ((landed (mapcar #'sb-thread:join-thread threads)))
        (is (every #'integerp landed))
        (is (= (reduce #'+ landed) (length (log-lines path))))
        (is-true (splice:verify-audit-chain path))))))

;;; ---------------------------------------------------------------------
;;; Torn tails

(test a-torn-last-line-is-reported-not-signaled
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (append-octets path (torn-line-octets))
    (is (equal '(nil 2 3 :torn-tail)
               (multiple-value-list (splice:verify-audit-chain path))))))

(test an-unreadable-whole-line-is-not-a-torn-tail
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (with-open-file (out path :direction :output :if-exists :append)
      (write-line "(:SEQ 3 :TS" out))
    (is (equal '(nil 2 3 :unreadable)
               (multiple-value-list (splice:verify-audit-chain path))))))

(test resuming-cuts-a-torn-tail-audits-the-cut
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (let ((torn (torn-line-octets)))
      (append-octets path torn)
      (splice:resume-audit-log path)
      (splice:close-audit-log)
      (let ((cut (third (log-entries path))))
        (is (eq :torn-tail (getf cut :event)))
        (is (= 2 (getf cut :after-seq)))
        (is (= (length torn) (getf cut :bytes)))
        (is (string= (splice::sha256-octets-hex torn) (getf cut :sha256))))
      (is (eq :boot (getf (fourth (log-entries path)) :event)))
      (is-true (splice:verify-audit-chain path)))))

(test resuming-completes-a-missing-newline
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (splice::truncate-file path (1- (octet-length path)))
    (splice:resume-audit-log path)
    (splice:close-audit-log)
    (is (equal '(:probe :probe :boot)
               (mapcar (lambda (e) (getf e :event)) (log-entries path))))
    (is-true (splice:verify-audit-chain path))))

(test resuming-refuses-an-unreadable-whole-line
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (with-open-file (out path :direction :output :if-exists :append)
      (write-line "(:SEQ 3 :TS" out))
    (signals error (splice:resume-audit-log path))))

(test a-log-that-is-only-a-torn-line-resumes-at-genesis
  (with-temp-log-path (path)
    (close (splice::open-checkpoint path 0 "genesis"))
    (append-octets path (torn-line-octets))
    (splice:resume-audit-log path)
    (splice:close-audit-log)
    (let ((cut (first (log-entries path))))
      (is (eq :torn-tail (getf cut :event)))
      (is (= 0 (getf cut :after-seq)))
      (is (string= "genesis" (getf cut :prev-hash))))
    (is-true (splice:verify-audit-chain path))))

(test the-chain-tail-passes-over-a-torn-last-line
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (let ((intact (multiple-value-list (splice::chain-tail path))))
      (append-octets path (torn-line-octets))
      (is (equal intact (multiple-value-list (splice::chain-tail path)))))))

(test an-unverified-read-signals-on-a-torn-line
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (append-octets path (torn-line-octets))
    (signals error (splice::map-audit-entries path nil :verify nil))))

(test an-entry-reads-the-same-under-any-reader-settings
  (let ((line (with-standard-io-syntax (prin1-to-string (list :seq 10 :llr 1.5)))))
    (let ((*read-base* 16)
          (*read-default-float-format* 'double-float))
      (is (equal (list :seq 10 :llr 1.5) (splice::entry-of-line line))))))

;;; ---------------------------------------------------------------------
;;; Durability and the checkpoint

(test every-entry-leaves-a-checkpoint-at-the-tail
  (with-temp-log-path (path)
    (write-probe-log path 3)
    (multiple-value-bind (seq hash) (splice::read-checkpoint path)
      (is (= 3 seq))
      (is (string= (splice:sha256-hex (third (log-lines path))) hash)))))

(test lines-cut-from-the-end-show-as-truncated
  (with-temp-log-path (path)
    (write-probe-log path 3)
    (splice::truncate-file path (first-line-octets path))
    (is (equal '(nil 1 nil :truncated)
               (multiple-value-list (splice:verify-audit-chain path))))
    (signals error (splice:resume-audit-log path))
    (signals error (splice:reconstruct-state path))))

(test a-log-one-entry-ahead-of-its-checkpoint-verifies
  (with-temp-log-path (path)
    (write-probe-log path 3)
    (close (splice::open-checkpoint path 2 (splice:sha256-hex (second (log-lines path)))))
    (is (equal '(t 3 nil :intact)
               (multiple-value-list (splice:verify-audit-chain path))))))

(test a-log-without-its-checkpoint-is-unanchored-until-anchored
  (with-temp-log-path (path)
    (write-probe-log path 3)
    (delete-file (splice::checkpoint-path path))
    (is (equal '(nil 3 nil :unanchored)
               (multiple-value-list (splice:verify-audit-chain path))))
    (signals error (splice:resume-audit-log path))
    (is (= 3 (splice:anchor-audit-log path)))
    (splice:resume-audit-log path)
    (splice:close-audit-log)
    (is-true (splice:verify-audit-chain path))))

(test an-unreadable-checkpoint-fails-verification
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (with-open-file (out (splice::checkpoint-path path) :direction :output
                                                        :if-exists :supersede)
      (write-line "not a checkpoint" out))
    (is (eq :unreadable-checkpoint
            (nth-value 3 (splice:verify-audit-chain path))))))

(test a-deleted-log-with-its-checkpoint-left-refuses-to-resume
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (delete-file path)
    (signals error (splice:resume-audit-log path))))

(test a-deleted-log-with-its-checkpoint-left-refuses-to-open
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (delete-file path)
    (signals error (splice:open-audit-log path))
    (is (null (probe-file path)))
    (is (= 2 (splice::read-checkpoint path)))))

(test a-torn-line-the-checkpoint-covers-refuses-without-cutting
  (with-temp-log-path (path)
    (write-probe-log path 3)
    (splice::truncate-file path (- (octet-length path) 2))
    (let ((before (octet-length path)))
      (signals error (splice:resume-audit-log path))
      (is (= before (octet-length path))))))

(test an-unanchored-torn-log-refuses-without-cutting
  (with-temp-log-path (path)
    (write-probe-log path 2)
    (append-octets path (torn-line-octets))
    (delete-file (splice::checkpoint-path path))
    (let ((before (octet-length path)))
      (signals error (splice:resume-audit-log path))
      (is (= before (octet-length path))))))

(test deleting-a-log-deletes-its-checkpoint
  (with-temp-log-path (path)
    (write-probe-log path 1)
    (is (eq :deleted (splice:delete-audit-log path)))
    (is (null (probe-file (splice::checkpoint-path path))))))

(test a-failed-fsync-signals
  (signals error (splice::fsync-fd -1)))

(test a-failed-write-refuses-every-later-entry
  (with-temp-log-path (path)
    (let ((log (splice:open-audit-log path)))
      (splice:audit :probe :n 1)
      (close (splice::audit-log-checkpoint log))
      (signals error (splice:audit :probe :n 2))
      (signals error (splice:audit :probe :n 3))
      (splice:close-audit-log)
      (is (equal '(t 2 nil :intact)
                 (multiple-value-list (splice:verify-audit-chain path)))))))

(test reopening-a-checkpoint-overwrites-it-in-place
  (with-temp-log-path (path)
    (write-probe-log path 3)
    (close (splice::open-checkpoint path 3 (splice:sha256-hex (third (log-lines path)))))
    (is (= 86 (with-open-file (in (splice::checkpoint-path path)
                                  :element-type '(unsigned-byte 8))
                (file-length in))))
    (is (eq :anchored (splice::check-anchor path)))))

(test a-log-verifies-while-it-is-written
  (with-temp-log-path (path)
    (let* ((log (splice:open-audit-log path))
           (reasons (verify-while-writing log path)))
      (is (every (lambda (reason) (eq :intact reason)) reasons)
          "~s" (remove-duplicates reasons)))))

(test the-open-log-reads-only-what-it-has-synced
  "A line half appended and a checkpoint half overwritten, as a writer on
another thread leaves them mid-write, don't count against the open log. Once
it is closed they do"
  (with-temp-log-path (path)
    (splice:open-audit-log path)
    (splice:audit :probe :n 1)
    (splice:audit :probe :n 2)
    (append-to-file path "(:seq 3 :ts \"20")
    (overwrite-file-start (splice::checkpoint-path path) "xxxx")
    (is (eq :intact (nth-value 3 (splice:verify-audit-chain path))))
    (is (= 2 (length (log-entries path))))
    (splice:close-audit-log)
    (is (eq :torn-tail (nth-value 3 (splice:verify-audit-chain path))))))

(test the-open-log-shows-lines-cut-from-its-end
  (with-temp-log-path (path)
    (splice:open-audit-log path)
    (splice:audit :probe :n 1)
    (splice:audit :probe :n 2)
    (splice::truncate-file path (1+ (length (first (log-lines path)))))
    (is (eq :truncated (nth-value 3 (splice:verify-audit-chain path))))))
