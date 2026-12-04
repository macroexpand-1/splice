;;;; render.lisp: tests for the demo's renderers and act 3's chain checks

(in-package #:splice-orders/demo-tests)

(def-suite demo-render :in demo :description "Renderers and chain strip, no CLOG.")
(in-suite demo-render)

(defun frame-text (previous next)
  "Every string RENDER-FRAME gives for PREVIOUS to NEXT, joined."
  (format nil "~{~a~}" (d:render-frame previous next)))

(defun strip-html (snapshot)
  "The verdict strip's HTML for SNAPSHOT, before it is escaped into a script"
  (d::tiles-html (d::strip-tiles snapshot)))

(defun big-is (text html)
  "True when HTML has a tile whose big number is exactly TEXT"
  (search (format nil "<div class='tile-big'>~a</div>" text) html))

(test fresh-page-draws-everything
  (dolist (fixture (all-fixtures))
    (let ((strings (d:render-frame nil fixture)))
      (is (= 7 (length strings)))
      (is (equal (d::set-mode "live") (first strings))))))

(test idle-frame-draws-nothing
  (dolist (fixture (all-fixtures))
    (is (null (d:render-frame fixture fixture)))))

(test the-page-opens-on-the-patch
  (let ((page (d:page-html)))
    (is (search "Splice" page))
    (is (search "116.909996" page))
    (is (search "11,691<small>cents" page))
    (is (search "for 9 × $12.99" page))
    (is (search "5 → 25 → 100%" page))))

(test the-old-code-really-stores-the-float
  "The opening's numbers come from the original PRICE-ORDER, not from a constant"
  (let ((example (d::price-both-ways 9 1299)))
    (is (typep (getf example :old) 'float))
    (is (/= 11691/100 (getf example :old)) "the float is not the exact total")
    (is (= 11691 (getf example :new)))))

;;; ---------------------------------------------------------------------
;;; The verdict strip

(test odds-read-as-plain-odds
  (is (equal "200 : 1" (d::odds-text 5.2983174)))
  (is (equal "1 : 1" (d::odds-text 0.0)))
  (is (equal "1 : 20" (d::odds-text -3.0)))
  (is (equal "> 1,000,000 : 1" (d::odds-text 100.0)))
  (is (equal "1 : > 1,000,000" (d::odds-text -100.0))))

(test the-first-hold-says-what-the-stage-will-do
  (let ((html (strip-html (load-fixture "act-1-paused-stage-0"))))
    (is (search "Next Stage" html))
    (is (big-is "9,004" html))
    (is (big-is "200 : 1" html))))

(test a-later-hold-shows-the-stage-that-passed
  "At the 25% hold the strip holds the 5% stage's final count, not an empty new stage"
  (let ((html (strip-html (load-fixture "act-1-canary-25"))))
    (is (search "5% Stage Passed" html))
    (is (big-is "9,006" html))
    (is (search (format nil "slower than old code&#39;s p95 of ~a" (d::duration-text 3.4)) html))))

(test a-live-stage-counts-toward-its-budget
  (let* ((snapshot (list* :paused-at :none (load-fixture "act-1-paused-stage-0")))
         (html (strip-html snapshot)))
    (is (eq :canary (d::status-of snapshot)))
    (is (search "5% Stage" html))
    (is (search "of 9,004 tasks on new code" html))
    (is (big-is (d::pair-html 0 0) html))
    (is (search "measuring old code&#39;s latency first" html))))

(test sub-millisecond-durations-read-in-microseconds
  (is (equal (format nil "3.4~cms" #\No-break_space) (d::duration-text 3.4)))
  (is (equal (format nil "42~cµs" #\No-break_space) (d::duration-text 0.042))))

(test promoted-totals-every-stage
  (let ((html (strip-html (load-fixture "act-1-promoted"))))
    (is (big-is "3 of 3" html))
    (is (search "5% · 25% · 100%" html))
    (is (big-is "30,000" html))
    (is (big-is (d::pair-html 0 0) html))
    (is (big-is (d::fit-html "Faster") html))
    (is (search "3.9% of the slow tasks came from new code, which ran 25% of tasks, at the 25% stage" html))))

;;; ---------------------------------------------------------------------
;;; Three verdicts

(defun test-plist (signal log-odds hits misses null-share)
  (list :signal signal :kind :two-sample :hits hits :misses misses :null-share null-share
        :log-odds log-odds :log-reject 6.4))

(test a-test-says-worse-same-or-better
  (is (eq :worse (d::test-verdict (test-plist :errors 7.0 9 0 0.05))))
  (is (eq :no-difference (d::test-verdict (test-plist :errors 0.0 0 0 0.05))))
  (is (eq :no-difference (d::test-verdict (test-plist :latency -3.0 10 200 0.05))))
  (is (eq :better (d::test-verdict (test-plist :latency -87.0 80 1950 0.25))))
  (is (eq :no-difference (d::test-verdict (test-plist :latency -87.0 900 1950 0.25)))
      "Strong odds against harm alone are not better: new code's share must be lower too"))

(test the-verdict-word-names-the-signal
  (is (equal "Faster" (d::verdict-word (test-plist :latency -87.0 80 1950 0.25))))
  (is (equal "More Errors" (d::verdict-word (test-plist :errors 7.0 9 0 0.05))))
  (is (equal "No Difference" (d::verdict-word (test-plist :errors 0.0 0 0 0.05)))))

(test harm-outranks-a-better-signal
  (let ((stage (list :errors (test-plist :errors 7.0 9 0 0.05)
                     :latency (test-plist :latency -87.0 80 1950 0.25))))
    (is (eq :errors (getf (d::featured-test stage) :signal)))))

(test a-promotion-with-no-better-stage-says-no-harm
  (let ((quiet (list :fraction 5 :errors (test-plist :errors 0.0 0 0 0.05) :latency :unscored)))
    (is (search "No Harm" (d::tile-html (d::run-verdict-tile (list quiet)))))))

;;; ---------------------------------------------------------------------
;;; The catch, slowed down

(test catch-steps-count-each-arms-errors
  (let ((steps (d::catch-steps '((1 . 0.0) (2 . 0.58) (3 . 0.58) (4 . 0.3) (5 . 1.2)))))
    (is (equal '(:none :new-error :none :old-error :new-error)
               (mapcar (lambda (step) (getf step :event)) steps)))
    (is (equal '(0 1 1 1 2) (mapcar (lambda (step) (getf step :new)) steps)))
    (is (equal '(0 0 0 1 1) (mapcar (lambda (step) (getf step :old)) steps)))))

(test a-late-catch-stays-short
  "However many quiet tasks come before the rejection, they share a fixed time"
  (let ((steps (d::catch-steps (loop for n from 1 to 400
                                     collect (cons n (if (= n 400) 7.0 0.0))))))
    (is (<= (d::catch-ms steps) (+ 4000 650 1600)))))

(test a-test-rejection-replays-its-catch
  (let* ((snapshot (load-fixture "act-2-rolled-back"))
         (frames (d::catch-frames snapshot))
         (js (d::catch-js snapshot)))
    (is-true (d::catch-replay-p snapshot))
    (is (= 4 (length frames)))
    (is (equal "Harm found" (third (first (last frames)))))
    (is (search "spliceCatch(3973709382403," js))
    (is (search "the real catch took 37 ms" js))
    (is (search "spliceCatch(" (frame-text nil snapshot)))))

(test no-replay-without-the-whole-walk
  (let ((snapshot (load-fixture "act-2-rolled-back")))
    (is (not (d::catch-replay-p (list* :sprt (list* :first-ms :none (getf snapshot :sprt)) snapshot))))
    (is (not (d::catch-replay-p (list* :sprt (list* :trimmed t (getf snapshot :sprt)) snapshot))))
    (is (not (d::catch-replay-p (load-fixture "act-1-promoted"))))
    (is (search "spliceCatchStop" (frame-text nil (load-fixture "act-1-promoted"))))))

(test the-error-names-what-failed
  (is (search "New code&#39;s error: “latent fault: discount table corrupt for code VIP”"
              (strip-html (load-fixture "act-2-rolled-back")))))

(test a-rejection-shows-the-deciding-test
  "The decision's own numbers, not the stage's later ones"
  (let ((html (strip-html (load-fixture "act-2-reject"))))
    (is (big-is (d::pair-html 1 0) html))
    (is (search "Caught After" html))
    (is (big-is "4" html))
    (is (search "of a 9,004-task stage" html))
    (is (big-is "270 : 1" html))
    (is (search "Restoring" html))))

(test a-restore-shows-its-time
  (let ((html (strip-html (load-fixture "act-2-rolled-back"))))
    (is (big-is "4<small>ms</small>" html))
    (is (search "from the decision to a verified restore" html))))

(test a-rollback-no-test-decided-shows-its-cause
  (let ((html (d::tiles-html (d::rollback-tiles (getf (load-fixture "act-2-reject") :stage)
                                                (d::make-rollback :hard-trigger :none 1 :pending)
                                                :none))))
    (is (big-is "Hard Trigger" html))
    (is (null (search "Caught After" html)))))

(test a-restore-without-its-decision-says-so
  "A missed decision entry shows no time rather than a wrong one"
  (let* ((restored (getf (getf (load-fixture "act-2-rolled-back") :rollback) :restored))
         (html (d::tile-html (d::restored-tile (d::make-rollback :unknown :none :unknown restored)))))
    (is (search "Verified" html))
    (is (null (search "ms" html)))))

;;; ---------------------------------------------------------------------
;;; Orders and the split

(test orders-count-the-moved
  (let ((canary (d::field-html (load-fixture "act-1-canary-25")))
        (promoted (d::field-html (load-fixture "act-1-promoted"))))
    (is (search "7<small>of 12</small>" canary))
    (is (search "9<small>of 12</small>" promoted))
    (is (search "3 not touched yet" promoted))))

(test the-canarys-new-orders-show-only-while-it-runs
  (let ((live (list* :paused-at :none (load-fixture "act-1-paused-stage-0"))))
    (is (search "New orders this run: 4" (d::field-html live)))
    (is (null (search "New orders" (d::field-html (load-fixture "act-1-paused-stage-0")))))))

(test a-restore-shows-every-order-it-put-back
  (let ((html (d::field-html (load-fixture "act-2-rolled-back"))))
    (is (search "<b>2</b><span>restored exactly from the journal" html))
    (is (search "<b>9</b><span>born under old code" html))
    (is (search "<b class='zero'>0</b><span>failed" html))
    (is (search "Restoration verified" html))))

(test the-split-is-one-bar
  (is (search "25% new · 75% old" (d::split-html (load-fixture "act-1-canary-25"))))
  (is (search "New code only" (d::split-html (load-fixture "act-1-promoted"))))
  (is (search "split-label bad'>New code removed" (d::split-html (load-fixture "act-2-rolled-back"))))
  (is (eq :mixed (d::installed-state '((:installed :split) (:installed :new))))))

(test the-focus-falls-on-one-card
  (is (equal "lanes" (d::focus-panels (load-fixture "act-1-promoting-held"))))
  (is (equal "field" (d::focus-panels (load-fixture "act-2-rolled-back"))))
  (is (equal "" (d::focus-panels (load-fixture "act-1-promoted")))))

;;; ---------------------------------------------------------------------
;;; The header

(test version-banner
  (let ((strings (d:render-frame nil (list :version (1+ d:+snapshot-version+)))))
    (is (= 1 (length strings)))
    (is (search (d::set-mode "banner") (first strings)))))

(test escaping
  (let ((js (d:js-string "a\"b</script>")))
    (is (equal "\"a\\\"b<\\/script>\"" js))
    (is (null (search "</" js))))
  (is (null (search "<" (d::html-escape "<b>")))))

(test buttons-follow-the-snapshot
  (is (search (d::set-disabled "next" nil) (frame-text nil (load-fixture "act-1-paused-stage-0"))))
  (is (search (d::set-disabled "next" t) (frame-text nil (load-fixture "act-1-promoted"))))
  (dolist (name *fixture-names*)
    (let ((text (frame-text nil (load-fixture name)))
          (draining (string= name "act-1-promoting-held")))
      (is (eq draining (not (null (search (d::set-disabled "release" nil) text)))))
      (is (eq draining (not (null (search (d::set-hidden "release" nil) text))))))))

(test faults-badge
  (let ((fixture (load-fixture "act-1-canary-25")))
    (is (search (d::set-hidden "faults" nil)
                (frame-text nil (list* :faults '("recorder: disk full") fixture))))
    (is (search (d::set-hidden "faults" t)
                (frame-text nil (list* :faults '() fixture))))))

(test the-story-bar-marks-where-we-are
  (is (equal '(:now :next :next) (mapcar #'cdr (d::story-chapters 1))))
  (is (equal '(:past :past :now) (mapcar #'cdr (d::story-chapters 3))))
  (is (equal '(:next :next :next) (mapcar #'cdr (d::story-chapters 0))))
  (is (search "chapter now" (frame-text nil (load-fixture "act-2-reject"))))
  (is (search "class='chapter past'><span class='num'>1</span>"
              (remove #\\ (frame-text nil (load-fixture "act-2-reject"))))))

;;; ---------------------------------------------------------------------
;;; Act 3

(test the-log-story-lists-milestones-and-counts-the-rest
  (with-demo-log (path)
    (splice:audit :patch-registered :patch-set 'demo-set :ticket "T-1")
    (dotimes (i 5) (splice:audit :sprt-step :i i))
    (splice:audit :canary-transition :from :staged :to :canary-5)
    (splice:audit :patch-registered :patch-set 'demo-set :ticket "T-2")
    (splice:close-audit-log)
    (let ((story (d:log-story path)))
      (is (= 8 (getf story :entries)))
      (is (equal '(2 1) (mapcar #'length (getf story :acts))))
      (is (equal "staged → canary-5" (getf (second (first (getf story :acts))) :detail)))
      (is (equal '((:sprt-step . 5)) (getf story :routine))))))

(test the-observations-lead-the-routine-counts
  (let ((html (d::routine-html '((:contract-result . 2) (:sprt-step . 5)))))
    (is (search "Every one of the <b>5</b> observations behind the verdicts" html))
    (is (< (search "observations" html) (search "contract-result" html)))))

(test the-tamper-story-is-the-link-the-check-breaks
  (with-demo-log (path)
    (dotimes (i 60) (splice:audit :demo-test-entry :i i))
    (splice:close-audit-log)
    (let ((tamper (d:tamper-story path))
          (result (d:call-with-tampered-copy path #'d:chain-result)))
      (is (= (getf result :first-bad-seq) (getf tamper :seq)))
      (is (= (getf result :break-seq) (getf tamper :next-seq)))
      (is (equal "4" (getf (getf tamper :before) :char)))
      (is (equal "5" (getf (getf tamper :after) :char)))
      (is (search ":DEMO-TEST-ENTRY :I " (getf (getf tamper :before) :prefix)))
      (is (equal (getf tamper :old-hash) (getf tamper :next-prev-hash)))
      (is (not (equal (getf tamper :new-hash) (getf tamper :next-prev-hash)))))))

(test the-edited-field-is-named
  (is (equal ":STAGE" (d::edited-field "…ORDERS::CURRENCY-MIGRATION :STAGE ")))
  (is (equal ":JOURNAL-SEQ" (d::edited-field ":DIRECTION :FORWARD :JOURNAL-SEQ ")))
  (is (equal "" (d::edited-field "no keyword here"))))

(test the-edited-value-is-the-whole-number
  (let ((excerpt '(:prefix ":JOURNAL-SEQ " :char "1" :suffix "7 :PRE-STATE-HASH")))
    (is (equal "17" (d::edited-value excerpt "1")))
    (is (equal "27" (d::edited-value excerpt "2"))))
  (is (equal "345" (d::edited-value '(:prefix ":I 3" :char "4" :suffix "5)") "4"))))

(test act-3-draws-without-a-strip
  (with-demo-log (path)
    (dotimes (i 60) (splice:audit :demo-test-entry :i i))
    (splice:close-audit-log)
    (let ((verify (d:chain-check-js "label" (d:chain-result path) "rebuilt" (d:log-story path)))
          (tamper (d:tamper-check-js "label" (d:call-with-tampered-copy path #'d:chain-result)
                                     (d:tamper-story path))))
      (is (search "Hash chain intact over 60 entries" verify))
      (is (search "Link Broken" tamper))
      (is (search "<code>:I<\\/code><span class='was'>40<\\/span>" tamper))
      (is (search "<span class='now'>50<\\/span>" tamper))
      (is (search "<del>4<\\/del><ins>5<\\/ins>" tamper)))))

(test chain-result-off-by-one
  (with-demo-log (path)
    (dotimes (i 60) (splice:audit :demo-test-entry :i i))
    (splice:close-audit-log)
    (let ((original (d:chain-result path)))
      (is-true (getf original :ok))
      (is (= 60 (getf original :entries))))
    (let ((result (d:call-with-tampered-copy path #'d:chain-result)))
      (is (= 60 (getf result :entries)))
      (is (= 42 (getf result :break-seq)))
      (is (= 41 (getf result :first-bad-seq))))))

(test chain-result-names-each-failure
  (with-demo-log (path)
    (dotimes (i 5) (splice:audit :demo-test-entry :i i))
    (splice:close-audit-log)
    (let ((copy (fresh-log-path)))
      (unwind-protect
           (progn
             (uiop:copy-file path copy)
             (let ((result (d:chain-result copy)))
               (is (eq :unanchored (getf result :reason)))
               (is (null (getf result :first-bad-seq)))
               (is-true (search "no checkpoint" (d::chain-detail-text result))))
             (with-open-file (out copy :direction :output :if-exists :append)
               (write-string "(:seq 6 :ts" out))
             (let ((result (d:chain-result copy)))
               (is (eq :torn-tail (getf result :reason)))
               (is (= 6 (getf result :entries)))
               (is (= 6 (getf result :first-bad-seq)))
               (is-true (search "cut off" (d::chain-detail-text result)))))
        (uiop:delete-file-if-exists copy)))))
