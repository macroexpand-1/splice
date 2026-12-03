;;;; render.lisp: tests for the demo's renderers and act 3's chain checks

(in-package #:splice-orders/demo-tests)

(def-suite demo-render :in demo :description "Renderers and chain strip, no CLOG.")
(in-suite demo-render)

(defun count-of (needle haystack)
  "How many times NEEDLE occurs in HAYSTACK."
  (loop for start = (search needle haystack) then (search needle haystack :start2 (1+ start))
        while start
        count t))

(defun frame-text (previous next)
  "Every string RENDER-FRAME gives for PREVIOUS to NEXT, joined."
  (format nil "~{~a~}" (d:render-frame previous next)))

(defun role-attribute (svg role attribute)
  "The integer ATTRIBUTE of the first element in SVG whose data-role is ROLE."
  (let* ((at (search (format nil "data-role='~a'" role) svg))
         (start (search "<" svg :from-end t :end2 at))
         (key (search (format nil "~a='" attribute) svg :start2 start)))
    (parse-integer svg :start (+ key (length attribute) 2) :junk-allowed t)))

(defun pending-styles (snapshot)
  "The field style of every order SNAPSHOT holds as :pending."
  (loop for state across (getf snapshot :orders)
        for style across (d::field-styles snapshot)
        when (eq state :pending)
          collect style))

(defun with-three-orders-migrated (snapshot)
  "SNAPSHOT with its first three orders made :migrated."
  (let ((orders (copy-seq (getf snapshot :orders))))
    (fill orders :migrated :end 3)
    (list* :orders orders snapshot)))

(test fresh-page-draws-everything
  (dolist (fixture (all-fixtures))
    (let ((strings (d:render-frame nil fixture)))
      (is (= 7 (length strings)))
      (is (equal (d::set-mode "live") (first strings))))))

(test idle-frame-draws-nothing
  (dolist (fixture (all-fixtures))
    (is (null (d:render-frame fixture fixture)))))

(test field-diff
  (let* ((old (load-fixture "act-1-paused-stage-0"))
         (text (frame-text old (with-three-orders-migrated old))))
    (is (every (lambda (style) (equal "old" style)) (subseq (d::field-styles old) 0 3)))
    (is (= 3 (count-of "spliceDot(" text)))
    (is (null (search "spliceClear" text)))))

(test stranded-dots
  (let ((promoted (pending-styles (load-fixture "act-1-promoted")))
        (canary (pending-styles (load-fixture "act-1-canary-25"))))
    (is (plusp (length promoted)))
    (is (every (lambda (style) (equal "stranded" style)) promoted))
    (is (plusp (length canary)))
    (is (every (lambda (style) (equal "old" style)) canary))))

(test every-order-shows-the-old-shape-after-a-rollback
  (let ((styles (d::field-styles (load-fixture "act-2-rolled-back"))))
    (is (plusp (length styles)))
    (is (every (lambda (style) (equal "old" style)) styles))))

(test bounds-where-they-belong
  (let* ((sprt (getf (load-fixture "act-2-reject") :sprt))
         (svg (d::evidence-svg sprt)))
    (is (= (funcall (d::y-scale (getf sprt :errors) sprt 0) (getf sprt :upper))
           (role-attribute svg "reject" "y1")))
    (is (search "data-role='arrow'" svg))))

(test an-early-reject-fills-the-chart-and-names-the-budget
  "Act 2 rejects long before its budget, so the axis follows the walk and the budget is a note"
  (let* ((sprt (getf (load-fixture "act-2-reject") :sprt))
         (points (getf sprt :errors))
         (svg (d::evidence-svg sprt)))
    (is (< (car (first (last points))) (getf sprt :budget)))
    (is (= (d::plot-right) (funcall (d::x-scale points sprt) (d::x-max points sprt))))
    (is (> (funcall (d::x-scale points sprt) (car (first (last points)))) 600))
    (is (null (search "data-role='budget'" svg)))
    (is (search (format nil "Stage Passes at ~:d Observations" (getf sprt :budget)) svg))))

(test a-walk-that-stays-above-zero-fills-the-chart
  (let* ((sprt (getf (load-fixture "act-2-reject") :sprt))
         (points (getf sprt :errors))
         (y (d::y-scale points sprt 0)))
    (is (> (reduce #'min points :key #'cdr) -1))
    (is (> (funcall y 0) 180))
    (is (<= (funcall y -100) 224))))

(test a-trimmed-walk-starts-at-the-left-edge
  (let* ((sprt (getf (load-fixture "act-2-reject") :sprt))
         (points (mapcar (lambda (p) (cons (+ 500 (car p)) (cdr p))) (getf sprt :errors))))
    (is (= (d::plot-left) (funcall (d::x-scale points sprt) (car (first points)))))
    (is (null (search ">0<" (d::evidence-svg sprt))))
    (is (search "No Difference" (d::evidence-svg sprt)))))

(test a-walk-near-its-budget-draws-the-budget-line
  (let* ((sprt (list* :budget 10 (getf (load-fixture "act-2-reject") :sprt)))
         (svg (d::evidence-svg sprt)))
    (is (= (funcall (d::x-scale (getf sprt :errors) sprt) 10)
           (role-attribute svg "budget" "x1")))))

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
    (is (eq (string= name "act-1-promoting-held")
            (not (null (search (d::set-disabled "release" nil)
                               (frame-text nil (load-fixture name)))))))))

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

(test act-3-draws-without-a-strip
  (with-demo-log (path)
    (dotimes (i 60) (splice:audit :demo-test-entry :i i))
    (splice:close-audit-log)
    (let ((verify (d:chain-check-js "label" (d:chain-result path) "rebuilt" (d:log-story path)))
          (tamper (d:tamper-check-js "label" (d:call-with-tampered-copy path #'d:chain-result)
                                     (d:tamper-story path))))
      (is (search "Hash chain intact over 60 entries" verify))
      (is (search "Link Broken" tamper))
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
