;;;; reconstruct.lisp: folding the audit log into the expected code state,
;;;; and comparing that state with the live image. Fixtures are in
;;;; fixtures.lisp.

(in-package #:splice-tests)

(def-suite reconstruct :in splice-tests)
(in-suite reconstruct)

;;; ---------------------------------------------------------------------
;;; The pure fold

(test replace-entry-moves-the-name-to-the-front-once
  (is (equal '((b . 2) (a . 1) (c . 3))
             (splice::replace-entry '((a . 1) (b . 0) (c . 3)) 'b 2))))

(test folding-never-mutates-the-prior-state
  (let* ((before (fold (registered 's :functions '(f) :classes '(c))))
         (snapshot (copy-tree before)))
    (splice::apply-audit-entry before (event :install 's))
    (splice::apply-audit-entry before (event :promotion 's))
    (is (equal snapshot before))))

(test registration-records-the-set
  (let ((state (fold (registered 's :functions '(f)))))
    (is (eq :registered (state-of state 's)))
    ;; registration alone changes no code
    (is (null (impl-of state 'f)))))

(test install-shims-functions-and-unions-classes
  (let ((state (fold (registered 's :functions '(f g) :classes '(c))
                     (event :install 's))))
    (is (eq :staged (state-of state 's)))
    (is (equal '(:shimmed s) (impl-of state 'f)))
    (is (equal '(:shimmed s) (impl-of state 'g)))
    (is (equal '(:union s) (shape-of state 'c)))))

(test a-canary-transition-moves-only-the-set
  (let ((state (fold (registered 's :functions '(f))
                     (event :install 's)
                     (event :canary-transition 's :to :canary-25))))
    (is (eq :canary-25 (state-of state 's)))
    (is (equal '(:shimmed s) (impl-of state 'f)))))

(test promotion-points-at-the-new-code
  (let ((state (fold (registered 's :functions '(f) :classes '(c))
                     (event :install 's)
                     (event :promotion 's))))
    (is (eq :promoted (state-of state 's)))
    (is (equal '(:new s) (impl-of state 'f)))
    (is (equal '(:new s) (shape-of state 'c)))))

(test rollback-restores-the-originals
  (let ((state (fold (registered 's :functions '(f) :classes '(c))
                     (event :install 's)
                     (event :rollback-complete 's))))
    (is (eq :rolled-back (state-of state 's)))
    (is (equal '(:original s) (impl-of state 'f)))
    (is (equal '(:original s) (shape-of state 'c)))))

(test only-a-veto-verdict-vetoes
  (is (eq :vetoed (state-of (fold (registered 's)
                                  (event :contract-result 's :verdict :veto))
                            's)))
  (dolist (verdict '(:pass :fail))
    (is (eq :registered (state-of (fold (registered 's)
                                        (event :contract-result 's :verdict verdict))
                                  's)))))

(test freeze
  (is (eq :frozen (state-of (fold (registered 's) (event :install 's)
                                  (event :freeze 's))
                            's))))

(test other-events-leave-the-state-alone
  (let ((state (fold (registered 's :functions '(f)))))
    (is (eq state (splice::apply-audit-entry state (event :task-sample 's))))
    (is (eq state (splice::apply-audit-entry state (event :canary-anomaly 's))))))

(test the-latest-set-to-touch-a-function-wins
  (let ((state (fold (registered 'a :functions '(f))
                     (event :install 'a)
                     (event :rollback-complete 'a)
                     (registered 'b :functions '(f))
                     (event :install 'b)
                     (event :promotion 'b))))
    (is (equal '(:new b) (impl-of state 'f)))
    (is (eq :rolled-back (state-of state 'a)))
    (is (eq :promoted (state-of state 'b)))))

;;; ---------------------------------------------------------------------
;;; Reconstruction from a file

(test reconstruct-state-folds-a-written-log
  (with-audit-log (path)
    (splice:audit :patch-registered :patch-set 'rs :functions '((:name f)) :classes '(c))
    (splice:audit :install :patch-set 'rs)
    (splice:audit :promotion :patch-set 'rs)
    (let ((state (splice:reconstruct-state path)))
      (is (eq :promoted (state-of state 'rs)))
      (is (equal '(:new rs) (impl-of state 'f)))
      (is (equal '(:new rs) (shape-of state 'c))))))

(test reconstruct-state-refuses-a-broken-chain
  (with-audit-log (path)
    (three-entry-log)
    (with-tampered-copy path (lambda (lines) (list (first lines) (third lines)))
      (lambda (copy)
        (signals error (splice:reconstruct-state copy))))))

(test the-open-log-reconstructs-from-what-it-has-synced
  "A line half appended and a checkpoint half overwritten, as a writer on
another thread leaves them mid-write, don't stop the open log reconstructing"
  (with-temp-log-path (path)
    (splice:open-audit-log path)
    (splice:audit :patch-registered :patch-set 'rs :functions '((:name f)) :classes '())
    (splice:audit :install :patch-set 'rs)
    (append-to-file path "(:seq 3 :ts \"20")
    (overwrite-file-start (splice::checkpoint-path path) "xxxx")
    (let ((state (splice:reconstruct-state path)))
      (is (eq :staged (state-of state 'rs)))
      (is (equal '(:shimmed rs) (impl-of state 'f))))))

;;; ---------------------------------------------------------------------
;;; Against the live image

(test an-unknown-function-impl-is-an-error
  (signals error (splice::impl-function (splice::make-fn-patch) '(:bogus s))))

(test an-unpatched-name-has-no-registry-object
  (is (equal '(no-such-fn :no-registry-object (:original no-such-set))
             (splice::function-mismatch 'no-such-fn '(:original no-such-set))))
  (is (equal '(no-such-class :no-registry-object (:union no-such-set))
             (splice::class-mismatch 'no-such-class '(:union no-such-set)))))

(test lookups-search-only-the-set-the-impl-names
  (with-patch-set-names (owner-a owner-b)
    (flet ((register (set-name)
             (let ((ps (splice::make-patch-set
                        :name set-name
                        :fn-patches (list (splice::make-fn-patch :name 'shared-fn))
                        :class-patches (list (splice::make-class-patch
                                              :class-name 'shared-class)))))
               (setf (gethash set-name splice::*patch-sets*) ps))))
      (let ((a (register 'owner-a))
            (b (register 'owner-b)))
        (is (eq (first (splice::patch-set-fn-patches b))
                (splice::find-fn-patch 'shared-fn '(:new owner-b))))
        (is (eq (first (splice::patch-set-fn-patches a))
                (splice::find-fn-patch 'shared-fn '(:original owner-a))))
        (is (eq (first (splice::patch-set-class-patches b))
                (splice::find-class-patch 'shared-class '(:new owner-b))))
        (is (eq :unpatched (splice::find-fn-patch 'shared-fn '(:new owner-c))))))))
