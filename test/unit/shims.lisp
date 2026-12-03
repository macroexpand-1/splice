;;;; shims.lisp: picking a shim's arity and swapping method shims out.
;;;; Fixtures are in fixtures.lisp.

(in-package #:splice-tests)

(def-suite shims :in splice-tests)
(in-suite shims)

(test the-shim-factories-are-synchronized
  (is (sb-ext:hash-table-synchronized-p splice::*shim-factories*)))

;;; ---------------------------------------------------------------------
;;; Function shims

(test an-unreadable-lambda-list-gets-a-variadic-shim
  (is (eq :variadic (splice::fixed-arity :unknown)))
  (is (eq :variadic (splice::fixed-arity '(a &optional b))))
  (is (= 2 (splice::fixed-arity '(a b)))))

;;; ---------------------------------------------------------------------
;;; Method shims

(test removing-method-shims-swaps-the-old-method-back-in-one-step
  (with-patch-set-names (shim-swap)
    (let ((ps (method-patch-set 'shim-swap 'shim-probe-answer '(shim-probe)))
          (gf #'shim-probe-answer))
      (splice:register-patch-set ps)
      (splice::install-method-shims ps)
      (is (= 1 (length (sb-mop:generic-function-methods gf))))
      (is (equal '((shim-probe-answer (shim-probe))) (splice::unrestored-parts ps)))
      (splice::remove-method-shims ps :world :old)
      (is (null (splice::unrestored-parts ps)))
      (is (= 1 (length (sb-mop:generic-function-methods gf))))
      (is (eq :old (shim-probe-answer (make-instance 'shim-probe))))
      (is (null (splice::method-patch-shim-method
                 (first (splice::patch-set-method-patches ps))))))))
