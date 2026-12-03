;;;; package.lisp: the unit suite's package and root suite. Fixtures are in
;;;; fixtures.lisp.
;;;;
;;;;   sbcl --non-interactive --eval '(require :asdf)' \
;;;;        --eval '(asdf:load-asd (truename "splice.asd"))' \
;;;;        --eval '(asdf:test-system "splice")'
;;;;
;;;; From a REPL, (fiveam:run! 'splice-tests:splice-tests) runs everything
;;;; and (fiveam:run! 'splice-tests::sprt) runs one file's suite. The tests reach
;;;; into internals with SPLICE:: because most of what is worth pinning down
;;;; is not exported.

(defpackage #:splice-tests
  (:use #:common-lisp #:fiveam)
  (:export #:splice-tests))
(in-package #:splice-tests)

(def-suite splice-tests :description "Unit tests for splice.")
