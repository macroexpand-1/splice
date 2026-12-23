;;;; splice.asd: definition file (SBCL only)

(defsystem "splice"
  :description "The splice library. The coherent patch sets, the SPRT-gated canary rollout,
the reversible class migration, and the hash-chained log. Very specifically loads no SBCL contribs."
  :author "splice project"
  :license "BSD-2-Clause"
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "sha256")
                             (:file "types")
                             (:file "conditions")
                             (:file "audit")
                             (:file "sprt")
                             (:file "router")
                             (:file "class-shape")
                             (:file "migration")
                             (:file "patch")
                             (:file "shims")
                             (:file "lifecycle")
                             (:file "reconstruct")
                             (:file "decisions"))))
  :in-order-to ((test-op (test-op "splice/tests"))))

(defsystem "splice/cluster"
  :description "The cluster protocol as values: patch specs, the conductor and
the member. No transport, so like splice it loads no SBCL contribs."
  :author "splice project"
  :license "BSD-2-Clause"
  :depends-on ("splice")
  :components ((:module "src"
                :serial t
                :components ((:file "cluster-package")
                             (:file "cluster-protocol"))))
  :in-order-to ((test-op (test-op "splice/cluster-tests"))))

(defsystem "splice/cluster-tcp"
  :description "The cluster's TCP transport: sexps over sockets."
  :author "splice project"
  :license "BSD-2-Clause"
  :depends-on ("splice/cluster" "sb-bsd-sockets" "sb-posix" "sb-concurrency")
  :serial t
  :components ((:module "src"
                :components ((:file "cluster-tcp"))))
  :in-order-to ((test-op (test-op "splice/cluster-tcp-tests"))))

(defsystem "splice/cluster-tcp-tests"
  :description "Tests of the TCP transport over real loopback sockets: refusing
unauthenticated frames, surviving malformed ones, and a stalled member."
  :depends-on ("splice/cluster-tests" "splice/cluster-tcp" "fiveam")
  :components ((:module "test/integration"
                :serial t
                :components ((:file "cluster-tcp-fixtures")
                             (:file "cluster-tcp"))))
  :perform (test-op (o c)
                    (declare (ignore o c))
                    (unless (uiop:symbol-call :fiveam :run!
                                              (uiop:find-symbol* :cluster-tcp
                                                                 :splice-tests))
                      (error "splice cluster TCP tests failed"))))

(defsystem "splice/tests"
  :description "Unit tests. Fast enough to run on every change."
  :depends-on ("splice" "fiveam" "sb-introspect")
  :components ((:module "test/unit"
                :serial t
                :components ((:file "package")
                             (:file "fixtures")
                             (:file "sha256")
                             (:file "sprt")
                             (:file "router")
                             (:file "audit")
                             (:file "patch")
                             (:file "shims")
                             (:file "class-shape")
                             (:file "migration")
                             (:file "lifecycle")
                             (:file "reconstruct")
                             (:file "decisions")))
               ;; run as a script by the pre-push hook and CI, never compiled
               (:static-file "test/check.lisp"))
  :perform (test-op (o c)
                    (declare (ignore o c))
                    (unless (uiop:symbol-call :fiveam :run!
                                              (uiop:find-symbol* :splice-tests
                                                                 :splice-tests))
                      (error "splice unit tests failed"))))

(defsystem "splice/cluster-tests"
  :description "Unit tests for cluster protocol. Shares the unit suite's
package and fixtures and runs *no* socket."
  :depends-on ("splice/tests" "splice/cluster" "fiveam")
  :serial t
  :components ((:module "test/unit"
                :serial t
                :components ((:file "cluster-fixtures")
                             (:file "protocol"))))
  :perform (test-op (o c)
                    (declare (ignore o c))
                    (unless (every (lambda (suite)
                                     (uiop:symbol-call :fiveam :run!
                                                       (uiop:find-symbol* suite :splice-tests)))
                                   '(:cluster-protocol))
                      (error "splice cluster tests failed"))))

(defsystem "splice/integration-tests"
  :description "Integration tests: live patch sets driven by real tasks, with
rollback and promotion threads, and one conductor and member in this image.
Slower than the unit suite, so (asdf:test-system \"splice\") leaves them out.
Shares the unit suite's package and fixtures."
  :depends-on ("splice/cluster-tests" "fiveam")
  :components ((:module "test/integration"
                :serial t
                :components ((:file "fixtures")
                             (:file "lifecycle")
                             (:file "decisions")
                             (:file "cluster"))))
  :perform (test-op (o c)
                    (declare (ignore o c))
                    (unless (uiop:symbol-call :fiveam :run!
                                              (uiop:find-symbol* :integration
                                                                 :splice-tests))
                      (error "splice integration tests failed"))))
