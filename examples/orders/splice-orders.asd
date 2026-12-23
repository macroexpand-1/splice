;;;; splice-orders.asd: the orders example (SBCL only). Needs splice.asd
;;;; loaded or on the source registry.

(defsystem "splice-orders"
  :description "The orders example: a synthetic order-processing service with
injected faults, the flagship patch set that moves it from float dollars to
rational minor units, and the session driver that runs it under canary."
  :author "splice project"
  :license "BSD-2-Clause"
  :depends-on ("splice")
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "app")
                             (:file "flagship")
                             (:file "session")
                             (:file "cluster-spec"))))
  :in-order-to ((test-op (test-op "splice-orders/tests"))))

(defsystem "splice-orders/cluster"
  :description "The order workload as a TCP cluster member's host"
  :depends-on ("splice-orders" "splice/cluster-tcp")
  :serial t
  :components ((:module "src"
                :components ((:file "cluster-member")))))

(defsystem "splice-orders/criteria"
  :description "Executes every success criterion and writes
artifacts/criteria-report.md with the measured numbers."
  :depends-on ("splice-orders")
  :components ((:module "test" :components ((:file "criteria"))))
  :perform (test-op (o c)
                    (declare (ignore o c))
                    (unless (uiop:symbol-call :splice-orders/criteria :run-criteria)
                      (error "splice criteria failed; see artifacts/criteria-report.md"))))

(defsystem "splice-orders/tests"
  :description "The example's tests: the observer hooks the demo uses, and
what a rollback of the currency set restores, and the cluster member's host."
  :depends-on ("splice-orders" "splice-orders/cluster" "fiveam")
  :components ((:module "test"
                :serial t
                :components ((:file "package")
                             (:file "hooks")
                             (:file "rollback")
                             (:file "cluster-member"))))
  :perform (test-op (o c)
                    (declare (ignore o c))
                    (unless (uiop:symbol-call :fiveam :run!
                                              (uiop:find-symbol* :splice-orders-tests
                                                                 :splice-orders/tests))
                      (error "splice-orders tests failed"))))

(defsystem "splice-orders/demo-probe"
  :description "Layout probe, only needs splice-orders and fiveam.
Runs before and demo code exists"
  :depends-on ("splice-orders" "fiveam")
  :components ((:module "test/demo"
                :components ((:file "probe"))))
  :perform (test-op (o c)
                    (declare (ignore o c))
                    (unless (uiop:symbol-call :fiveam :run!
                                              (uiop:find-symbol* :demo-probe
                                                                 :splice-orders/demo-probe))
                      (error "the layout probe failed"))))

(defsystem "splice-orders/demo"
  :description "The live-image demo: snapshots, the sampler, renderers, the
presenter gate, recording and the act driver. Everything testable without a browser."
  :depends-on ("splice-orders")
  :components ((:module "src/demo"
                :serial t
                :components ((:file "package")
                             (:file "snapshot")
                             (:file "sampler")
                             (:file "render")
                             (:file "gate")
                             (:file "chain")
                             (:file "record")
                             (:file "deck")
                             (:file "driver"))))
  :in-order-to ((test-op (test-op "splice-orders/demo-tests"))))

(defsystem "splice-orders/demo-tests"
  :description "Demo tests. Runs without CLOG installed."
  :depends-on ("splice-orders/demo" "fiveam")
  :components ((:module "test/demo"
                :serial t
                :components ((:file "package")
                             (:file "snapshot")
                             (:file "sampler")
                             (:file "render")
                             (:file "gate")
                             (:file "record")
                             (:file "deck")
                             (:file "driver"))))
  :perform (test-op (o c)
                    (declare (ignore o c))
                    (unless (uiop:symbol-call :fiveam :run!
                                              (uiop:find-symbol* :demo :splice-orders/demo-tests))
                      (error "splice demo tests failed"))))

(defsystem "splice-orders/demo-clog"
  :description "The one file that talks to CLOG"
  :depends-on ("splice-orders/demo" "clog" "sb-bsd-sockets")
  :components ((:module "src/demo"
                :components ((:file "view"))))
  :in-order-to ((test-op (test-op "splice-orders/demo-clog-tests"))))

(defsystem "splice-orders/demo-clog-tests"
  :description "Smoke test for CLOG. Opt-in"
  :depends-on ("splice-orders/demo-clog" "splice-orders/demo-tests" "sb-bsd-sockets")
  :components ((:module "test/demo"
                :components ((:file "smoke"))))
  :perform (test-op (o c)
                    (declare (ignore o c))
                    (unless (uiop:symbol-call :fiveam :run!
                                              (uiop:find-symbol* :demo-smoke
                                                                 :splice-orders/demo-tests))
                      (error "splice demo smoke test failed"))))
