;;;; cluster-package.lisp: the cluster's package.

(defpackage #:splice/cluster
  (:use #:common-lisp)
  (:export
   ;; the transport-free protocol (system splice/cluster)
   #:make-liveness
   #:make-conductor #:conductor-add-member #:conductor-ship
   #:conductor-receive #:conductor-tick #:conductor-stop #:conductor-stop-cause
   #:conductor-wait-for-end #:conductor-phase #:conductor-finals
   #:make-member #:member-receive #:member-heard #:member-tick
   #:member-link-ended #:member-finish #:member-send-health
   #:send-to-member #:drop-member #:send-to-conductor #:hang-up-conductor
   #:member-committed #:final-report-fields
   #:spec-hash #:spec-with-hash #:build-patch-set

   ;; the TCP transport (system splice/cluster-tcp)
   #:open-member-listener #:member-listener-port #:close-member-listener
   #:run-member #:run-conductor
   #:cluster-port-taken #:cluster-port-taken-port
   #:cluster-failed #:cluster-failed-outcome #:cluster-failed-log-path
   #:cluster-failed-failure #:member-failure-member-id #:member-failure-condition
   #:hello-missing #:hello-missing-reason
   #:cluster-file-refused #:cluster-file-refused-path
   #:write-cluster-key #:cluster-key-path
   #:cluster-directory #:member-log-path #:conductor-log-path))

(defpackage #:splice/cluster-wire
  (:documentation "The package wire text is read in. It holds only CL:NIL, so
an empty list reads back as NIL; read in the keyword package, NIL would come
back as :NIL. Any other bare symbol lands here and fails WIRE-VALUE-P")
  (:use)
  (:import-from #:common-lisp #:nil))
