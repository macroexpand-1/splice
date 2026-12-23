;;;; demo-cluster.lisp: cluster propagation prototype, exercised against
;;;; two real SBCL images.
;;;;
;;;;   sbcl --non-interactive --load examples/orders/scripts/demo-cluster.lisp
;;;;
;;;; Spawns two member SBCL processes, ships them the currency patch set as
;;;; source (two-phase prepare/commit, hash-verified), injects the latent
;;;; fault on the member at port 7802 only, and lets the conductor's
;;;; pooled-SPRT/local-reject aggregation roll back both members.

(require :asdf)
(defpackage :splice-cluster-demo (:use :cl))
(in-package :splice-cluster-demo)

(defvar *splice-asd* (merge-pathnames "../../../splice.asd" *load-truename*))
(defvar *orders-asd* (merge-pathnames "../splice-orders.asd" *load-truename*))
(asdf:load-asd *splice-asd*)
(asdf:load-asd *orders-asd*)
(asdf:load-system "splice-orders/cluster")

(defvar *key-file* (splice/cluster:cluster-key-path))

(unless (probe-file *key-file*)
  (format t "~&writing a cluster key to ~a~%" (splice/cluster:write-cluster-key *key-file*)))

(defun check-port-free (port)
  "Signal CLUSTER-PORT-TAKEN unless PORT is free, so a member that cannot bind
fails here rather than silently in its own image"
  (splice/cluster:close-member-listener (splice/cluster:open-member-listener :port port)))

(defun spawn-member (port &optional fault)
  (sb-ext:run-program
   "sbcl"
   (list "--non-interactive"
         "--eval" "(require :asdf)"
         "--eval" (format nil "(asdf:load-asd ~s)" (namestring (truename *splice-asd*)))
         "--eval" (format nil "(asdf:load-asd ~s)" (namestring (truename *orders-asd*)))
         "--eval" "(asdf:load-system \"splice-orders/cluster\")"
         "--eval" (format nil "(splice-orders:run-orders-member :port ~a :fault ~s)"
                          port fault))
   :search t :wait nil :output nil :error nil))

(format t "~%=== splice cluster demo: 1 conductor, 2 member SBCL images ===~%")
(format t "spawning members on ports 7801 (healthy) and 7802 (latent fault)...~%")
(check-port-free 7801)
(check-port-free 7802)

(let ((m1 (spawn-member 7801))
      (m2 (spawn-member 7802 :latent)))
  (unwind-protect
       (let ((finals (splice/cluster:run-conductor
                      (splice-orders:currency-patch-spec)
                      '(("127.0.0.1" 7801)
                        ("127.0.0.1" 7802)))))
         (format t "~%--- final member reports ---~%")
         (dolist (f finals)
           (format t "  member ~a: state=~a chain=~a reconstruction=~a~%             reversal=~a~%"
                   (getf f :port) (getf f :state) (getf f :chain)
                   (getf f :reconstruction) (getf f :reversal)))
         (format t "~%verdict:~%")
         (format t "  both members rolled back:  ~a~%"
                 (every (lambda (f) (eq (getf f :state) :rolled-back)) finals))
         (format t "  both audit chains intact:  ~a~%"
                 (every (lambda (f) (eq (getf f :chain) :intact)) finals))
         (format t "  both reconstructions ok:   ~a~%"
                 (every (lambda (f) (eq (getf f :reconstruction) :matches)) finals))
         (multiple-value-bind (ok entry-count)
             (splice:verify-audit-chain (splice/cluster:conductor-log-path))
           (format t "  conductor log intact:      ~a (~a entries)~%"
                   ok entry-count)))
    (ignore-errors (sb-ext:process-kill m1 15))
    (ignore-errors (sb-ext:process-kill m2 15))))

(format t "~%cluster demo complete.~%")
