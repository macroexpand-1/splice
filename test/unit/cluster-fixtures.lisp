;;;; cluster-fixtures.lisp: the helpers and test wire the cluster tests
;;;; share. They need SPLICE/CLUSTER, which SPLICE/TESTS does not load, so
;;;; they sit apart from fixtures.lisp in the SPLICE/CLUSTER-TESTS system.

(in-package #:splice-tests)

;;; ---------------------------------------------------------------------
;;; Specs and stepped clusters

(defun wire-value-p (value)
  "True when VALUE holds only keywords, strings, integers, and lists."
  (typecase value
    (null t)
    (keyword t)
    (string t)
    (integer t)
    (cons (and (wire-value-p (car value)) (wire-value-p (cdr value))))
    (t nil)))

(defun protocol-probe (x) x)

(defun probe-spec (&key (ramp '(100))
                     (new-text "(lambda (x) (error \"canary broke on ~a\" x))"))
  "One-function spec replacing PROTOCOL-PROBE in this package. By default
the new code always fails, so the error test rejects within a few tasks"
  (list :name "PROTOCOL-PROBE-SET" :package "SPLICE-TESTS"
        :description "protocol probe"
        :functions (list (list "PROTOCOL-PROBE" new-text))
        :classes '()
        :contracts '()
        :ramp ramp
        :stage-limit 2000))

(defun shipped-cluster (&rest ids)
  "A cluster of IDS that has shipped the probe spec and the ship's effects"
  (let ((cluster (splice/cluster::empty-cluster 0.01d0 0.05d0)))
    (dolist (id ids)
      (setf cluster (splice/cluster::step-add-member cluster id)))
    (splice/cluster::step-ship cluster
                               (splice/cluster:spec-with-hash (probe-spec)))))

(defun stepped (cluster &rest arrivals)
  "CLUSTER after each (ID MESSAGE) in ARRIVALS, and every effect (in order)"
  (let ((effects '()))
    (dolist (arrival arrivals)
      (multiple-value-bind (next more)
          (splice/cluster::step-receive cluster (first arrival) (second arrival))
        (setf cluster next
              effects (append effects more))))
    (values cluster effects)))

(defun running-cluster (&rest ids)
  "A cluster of IDS whose members have all prepared and commited"
  (apply #'stepped (apply #'shipped-cluster ids)
         (append (mapcar (lambda (id) (list id '(:prepared :name "P"))) ids)
                 (mapcar (lambda (id) (list id '(:committed))) ids))))

(defun sends (effects)
  "The (ID MESSAGE) of every send effect in EFFECTS"
  (loop for effect in effects
        when (eq :send (first effect))
          collect (rest effect)))

(defun audit-kinds (effects)
  (loop for effect in effects
        when (eq :audit (first effect))
          collect (second effect)))

;;; ---------------------------------------------------------------------
;;; Test wire
;;; An in-image queue standing in for the transport. The live
;;; conductor-and-member test in integration/cluster.lisp uses it too.

(defstruct (test-wire (:constructor make-test-wire ()))
  (lock (sb-thread:make-mutex :name "test wire") :read-only t)
  ;; mutable
  (queue '())
  (seen '()))

(defun wire-post (wire to message)
  (sb-thread:with-mutex ((test-wire-lock wire))
    (setf (test-wire-queue wire)
          (append (test-wire-queue wire) (list (cons to message))))
    (push message (test-wire-seen wire))))

(defun wire-take (wire)
  "The oldest queued (TO . MESSAGE) or NIL"
  (sb-thread:with-mutex ((test-wire-lock wire))
    (pop (test-wire-queue wire))))

(defmethod splice/cluster:send-to-member ((wire test-wire) member-id message)
  (declare (ignore member-id))
  (wire-post wire :member message))

(defmethod splice/cluster:send-to-conductor ((wire test-wire) message)
  (wire-post wire :conductor message))
