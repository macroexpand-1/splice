;;;; cluster-fixtures.lisp: the helpers and test wire the cluster tests
;;;; share. They need SPLICE/CLUSTER, which SPLICE/TESTS does not load, so
;;;; they sit apart from fixtures.lisp in the SPLICE/CLUSTER-TESTS system.

(in-package #:splice-tests)

(defstruct (compile-gate (:constructor make-compile-gate ()))
  (entered (sb-thread:make-semaphore :name "compile gate entered") :read-only t)
  (release (sb-thread:make-semaphore :name "compile gate release") :read-only t))

(defvar *compile-gate* :open
  "The COMPILE-GATE that HOLD-AT-COMPILE-GATE stops at, or :OPEN. A test binds
it on the thread that compiles")

;;; ---------------------------------------------------------------------
;;; Holding a compile
;;; A spec whose text uses HOLD-AT-COMPILE-GATE stops its compile, wherever
;;; it runs, until the test lets it go.

(defmacro hold-at-compile-gate (form)
  (let ((gate *compile-gate*))
    (unless (eq gate :open)
      (sb-thread:signal-semaphore (compile-gate-entered gate))
      (unless (sb-thread:wait-on-semaphore (compile-gate-release gate) :timeout 60)
        (error "nothing released the compile gate within a minute"))
      ;; let any later expansion of the same form through
      (sb-thread:signal-semaphore (compile-gate-release gate))))
  form)

;;; ---------------------------------------------------------------------
;;; Specs and stepped clusters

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

(defun short-liveness ()
  "Liveness settings small enough to step through by hand"
  (splice/cluster:make-liveness
   :heartbeat-ticks 2
   :silence-ticks 6
   :conductor-deadlines '(:preparing 10 :committing 10 :running 40 :reporting 10)
   :member-deadlines '(:awaiting-prepare 10 :preparing 15 :running 50 :reporting 15)))

(defun shipped-cluster-with (liveness &rest ids)
  "A cluster of IDS under LIVENESS that has shipped the probe spec, and the
ship's effects"
  (let ((cluster (splice/cluster::empty-cluster 0.01d0 0.05d0 liveness)))
    (dolist (id ids)
      (setf cluster (splice/cluster::step-add-member cluster id)))
    (splice/cluster::step-ship cluster
                               (splice/cluster:spec-with-hash (probe-spec)))))

(defun shipped-cluster (&rest ids)
  "A cluster of IDS under the default liveness that has shipped the probe
spec, and the ship's effects"
  (apply #'shipped-cluster-with (splice/cluster:make-liveness) ids))

(defun stepped (cluster &rest arrivals)
  "CLUSTER after each (ID MESSAGE) in ARRIVALS, and every effect (in order)"
  (let ((effects '()))
    (dolist (arrival arrivals)
      (multiple-value-bind (next more)
          (splice/cluster::step-receive cluster (first arrival) (second arrival))
        (setf cluster next
              effects (append effects more))))
    (values cluster effects)))

(defun running-cluster-with (liveness &rest ids)
  "A cluster of IDS under LIVENESS whose members have all prepared and commited"
  (apply #'stepped (apply #'shipped-cluster-with liveness ids)
         (append (mapcar (lambda (id) (list id '(:prepared :name "P"))) ids)
                 (mapcar (lambda (id) (list id '(:committed))) ids))))

(defun running-cluster (&rest ids)
  "A cluster of IDS whose members have all prepared and commited"
  (apply #'running-cluster-with (splice/cluster:make-liveness) ids))

(defun ticked (cluster count &key (beating '()))
  "CLUSTER after COUNT ticks, and every effect in order. Before every second
tick, each member in BEATING sends a heartbeat"
  (let ((effects '()))
    (dotimes (index count)
      (when (evenp index)
        (multiple-value-bind (next more)
            (apply #'stepped cluster (mapcar (lambda (id) (list id '(:heartbeat))) beating))
          (setf cluster next
                effects (append effects more))))
      (multiple-value-bind (next more) (splice/cluster::step-tick cluster)
        (setf cluster next
              effects (append effects more))))
    (values cluster effects)))

(defun audits-of (kind effects)
  "The fields of each audit effect of KIND in EFFECTS"
  (loop for effect in effects
        when (and (eq :audit (first effect)) (eq kind (second effect)))
          collect (cddr effect)))

(defun drops (effects)
  (loop for effect in effects
        when (eq :drop (first effect))
          collect (second effect)))

;;; ---------------------------------------------------------------------
;;; Member contacts

(defun contact-after (liveness &rest kinds)
  "A fresh member contact under LIVENESS once messages of KINDS arrive"
  (let ((contact (splice/cluster::make-contact :liveness liveness)))
    (dolist (kind kinds contact)
      (setf contact (splice/cluster::step-contact-heard contact kind)))))

(defun contact-ticked (contact count &key (beating nil))
  "CONTACT after COUNT ticks, and every effect in order. When BEATING, a
conductor heartbeat arrives before every second tick"
  (let ((effects '()))
    (dotimes (index count)
      (when (and beating (evenp index))
        (setf contact (splice/cluster::step-contact-heard contact :heartbeat)))
      (multiple-value-bind (next more) (splice/cluster::step-contact-tick contact)
        (setf contact next
              effects (append effects more))))
    (values contact effects)))

(defun contact-sends (effects)
  (loop for effect in effects
        when (eq :send (first effect))
          collect (second effect)))

;;; ---------------------------------------------------------------------
;;; Hang-up recorder
;;; A member adapter that keeps what the member sends and counts hang-ups.

(defstruct (hang-up-recorder (:constructor make-hang-up-recorder ()))
  (lock (sb-thread:make-mutex :name "hang-up recorder") :read-only t)
  ;; mutable
  (sent '())
  (hang-ups 0))

(defmethod splice/cluster:send-to-conductor ((recorder hang-up-recorder) message)
  (sb-thread:with-mutex ((hang-up-recorder-lock recorder))
    (push message (hang-up-recorder-sent recorder))))

(defmethod splice/cluster:hang-up-conductor ((recorder hang-up-recorder))
  (sb-thread:with-mutex ((hang-up-recorder-lock recorder))
    (incf (hang-up-recorder-hang-ups recorder))))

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

;;; ---------------------------------------------------------------------
;;; Lock watch
;;; An adapter that records, for each send, whether its conductor's lock
;;; was held.

(defstruct (lock-watch (:constructor make-lock-watch ()))
  ;; mutable
  (conductor nil)                       ; set once the conductor exists
  (held '()))

(defmethod splice/cluster:send-to-member ((watch lock-watch) member-id message)
  (declare (ignore member-id message))
  (push (sb-thread:holding-mutex-p
         (splice/cluster::conductor-lock (lock-watch-conductor watch)))
        (lock-watch-held watch)))
