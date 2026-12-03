;;;; gate.lisp

(in-package #:splice-orders/demo)

(defstruct gate
  (lock (sb-thread:make-mutex :name "demo-gate") :read-only t)
  (queue (sb-thread:make-waitqueue) :read-only t)
  ;; mutable
  (waiting '())                         ; one key per thread waiting now
  (opened '())                          ; keys opened for a waiter but not yet consumed
  (released nil))                       ; true once every wait passes for good

(defun open-gate (gate key)
  "Let one thread waiting on KEY through. A key opens only for a waiter that is
there now and not already let through, so a double click, a second tab or a click
between pauses opens nothing. Returns :opened or :nobody-waiting"
  (sb-thread:with-mutex ((gate-lock gate))
    (if (> (count key (gate-waiting gate)) (count key (gate-opened gate)))
        (progn (push key (gate-opened gate))
               (sb-thread:condition-broadcast (gate-queue gate))
               :opened)
        :nobody-waiting)))

(defun release-gate (gate)
  "Let every present and future wait on GATE through, whatever its key. Returns :released"
  (sb-thread:with-mutex ((gate-lock gate))
    (setf (gate-released gate) t)
    (sb-thread:condition-broadcast (gate-queue gate))
    :released))

(defun await-gate (gate key)
  "Block until KEY is opened for this wait, then consume it, or until GATE is released.
Returns KEY"
  (sb-thread:with-mutex ((gate-lock gate))
    (push key (gate-waiting gate))
    (unwind-protect
         (loop until (or (gate-released gate) (member key (gate-opened gate)))
               do (sb-thread:condition-wait (gate-queue gate) (gate-lock gate)))
      (setf (gate-waiting gate) (remove key (gate-waiting gate) :count 1)
            (gate-opened gate) (remove key (gate-opened gate) :count 1)))
    key))

(defun gate-waiters (gate key)
  "How many threads wait on KEY now"
  (sb-thread:with-mutex ((gate-lock gate))
    (count key (gate-waiting gate))))
