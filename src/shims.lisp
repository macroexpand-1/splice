;;;; shims.lisp: the per-task routing indirection.
;;;; Every shim asks which route its task is pinned to, then either calls old
;;;; code or calls new code with its errors noted as canary anomalies. The
;;;; three kinds of shim differ only in how they pass arguments, so the shared
;;;; steps are ordinary functions and the generated code forwards to them.

(in-package #:splice)

(defvar *shim-factories* (make-hash-table :test #'eql :synchronized t)
  "Shim factories compiled once per arity. Skipping &REST/APPLY cuts canary
call cost from ~2x to ~1.5x.")

;;; ---------------------------------------------------------------------
;;; Calling new code

(defun arg-names (n)
  "Argument symbols A0 to An-1, for generated lambdas and methods."
  (loop for i below n collect (intern (format nil "A~d" i) :splice)))

(defun call-new-noting-anomalies (ps run-new)
  "Call RUN-NEW. An error or storage condition is noted as a canary anomaly
and keeps unwinding."
  (handler-bind (((or error storage-condition)
                   (lambda (e) (note-anomaly ps e))))
    (funcall run-new)))

(defun call-new-falling-back (ps run-new run-old)
  "Call RUN-NEW. An error or storage condition is noted as a canary anomaly
and answered by calling RUN-OLD instead."
  (handler-case (funcall run-new)
    ((or error storage-condition) (e)
      (note-anomaly ps e)
      (note-fallback ps)
      (funcall run-old))))

(defun call-new (ps run-new run-old)
  "Run new code for a function shim, falling back to old code on an error
when PS has paired fallback."
  (if (patch-set-paired-fallback ps)
      (call-new-falling-back ps run-new run-old)
      (call-new-noting-anomalies ps run-new)))

;;; ---------------------------------------------------------------------
;;; Function shims

(defun fixed-arity-factory-form (arity)
  "Source of a factory (ps old new) -> shim taking exactly ARITY arguments.
The old route is a direct call; closures are built only on the new route."
  (let ((args (arg-names arity)))
    `(lambda (ps old new)
       (lambda ,args
         (if (eq (task-route-for ps) :new)
             (flet ((run-new () (funcall new ,@args))
                    (run-old () (funcall old ,@args)))
               (declare (dynamic-extent #'run-new #'run-old))
               (call-new ps #'run-new #'run-old))
             (funcall old ,@args))))))

(defun shim-factory (arity)
  "The compiled factory for ARITY, compiled on first use."
  (or (gethash arity *shim-factories*)
      (setf (gethash arity *shim-factories*)
            (compile nil (fixed-arity-factory-form arity)))))

(defun variadic-shim (ps old new)
  "Shim for a function taking optional, rest or keyword arguments. Every
call goes through &REST and APPLY, so it is slower than a fixed-arity shim."
  (lambda (&rest args)
    (declare (dynamic-extent args))
    (flet ((run-new () (apply new args))
           (run-old () (apply old args)))
      (declare (dynamic-extent #'run-new #'run-old))
      (if (eq (task-route-for ps) :new)
          (call-new ps #'run-new #'run-old)
          (run-old)))))

(defun make-shim (ps fp)
  "Shim routing FP's function on the task's pinned route."
  (let ((old (fn-patch-old-fn fp))
        (new (fn-patch-new-fn fp)))
    (let ((arity (fixed-arity (lambda-list-of old))))
      (if (eq :variadic arity)
          (variadic-shim ps old new)
          (funcall (shim-factory arity) ps old new)))))

(defun fixed-arity (lambda-list)
  "The one argument count LAMBDA-LIST takes, or :VARIADIC when it takes a
range or can't be read"
  (if (eq :unknown lambda-list)
      :variadic
      (let ((shape (parse-call-shape lambda-list)))
        (if (and (eq :none (call-shape-tail shape))
                 (= (call-shape-min shape) (call-shape-positional shape)))
            (call-shape-min shape)
            :variadic))))

(defun install-fn-shims (ps)
  (dolist (fp (patch-set-fn-patches ps))
    (let ((shim (make-shim ps fp)))
      (setf (fn-patch-shim fp) shim
            (fdefinition (fn-patch-name fp)) shim))))

(defun remove-fn-shims (ps &key (world :old))
  "Replace shims with one world: :old for rollback, :new for promotion."
  (dolist (fp (patch-set-fn-patches ps))
    (setf (fdefinition (fn-patch-name fp))
          (ecase world
            (:old (fn-patch-old-fn fp))
            (:new (fn-patch-new-fn fp))))
    (setf (fn-patch-shim fp) nil)))

;;; ---------------------------------------------------------------------
;;; Method shims

(defun call-old-method (mp args)
  "Run MP's captured old method on ARGS with its real next methods, so an old
method that calls CALL-NEXT-METHOD reaches the method it always did"
  (funcall (sb-mop:method-function (method-patch-old-method mp))
           args
           (next-methods-after-shim mp args)))

(defun next-methods-after-shim (mp args)
  "The primary methods applicable to ARGS that come after MP's shim, most specific first.
The shim stands where the old method stood, with its specializers and no qualifiers,
so these are the old method's next methods. Found by specializers rather than by the
shim object, which isn't recorded until its DEFMETHOD returns"
  (let ((primaries (remove-if #'method-qualifiers
                              (compute-applicable-methods
                               (fdefinition (method-patch-gf-name mp)) args)))
        (specializers (sb-mop:method-specializers (method-patch-old-method mp))))
    (rest (member specializers primaries
                  :key #'sb-mop:method-specializers :test #'equal))))

(defun eval-method-redefinition (form)
  "Evaluate a DEFMETHOD FORM that replaces an existing method on purpose.
SBCL warns on every such redefinition; here it is the intended effect, so
only that warning is muffled."
  (handler-bind ((sb-kernel:redefinition-with-defmethod #'muffle-warning))
    (eval form)))

(defun method-lambda-list (mp args)
  "ARGS paired with MP's specializer class names, for a DEFMETHOD."
  (mapcar #'list args (method-patch-specializer-names mp)))

(defun method-shim-form (ps mp)
  "A DEFMETHOD routing MP's method on the task's pinned route. Method shims
note anomalies from new code but never fall back to old code."
  (let ((args (arg-names (length (method-patch-specializer-names mp))))
        (new (method-patch-new-fn mp)))
    `(defmethod ,(method-patch-gf-name mp) ,(method-lambda-list mp args)
       (if (eq (task-route-for ,ps) :new)
           (call-new-noting-anomalies ,ps (lambda () (funcall ,new ,@args)))
           (call-old-method ,mp (list ,@args))))))

(defun promoted-method-form (mp)
  "A DEFMETHOD whose body is MP's new code, installed at promotion."
  (let ((args (arg-names (length (method-patch-specializer-names mp)))))
    `(defmethod ,(method-patch-gf-name mp) ,(method-lambda-list mp args)
       (funcall ,(method-patch-new-fn mp) ,@args))))

(defun install-method-shims (ps)
  (dolist (mp (patch-set-method-patches ps))
    (setf (method-patch-shim-method mp)
          (eval-method-redefinition (method-shim-form ps mp)))))

(defun remove-method-shims (ps &key (world :old))
  "Replace method shims with one world: :old for rollback, :new for promotion.
Adding a method with the shim's qualifiers and specializers replaces the shim
in one step, so no call finds the generic function without a patched method."
  (dolist (mp (patch-set-method-patches ps))
    (ecase world
      (:old (add-method (fdefinition (method-patch-gf-name mp))
                        (method-patch-old-method mp)))
      (:new (eval-method-redefinition (promoted-method-form mp))))
    (setf (method-patch-shim-method mp) nil)))
