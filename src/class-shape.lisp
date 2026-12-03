;;;; class-shape.lisp: capturing and rebuilding class shapes via the MOP.
;;;; A shape is a class's direct-slot specs (ensure-class canonical plists)
;;;; and its superclass names. A class patch has three: the old shape, the
;;;; union it runs under during canary, and the final shape promotion keeps.

(in-package #:splice)

;;; ---------------------------------------------------------------------
;;; Slot specs

(defun canonicalize-slot-spec (spec)
  "defclass-style slot spec -> ensure-class canonical plist."
  (destructuring-bind (name &rest opts) (if (listp spec) spec (list spec))
    (let ((initform nil) (initfunction nil) (initargs '())
          (readers '()) (writers '()) (type t)
          (allocation :instance) (documentation nil))
      (loop for (key val) on opts by #'cddr
            do (case key
                 (:initform (setf initform val
                                  initfunction (compile nil `(lambda () ,val))))
                 (:initarg (push val initargs))
                 (:reader (push val readers))
                 (:writer (push val writers))
                 (:accessor (push val readers)
                  (push `(setf ,val) writers))
                 (:type (setf type val))
                 (:allocation (setf allocation val))
                 (:documentation (setf documentation val))
                 (t (error "slot ~a has option ~s, which splice does not know"
                           name key))))
      (list :name name :initform initform :initfunction initfunction
            :initargs (nreverse initargs) :readers (nreverse readers)
            :writers (nreverse writers) :type type
            :allocation allocation :documentation documentation))))

(defun slot-spec-name (spec)
  (getf spec :name))

(defun spec-named-in (name specs)
  "Spec in SPECS named NAME or NIL"
  (find name specs :key #'slot-spec-name))

(defun merge-accessors (old-spec new-spec)
  "OLD-SPEC now with NEW-SPEC's readers and writers added"
  (let ((spec (copy-list old-spec)))
    (setf (getf spec :readers) (union (getf old-spec :readers) (getf new-spec :readers)
                                      :test #'equal)
          (getf spec :writers) (union (getf old-spec :writers) (getf new-spec :writers)
                                      :test #'equal))
    spec))

;;; ---------------------------------------------------------------------
;;; Live classes

(defun capture-class-shape (class-name)
  "Current direct-slot specs and superclass names: what rollback restores."
  (let ((class (find-class class-name)))
    (sb-mop:finalize-inheritance class)
    (values
     (mapcar (lambda (sd)
               (list :name (sb-mop:slot-definition-name sd)
                     :initform (sb-mop:slot-definition-initform sd)
                     :initfunction (sb-mop:slot-definition-initfunction sd)
                     :initargs (sb-mop:slot-definition-initargs sd)
                     :readers (sb-mop:slot-definition-readers sd)
                     :writers (sb-mop:slot-definition-writers sd)
                     :type (sb-mop:slot-definition-type sd)
                     :allocation (sb-mop:slot-definition-allocation sd)
                     :documentation (documentation sd t)))
             (sb-mop:class-direct-slots class))
     (mapcar #'class-name (sb-mop:class-direct-superclasses class)))))

(defun apply-class-shape (class-name slot-specs superclass-names)
  (sb-mop:ensure-class class-name
                       :direct-superclasses superclass-names
                       :direct-slots slot-specs
                       :metaclass (class-of (find-class class-name))))

;;; ---------------------------------------------------------------------
;;; A class patch's shapes

(defun class-patch-union-slots (cp)
  "Old slots plus added ones; dropped slots stay until promotion."
  (let ((old (class-patch-old-slot-specs cp))
        (added (class-patch-added-slot-specs cp)))
    (append (mapcar (lambda (spec)
                      (let ((new (spec-named-in (slot-spec-name spec) added)))
                        (if new (merge-accessors spec new) spec)))
                    old)
            (remove-if (lambda (spec) (spec-named-in (slot-spec-name spec) old))
                       added))))

(defun class-patch-final-slots (cp)
  "Old slots − dropped + added: the shape promotion makes permanent."
  (append (remove-if (lambda (spec)
                       (member (slot-spec-name spec) (class-patch-drop-slots cp)))
                     (class-patch-old-slot-specs cp))
          (class-patch-added-slot-specs cp)))
