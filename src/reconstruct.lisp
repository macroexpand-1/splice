;;;; reconstruct.lisp: the image's expected code state, from the audit log.
;;;; RECONSTRUCT-STATE folds the log into what each function and class
;;;; should be; VERIFY-RECONSTRUCTION compares that to the live image.

(in-package #:splice)

;;; ---------------------------------------------------------------------
;;; Folding the log
;;; Reconstruction state is a plist of four alists, each newest first:
;;; :functions (name . impl), :classes (name . shape), :sets (name . state),
;;; and :members (set-name . (:functions fs :classes cs)) from registration.
;;; An impl or shape is (kind set-name), naming the set whose code it is, so
;;; a lookup can never land in a different set that patched the same name.
;;; Every function below returns a new state and leaves its argument alone.

(defun empty-reconstruction ()
  (list :functions '() :classes '() :sets '() :members '()))

(defun replace-entry (alist name value)
  "ALIST with NAME's entry replaced by (NAME . VALUE) at the front."
  (acons name value (remove name alist :key #'car)))

(defun update-field (state key fn)
  "STATE with KEY's value replaced by FN applied to it."
  (let ((copy (copy-list state)))
    (setf (getf copy key) (funcall fn (getf state key)))
    copy))

(defun update-set-state (state set-name set-state)
  "STATE with patch set SET-NAME moved to SET-STATE."
  (update-field state :sets
                (lambda (sets) (replace-entry sets set-name set-state))))

(defun register-members (state set-name functions classes)
  "STATE with SET-NAME's registered FUNCTIONS and CLASSES recorded."
  (update-field state :members
                (lambda (members)
                  (acons set-name (list :functions functions :classes classes)
                         members))))

(defun patch-set-members (state set-name)
  (cdr (assoc set-name (getf state :members))))

(defun retarget-set (state set-name set-state impl-kind shape-kind)
  "STATE with SET-NAME moved to SET-STATE, each of its functions pointing at
(IMPL-KIND SET-NAME) and each of its classes at (SHAPE-KIND SET-NAME)."
  (let ((members (patch-set-members state set-name))
        (impl (list impl-kind set-name))
        (shape (list shape-kind set-name)))
    (update-field
     (update-field (update-set-state state set-name set-state)
                   :functions
                   (lambda (functions)
                     (reduce (lambda (acc f) (replace-entry acc (getf f :name) impl))
                             (getf members :functions)
                             :initial-value functions)))
     :classes
     (lambda (classes)
       (reduce (lambda (acc c) (replace-entry acc c shape))
               (getf members :classes)
               :initial-value classes)))))

(defun apply-audit-entry (state entry)
  "STATE after folding in one audit log ENTRY. Events that do not move code
state return STATE unchanged."
  (let ((set-name (getf entry :patch-set)))
    (case (getf entry :event)
      (:patch-registered
       (update-set-state (register-members state set-name
                                           (getf entry :functions)
                                           (getf entry :classes))
                         set-name :registered))
      (:contract-result
       (if (eq (getf entry :verdict) :veto)
           (update-set-state state set-name :vetoed)
           state))
      (:install
       (retarget-set state set-name :staged :shimmed :union))
      (:canary-transition
       (update-set-state state set-name (getf entry :to)))
      (:promotion
       (retarget-set state set-name :promoted :new :new))
      (:rollback-complete
       (retarget-set state set-name :rolled-back :original :original))
      (:freeze
       (update-set-state state set-name :frozen))
      (t state))))

(defun reconstruct-state (path)
  "Fold over the audit log to derive the image's expected code state.
Returns a plist: (:functions alist(name . impl) :classes alist(name . shape)
:sets alist(name . final-state)) where IMPL is (:original set-name),
(:shimmed set-name) or (:new set-name), and SHAPE is (:original set-name),
(:union set-name) or (:new set-name)."
  (let ((state (empty-reconstruction)))
    ;; MAP-VERIFIED-ENTRIES streams for effect, so the fold threads STATE here
    (multiple-value-bind (ok count break-seq reason)
        (map-verified-entries path (lambda (entry)
                                     (setf state (apply-audit-entry state entry))))
      (declare (ignore count))
      (unless ok
        (error "audit log ~a does not verify (~(~a~)~@[ at seq ~a~]); refusing to reconstruct"
               path reason break-seq)))
    (list :functions (getf state :functions)
          :classes (getf state :classes)
          :sets (getf state :sets))))

;;; ---------------------------------------------------------------------
;;; Comparing with the live image
;;; An impl or shape from RECONSTRUCT-STATE is (kind set-name). Every lookup
;;; below takes the whole impl or shape, so it searches only the set named.

(defun find-fn-patch (name impl)
  "The fn-patch for NAME in the set IMPL names or :UNPATCHED"
  (let ((ps (find-patch-set (second impl))))
    (or (and ps (find name (patch-set-fn-patches ps) :key #'fn-patch-name))
        :unpatched)))

(defun find-class-patch (class-name shape)
  "The class-patch for CLASS-NAME in the set SHAPE names or :UNPATCHED"
  (let ((ps (find-patch-set (second shape))))
    (or (and ps (find class-name (patch-set-class-patches ps)
                      :key #'class-patch-class-name))
        :unpatched)))

(defun impl-function (fp impl)
  "The function object IMPL's kind names for FP"
  (ecase (first impl)
    (:original (fn-patch-old-fn fp))
    (:shimmed (fn-patch-shim fp))
    (:new (fn-patch-new-fn fp))))

(defun shape-slot-names (cp shape)
  "Slot names CP's class has in SHAPE's kind"
  (mapcar (lambda (spec) (getf spec :name))
          (ecase (first shape)
            (:original (class-patch-old-slot-specs cp))
            (:union (class-patch-union-slots cp))
            (:new (class-patch-final-slots cp)))))

(defun live-slot-names (class-name)
  "Direct slot names of the live class CLASS-NAME or :NO-CLASS"
  (let ((class (find-class class-name nil)))
    (cond ((null class) :no-class)
          (t (sb-mop:finalize-inheritance class)
             (mapcar #'sb-mop:slot-definition-name
                     (sb-mop:class-direct-slots class))))))

(defun function-mismatch (name impl)
  "How the live function NAME differs from IMPL or :MATCH"
  (let ((fp (find-fn-patch name impl)))
    (cond ((eq fp :unpatched) (list name :no-registry-object impl))
          ((eq (fdefinition name) (impl-function fp impl)) :match)
          (t (list name :fdefinition-mismatch impl)))))

(defun class-mismatch (class-name shape)
  "How the live class CLASS-NAME differs from SHAPE or :MATCH"
  (let ((cp (find-class-patch class-name shape))
        (live (live-slot-names class-name)))
    (cond ((eq cp :unpatched) (list class-name :no-registry-object shape))
          ((and (listp live)
                (null (set-exclusive-or (shape-slot-names cp shape) live)))
           :match)
          (t (list class-name :class-shape-mismatch shape
                              :expected (shape-slot-names cp shape) :live live)))))

(defun verify-reconstruction (path)
  "Reconstruct expected image state from the audit log at PATH and compare
against the live image. Returns (values ok mismatches state)."
  (let* ((state (reconstruct-state path))
         (mismatches
           (remove :match
                   (append (loop for (name . impl) in (getf state :functions)
                                 collect (function-mismatch name impl))
                           (loop for (cname . shape) in (getf state :classes)
                                 collect (class-mismatch cname shape))))))
    (values (null mismatches) mismatches state)))
