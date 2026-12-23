;;;; patch.lisp: patch-set declaration, static checks, registration, and
;;;; contracts. The shims that route calls are in shims.lisp.

(in-package #:splice)

(defvar *contract-context* nil
  "Bound to the patch set while its contracts run, so SPLICE:NEW resolves.")

(defstruct (call-shape (:copier nil))
  "Every call a lambda list accepts. TAIL is what may follow the positional
arguments: :NONE, :REST (anything) or :KEYS (KEY-NAMES, or any keyword when
OTHER-KEYS is :ALLOWED)."
  (min 0 :read-only t)                  ; required arguments
  (positional 0 :read-only t)           ; required plus optional
  (tail :none :read-only t)
  (key-names '() :read-only t)
  (other-keys :rejected :read-only t))  ; :rejected or :allowed

;;; ---------------------------------------------------------------------
;;; DEFPATCH-SET declaration macro
;;; Each clause kind has a function that turns the clause into the form
;;; constructing its patch struct; the macro collects them by kind.

(defun source-hash-form (form)
  "A form computing FORM's source hash at load time."
  `(sha256-hex (prin1-to-string ',form)))

(defun function-clause-form (fname form)
  `(make-fn-patch :name ',fname :new-fn ,form :new-source ',form
                  :new-source-hash ,(source-hash-form form)))

(defun method-clause-form (signature form)
  (destructuring-bind (gf-name &rest specializers) signature
    `(make-method-patch :gf-name ',gf-name :specializer-names ',specializers
                        :new-fn ,form :new-source ',form
                        :new-source-hash ,(source-hash-form form))))

(defun class-clause-form (cname &key add-slots drop-slots
                                  migrate-forward migrate-backward lossy)
  `(make-class-patch :class-name ',cname
                     :add-slots ',add-slots :drop-slots ',drop-slots
                     :migrate-forward ,migrate-forward
                     :migrate-backward ,migrate-backward
                     :lossy-p ,lossy))

(defun contract-clause-form (cname &key check)
  `(make-contract :name ',cname :check-fn ,check :source ',check))

(defun check-clause-kind (clause)
  "Signal a CASE-FAILURE for a clause kind DEFPATCH-SET does not know."
  (ecase (first clause)
    ((:function :method :class :contract) clause)))

(defun clause-forms (kind clauses)
  "Constructor forms for the CLAUSES of KIND, in declaration order."
  (loop for (clause-kind . body) in clauses
        when (eq clause-kind kind)
          collect (apply (ecase kind
                           (:function #'function-clause-form)
                           (:method #'method-clause-form)
                           (:class #'class-clause-form)
                           (:contract #'contract-clause-form))
                         body)))

(defmacro defpatch-set (name (&key description ticket (ramp ''(5 25 100))
                                paired-fallback (alpha 0.01d0) (beta 0.05d0)
                                (min-effect 0.3d0) (stage-limit 40000)
                                (retention-seconds 3600))
                        &body clauses)
  "Declare a coherent patch set. Clauses:
  (:function name lambda-form)
  (:method (gf-name specializer-class-name...) lambda-form)
  (:class name :add-slots (...) :drop-slots (...)
          :migrate-forward lambda :migrate-backward lambda :lossy bool)
  (:contract name :check lambda-form)"
  (mapc #'check-clause-kind clauses)
  `(register-patch-set
    (make-patch-set :name ',name :description ,description :ticket ,ticket
                    :ramp ,ramp :paired-fallback ,paired-fallback
                    :alpha ,alpha :beta ,beta
                    :min-effect ,min-effect :stage-limit ,stage-limit
                    :retention-seconds ,retention-seconds
                    :fn-patches (list ,@(clause-forms :function clauses))
                    :method-patches (list ,@(clause-forms :method clauses))
                    :class-patches (list ,@(clause-forms :class clauses))
                    :contracts (list ,@(clause-forms :contract clauses)))))

;;; ---------------------------------------------------------------------
;;; Static checks
;;; Run at registration, so a bad set is vetoed early.

(defun lambda-list-of (function)
  "FUNCTION's lambda list. A generic function answers with declared lambda list.
A traced function answers with the function under the trace."
  (let ((lambda-list
          (if (typep function 'generic-function)
              (sb-mop:generic-function-lambda-list function)
              (sb-kernel:%fun-lambda-list (sb-ext:unencapsulated-function function)))))
    (if (listp lambda-list) lambda-list :unknown)))

(defun key-name (item)
  "The keyword a &key ITEM is passed by: X, (X default) or ((:KW X) default)"
  (let ((spec (if (consp item) (first item) item)))
    (if (consp spec)
        (first spec)
        (intern (symbol-name spec) :keyword))))

(defun parse-call-shape (lambda-list)
  "LAMBDA-LIST's CALL-SHAPE. This is such a cool use of code as data."
  (let ((min 0) (positional 0) (state :required)
        (tail :none) (keys '()) (other-keys :rejected))
    (dolist (item lambda-list)
      (case item
        (&optional (setf state :optional))
        ((&rest &body) (setf state :rest tail :rest))  ; a later &key overrides
        (&key (setf state :key tail :keys))
        (&allow-other-keys (setf other-keys :allowed))
        (&aux (setf state :aux))
        (t (case state
             (:required (incf min) (incf positional))
             (:optional (incf positional))
             (:key (push (key-name item) keys))))))
    (make-call-shape :min min :positional positional :tail tail
                     :key-names (reverse keys) :other-keys other-keys)))

(defun keys-gap (old new)
  "How NEW, which takes keywords after its positional arguments, refuses a
call OLD accepts, or :COVERS"
  (let ((old-positional (call-shape-positional old))
        (new-positional (call-shape-positional new)))
    (ecase (call-shape-tail old)
      (:none (if (>= new-positional old-positional)
                 :covers
                 "would read old positional arguments as keywords"))
      (:rest "takes keywords where old took any arguments")
      (:keys
       (cond ((/= new-positional old-positional)
              "moves where the keyword arguments start")
             ((eq :allowed (call-shape-other-keys new)) :covers)
             ((eq :allowed (call-shape-other-keys old))
              "rejects keywords old allowed")
             (t (let ((dropped (set-difference (call-shape-key-names old)
                                               (call-shape-key-names new))))
                  (if dropped
                      (format nil "drops keyword~p ~{~s~^, ~}"
                              (length dropped) dropped)
                      :covers))))))))

(defun call-shape-gap (old new)
  "How call shape NEW refuses a call OLD accepts, or :COVERS"
  (cond ((> (call-shape-min new) (call-shape-min old))
         "requires more arguments")
        (t (ecase (call-shape-tail new)
             (:rest :covers)
             (:none (if (and (eq :none (call-shape-tail old))
                             (>= (call-shape-positional new)
                                 (call-shape-positional old)))
                        :covers
                        "accepts fewer arguments"))
             (:keys (keys-gap old new))))))

(defun check-arity-compatibility (ps fp)
  "New implementation must accept every call shape the old one accepted."
  (let ((old (lambda-list-of (fn-patch-old-fn fp)))
        (new (lambda-list-of (fn-patch-new-fn fp))))
    (if (or (eq :unknown old) (eq :unknown new))
        (veto ps :static-arity
              (format nil "~a: the ~a code's lambda list can't be read (compiled with (debug 0)?)"
                      (fn-patch-name fp) (if (eq :unknown old) "old" "new")))
        (check-arity-covers ps fp old new))))

(defun check-arity-covers (ps fp old new)
  "Veto PS unless lambda list NEW accepts every call lambda list OLD does"
  (let ((gap (call-shape-gap (parse-call-shape old) (parse-call-shape new))))
    (unless (eq gap :covers)
      (veto ps :static-arity
            (format nil "~a: new code ~a; old ~s, new ~s"
                    (fn-patch-name fp) gap old new)))))

(defun check-inlining-hazard (ps fp)
  "Callers may have inlined a proclaimed-inline function, bypassing a shim."
  (let ((status (ignore-errors
                 (sb-int:info :function :inlinep (fn-patch-name fp)))))
    (when (member status '(inline maybe-inline))
      (veto ps :static-inlining
            (format nil "~a is proclaimed ~a; callers may have inlined it"
                    (fn-patch-name fp) status)))))

(defun check-function-exists (ps fp)
  (unless (fboundp (fn-patch-name fp))
    (veto ps :static-missing
          (format nil "~a is not fbound; cannot patch what isn't there"
                  (fn-patch-name fp)))))

(defun finished-state-p (state)
  "True when a set in STATE can no longer route a call to new code."
  (member state '(:rolled-back :promoted :vetoed :withdrawn)))

(defun finished-p (ps)
  "True once PS can no longer route a call to new code."
  (finished-state-p (patch-set-state ps)))

(defun settled-state-p (state)
  "True when a set in STATE will not move again without an operator: it is
finished or frozen"
  (or (finished-state-p state) (eq state :frozen)))

(defun other-in-flight-sets (ps)
  "Every registered set other than PS that is not finished."
  (loop for other being the hash-values of *patch-sets*
        unless (or (eq other ps) (finished-p other))
          collect other))

(defun shared-function-names (ps other)
  "Names of the functions both PS and OTHER patch, in PS's order."
  (let ((theirs (mapcar #'fn-patch-name (patch-set-fn-patches other))))
    (remove-if-not (lambda (name) (member name theirs))
                   (mapcar #'fn-patch-name (patch-set-fn-patches ps)))))

(defun shared-class-names (ps other)
  "Names of the classes both PS and OTHER patch in PS's order"
  (let ((theirs (mapcar #'class-patch-class-name (patch-set-class-patches other))))
    (remove-if-not (lambda (name) (member name theirs))
                   (mapcar #'class-patch-class-name (patch-set-class-patches ps)))))

(defun check-overlap (ps)
  "At most one in-flight canary per function or class (Erlang's two-version cap)."
  (dolist (other (other-in-flight-sets ps))
    (let ((shared (append (shared-function-names ps other)
                          (shared-class-names ps other))))
      (when shared
        (veto ps :static-overlap
              (format nil "~a is already in flight in set ~a"
                      (first shared) (patch-set-name other)))))))

(defun veto (ps kind detail)
  (setf (patch-set-state ps) :vetoed)
  (audit :contract-result :patch-set (patch-set-name ps)
                          :contract kind :verdict :veto :detail detail)
  (error 'patch-vetoed :patch-set ps :contract kind :detail detail))

;;; ---------------------------------------------------------------------
;;; Registration
;;; Capture the old world, run static checks, audit.

(defun capture-old-function (ps fp)
  "Check FP's function exists, then record the original for rollback."
  (check-function-exists ps fp)
  (let ((old (fdefinition (fn-patch-name fp))))
    (setf (fn-patch-old-fn fp) old
          (fn-patch-old-source-hash fp) (sha256-hex (princ-to-string old)))))

(defun find-old-method (mp)
  "The method MP replaces or :NO-METHOD"
  (or (find-method (fdefinition (method-patch-gf-name mp))
                   (method-patch-qualifiers mp)
                   (mapcar #'find-class (method-patch-specializer-names mp))
                   nil)
      :no-method))

(defun method-patch-missing (mp)
  "One line naming what MP's generic function or specializers lack, or :PRESENT"
  (let ((gf-name (method-patch-gf-name mp))
        (missing-classes (remove-if (lambda (name) (find-class name nil))
                                    (method-patch-specializer-names mp))))
    (cond ((not (fboundp gf-name))
           (format nil "no generic function ~a" gf-name))
          ((not (typep (fdefinition gf-name) 'generic-function))
           (format nil "~a is not a generic function" gf-name))
          (missing-classes
           (format nil "no class ~{~a~^, ~}" missing-classes))
          (t :present))))

(defun standard-combination-p (generic-function)
  "True when GENERIC-FUNCTION uses the standard method combination with no options"
  (eq (sb-mop:generic-function-method-combination generic-function)
      sb-pcl::*standard-method-combination*))

(defun capture-old-method (ps mp)
  "Check MP's generic function, classes and method exist, then record the
method for rollback."
  (let ((missing (method-patch-missing mp)))
    (unless (eq missing :present)
      (veto ps :static-missing missing)))
  (unless (standard-combination-p (fdefinition (method-patch-gf-name mp)))
    (veto ps :static-method-combination
          (format nil "~a does not use the standard method combination, so the old ~
method's next methods are not defined" (method-patch-gf-name mp))))
  (let ((method (find-old-method mp)))
    (when (eq method :no-method)
      (veto ps :static-missing
            (format nil "no method (~a ~{~a~^ ~})"
                    (method-patch-gf-name mp)
                    (method-patch-specializer-names mp))))
    (setf (method-patch-old-method mp) method)))

(defun check-no-subclasses (ps cp)
  "Veto PS when CP's class has subclasses whose instances migration would skip"
  (let ((subclasses (sb-mop:class-direct-subclasses
                     (find-class (class-patch-class-name cp)))))
    (when subclasses
      (veto ps :has-subclasses
            (format nil "class ~a has subclasses ~{~a~^, ~}"
                    (class-patch-class-name cp) (mapcar #'class-name subclasses))))))

(defun canonical-added-slots (ps cp)
  "CP's added slot specs (canonicalized). Vetoes PS on a spec that doesn't canonicalize"
  (handler-case (mapcar #'canonicalize-slot-spec (class-patch-add-slots cp))
    (error (e) (veto ps :bad-slot-spec (princ-to-string e)))))

(defun check-added-slots (ps cp added)
  "Veto PS when an added slot names an old slot that CP doesn't drop"
  (let ((clash (find-if (lambda (spec)
                          (and (spec-named-in (slot-spec-name spec)
                                              (class-patch-old-slot-specs cp))
                               (not (member (slot-spec-name spec)
                                            (class-patch-drop-slots cp)))))
                        added)))
    (when clash
      (veto ps :slot-conflict
            (format nil  "~a adds ~a, an existing slot it does not drop"
                    (class-patch-class-name cp) (slot-spec-name clash))))))

(defun check-class-unheld (ps cp)
  "Veto PS when another set's migration entry still holds CP's class"
  (let ((entry (entry-for-class (class-patch-class-name cp))))
    (when (migration-entry-p entry)
      (veto ps :class-held
            (format nil "class ~a is held by set ~a until it is sealed"
                    (class-patch-class-name cp)
                    (patch-set-name (migration-entry-patch-set entry)))))))

(defun capture-old-class (ps cp)
  "Check CP's class can be patched. Record its current setup for rollback
and its added slots (canonicalized)"
  (unless (find-class (class-patch-class-name cp) nil)
    (veto ps :static-missing
          (format nil "class ~a does not exist" (class-patch-class-name cp))))
  (check-class-unheld ps cp)
  (check-no-subclasses ps cp)
  (multiple-value-bind (slots supers)
      (capture-class-shape (class-patch-class-name cp))
    (setf (class-patch-old-slot-specs cp) slots
          (class-patch-old-superclass-names cp) supers))
  (let ((added (canonical-added-slots ps cp)))
    (check-added-slots ps cp added)
    (setf (class-patch-added-slot-specs cp) added)))

(defun capture-old-world (ps)
  "Record everything PS replaces. The static checks that follow need it."
  (dolist (fp (patch-set-fn-patches ps)) (capture-old-function ps fp))
  (dolist (mp (patch-set-method-patches ps)) (capture-old-method ps mp))
  (dolist (cp (patch-set-class-patches ps)) (capture-old-class ps cp)))

(defun check-options (ps)
  "Veto PS when one of its canary options can't size or run a stage"
  (let ((problem (option-problem ps)))
    (unless (eq problem :valid)
      (veto ps :invalid-option problem))))

(defun option-problem (ps)
  "One line naming PS's first bad canary option, or :VALID"
  (let ((ramp (patch-set-ramp ps))
        (alpha (patch-set-alpha ps))
        (beta (patch-set-beta ps))
        (min-effect (patch-set-min-effect ps))
        (stage-limit (patch-set-stage-limit ps)))
    (cond ((not (rising-percentages-p ramp))
           (format nil "ramp ~s is not a rising list of percentages above 0 and up to 100"
                   ramp))
          ((not (and (realp alpha) (< 0 alpha 1)))
           (format nil "alpha ~s is not between 0 and 1" alpha))
          ((not (and (realp beta) (assoc beta *power-z-scores* :test #'=)))
           (format nil "beta ~s is not one of ~{~a~^, ~}" beta (mapcar #'car *power-z-scores*)))
          ((not (and (realp min-effect) (plusp min-effect)))
           (format nil "min-effect ~s is not a positive number" min-effect))
          ((not (and (integerp stage-limit) (plusp stage-limit)))
           (format nil "stage-limit ~s is not a positive integer" stage-limit))
          (t :valid))))

(defun rising-percentages-p (ramp)
  "True when RAMP is a non-empty list of numbers above 0 and up to 100, each
above the one before"
  (and (consp ramp)
       (every (lambda (percent) (and (realp percent) (< 0 percent) (<= percent 100))) ramp)
       (apply #'< ramp)))

(defun run-static-checks (ps)
  (check-options ps)
  (check-overlap ps)
  (dolist (fp (patch-set-fn-patches ps))
    (check-arity-compatibility ps fp)
    (check-inlining-hazard ps fp)))

(defun fn-patch-audit-fields (fp)
  (list :name (fn-patch-name fp)
        :new-source-hash (fn-patch-new-source-hash fp)
        :old-identity-hash (fn-patch-old-source-hash fp)
        :new-source (fn-patch-new-source fp)))

(defun method-patch-audit-fields (mp)
  (list :gf (method-patch-gf-name mp)
        :specializers (method-patch-specializer-names mp)
        :new-source-hash (method-patch-new-source-hash mp)))

(defun class-patch-audit-fields (cp)
  (list :class (class-patch-class-name cp)
        :add-slots (class-patch-add-slots cp)
        :drop-slots (class-patch-drop-slots cp)
        :lossy (class-patch-lossy-p cp)))

(defun audit-registration (ps)
  (audit :patch-registered
         :patch-set (patch-set-name ps)
         :description (patch-set-description ps)
         :ticket (patch-set-ticket ps)
         :ramp (patch-set-ramp ps)
         :paired-fallback (patch-set-paired-fallback ps)
         :functions (mapcar #'fn-patch-audit-fields (patch-set-fn-patches ps))
         :methods (mapcar #'method-patch-audit-fields (patch-set-method-patches ps))
         :classes (mapcar #'class-patch-class-name (patch-set-class-patches ps))
         :class-details (mapcar #'class-patch-audit-fields
                                (patch-set-class-patches ps))))

(defun check-name-free (ps)
  "Veto PS when the registry holds a different, unfinished set of its name.
Replacing it would orphan whoever holds it, and its shims once installed"
  (let ((existing (gethash (patch-set-name ps) *patch-sets*)))
    (when (and existing
               (not (eq existing ps))
               (not (finished-p existing)))
      (veto ps :static-name-in-use
            (format nil "~a is ~a; withdraw it, roll it back or let it finish first"
                    (patch-set-name ps) (patch-set-state existing))))))

(defun register-patch-set (ps)
  "Store PS, capture what it replaces, run the static checks and audit it.
Any failed check vetoes PS. A same-named set that is not finished is never
replaced: PS is vetoed instead, before it is stored."
  (check-name-free ps)
  (setf (gethash (patch-set-name ps) *patch-sets*) ps)
  (capture-old-world ps)
  (run-static-checks ps)
  (setf (patch-set-state ps) :registered)
  (push (cons :registered (get-universal-time)) (patch-set-history ps))
  (audit-registration ps)
  ps)

;;; ---------------------------------------------------------------------
;;; Contracts
;;; Veto gate between REGISTERED and STAGED

(defun check-contract (contract)
  "Run CONTRACT's check. Returns :PASS or :FAIL, and as a second value the
printed error when the check signaled one."
  (multiple-value-bind (ok err)
      (ignore-errors (values (funcall (contract-check-fn contract))))
    (values (if (and ok (not err)) :pass :fail)
            (and err (princ-to-string err)))))

(defun audit-contract-result (ps contract phase verdict detail)
  (audit :contract-result :patch-set (patch-set-name ps)
                          :contract (contract-name contract) :phase phase
                          :verdict verdict :detail detail))

(defun run-pre-flight-contracts (ps)
  "Run every contract before install. Returns :PASS; the first failing
contract vetoes PS, signaling PATCH-VETOED. Contracts run outside any task,
so a plain call reaches old code."
  (let ((*contract-context* ps)
        (*task-epochs* nil))
    (dolist (contract (patch-set-contracts ps) :pass)
      (multiple-value-bind (verdict detail) (check-contract contract)
        (when (eq verdict :fail)
          (veto ps (contract-name contract) (or detail "check returned NIL")))
        (audit-contract-result ps contract :pre-flight verdict detail)))))

(defun run-runtime-contracts (ps)
  "Run every contract during a canary and audit each result. Returns :PASS,
or (values :FAIL name) for the first failing contract. Contracts run outside
any task, so a plain call reaches old code."
  (let ((*contract-context* ps)
        (*task-epochs* nil))
    (dolist (contract (patch-set-contracts ps) :pass)
      (multiple-value-bind (verdict detail) (check-contract contract)
        (audit-contract-result ps contract :runtime verdict detail)
        (when (eq verdict :fail)
          (return (values :fail (contract-name contract))))))))

(defun new (name)
  "Inside a contract check: the patch set's new implementation of NAME."
  (let ((fp (find name (patch-set-fn-patches *contract-context*)
                  :key #'fn-patch-name)))
    (unless fp (error "~a is not patched by ~a" name
                      (patch-set-name *contract-context*)))
    (fn-patch-new-fn fp)))
