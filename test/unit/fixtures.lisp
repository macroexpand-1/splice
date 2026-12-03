;;;; fixtures.lisp: every helper, probe class, and probe function the unit
;;;; tests share. Test files hold only suites and tests, so a fixture is
;;;; always found here. Sections follow the source file each one serves.

(in-package #:splice-tests)

;;; ---------------------------------------------------------------------
;;; SHA-256

(defun a-run (n) (make-string n :initial-element #\a))

;;; ---------------------------------------------------------------------
;;; Audit logs

(defstruct opaque-thing x)

(defun temp-log-path ()
  (merge-pathnames (format nil "splice-unit-~a.log" (random most-positive-fixnum
                                                            (make-random-state t)))
                   (uiop:temporary-directory)))

(defmacro with-audit-log ((path) &body body)
  "Run BODY with a fresh audit log open at PATH, bound to a local
*AUDIT-LOG* so the global one is never touched. The file is deleted after."
  `(let ((,path (temp-log-path))
         (splice:*audit-log* nil))
     (splice:open-audit-log ,path)
     (unwind-protect (progn ,@body)
       (splice:close-audit-log)
       (splice:delete-audit-log ,path))))

(defmacro with-temp-log-path ((path) &body body)
  "Run BODY with a fresh, unopened log PATH. Close + Delete after"
  `(let ((,path (temp-log-path))
         (splice:*audit-log* nil))
     (unwind-protect (progn ,@body)
       (splice:close-audit-log)
       (splice:delete-audit-log ,path))))

(defun log-entries (path)
  "Every entry of the log at PATH, oldest first, chain not checked."
  (let ((entries '()))
    (splice::map-audit-entries path (lambda (entry) (push entry entries))
                               :verify nil)
    (nreverse entries)))

(defun log-lines (path)
  (uiop:read-file-lines path))

(defun write-lines (path lines)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (dolist (line lines) (write-line line out))))

(defun with-tampered-copy (path edit fn)
  "Call FN on a copy of the log at PATH whose lines went through EDIT."
  (let ((copy (temp-log-path)))
    (unwind-protect
         (progn (write-lines copy (funcall edit (log-lines path)))
                (funcall fn copy))
      (uiop:delete-file-if-exists copy))))

(defun three-entry-log ()
  (splice:audit :probe :n 1)
  (splice:audit :probe :n 2)
  (splice:audit :probe :n 3))

(defun audit-until-closed (log)
  "Write 2000 entries to LOG from this thread. Count lands or (:ERROR text)"
  (let ((splice:*audit-log* log))
    (handler-case (loop repeat 2000 count (integerp (splice:audit :probe :n 1)))
      (error (e) (list :error (princ-to-string e))))))

(defun write-probe-log (path count)
  "A closed log at PATH holding COUNT :PROBE entries"
  (splice:open-audit-log path)
  (dotimes (i count) (splice:audit :probe :n i))
  (splice:close-audit-log))

(defun append-octets (path octets)
  "Append OCTETS to the file at PATH, since a crash mid-write would leave them"
  (with-open-file (out path :direction :output :if-exists :append
                            :if-does-not-exist :create
                            :element-type '(unsigned-byte 8))
    (write-sequence(coerce octets '(vector (unsigned-byte 8))) out)))

(defun torn-line-octets ()
  "Start of an entry cut inside a two-octet character."
  (concatenate '(vector (unsigned-byte 8))
               (sb-ext:string-to-octets "(:SEQ 3 :TS \"caf" :external-format :utf-8)
               (subseq (sb-ext:string-to-octets "é" :external-format :utf-8) 0 1)))

(defun octet-length (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (file-length in)))

(defun first-line-octets (path)
  "How many octets the first line of the log at PATH takes (includes newlines)"
  (1+ (length (sb-ext:string-to-octets (first (log-lines path))
                                       :external-format :utf-8))))

(defun verify-while-writing (log path)
  "Verify the log at PATH 50 ties while four threads write to LOG"
  (let ((threads (loop repeat 4
                       collect (sb-thread:make-thread
                                (lambda ()
                                  (let ((splice:*audit-log* log))
                                    (loop repeat 200 do (splice:audit :probe :n 1))))))))
    (prog1 (loop repeat 50 collect (nth-value 3 (splice:verify-audit-chain path)))
      (mapc #'sb-thread:join-thread threads))))

(defun append-to-file (path string)
  (with-open-file (out path :direction :output :if-exists :append)
    (write-string string out)))

(defun overwrite-file-start (path string)
  (with-open-file (out path :direction :output :if-exists :overwrite)
    (write-string string out)))

;;; ---------------------------------------------------------------------
;;; SPRT

(defun close-to (a b &optional (tolerance 1d-9))
  (< (abs (- a b)) tolerance))

(defun observe-until-decided (mixture-test route event-p limit)
  "Feed MIXTURE-TEST the same observation until it rejects or LIMIT
observations go by. Returns the verdict."
  (loop repeat limit
        for verdict = (splice:mixture-observe mixture-test route event-p)
        when (eq verdict :reject)
          return verdict
        finally (return :continue)))

(defun ring-with (outcomes &key (size 500) (latency 1))
  (let ((ring (splice::make-control-ring :size size)))
    (dolist (failure-p outcomes ring)
      (splice::control-record ring failure-p latency))))

;;; ---------------------------------------------------------------------
;;; Router

(defun set-in (state &key (fraction 0) (name 'pin-probe))
  (splice::make-patch-set :name name :state state :current-fraction fraction))

;;; ---------------------------------------------------------------------
;;; Patch sets
;;; Functions and a generic for the patch sets to replace. Each test
;;; registers its sets under its own names and drops them afterwards.

(defun probe-one (x) x)
(defun probe-two (a b) (list a b))
(defun probe-keyed (x &key verbose) (list x verbose))

(defclass shim-probe () ())
(defgeneric shim-probe-answer (x))
(defmethod shim-probe-answer ((x shim-probe)) :old)

;;; The old method calls CALL-NEXT-METHOD, and an :AROUND method wraps it
(defclass next-probe-base () ())
(defclass next-probe (next-probe-base) ())
(defgeneric next-probe-answer (x))
(defmethod next-probe-answer ((x next-probe-base)) :base)
(defmethod next-probe-answer ((x next-probe)) (list :old (next-method-p) (call-next-method)))
(defmethod next-probe-answer :around ((x next-probe)) (list :around (call-next-method)))

(defgeneric progn-probe-answer (x)
  (:method-combination progn))
(defmethod progn-probe-answer progn ((x shim-probe)) :one)

(defun unreadable-probe ()
  "A two-argument function whose lambda list (debug 0) leaves unrecorded"
  (compile nil '(lambda (a b)
                 (declare (optimize (debug 0)))
                 (list a b))))

(defmacro with-patch-set-names ((&rest names) &body body)
  "Run BODY, then drop the patch sets NAMES from the registry whatever
happened, so one test's sets never overlap with the next test's."
  `(unwind-protect (progn ,@body)
     (dolist (name ',names) (splice:unregister-patch-set name))))

(defun contract (name check-fn)
  (splice::make-contract :name name :check-fn check-fn :source (list name)))

(defun fn-patch-set (set-name fn-name new-fn &key contracts)
  "An unregistered patch set replacing FN-NAME with NEW-FN."
  (splice::make-patch-set
   :name set-name
   :ramp '(50)
   :fn-patches (list (splice::make-fn-patch
                      :name fn-name
                      :new-fn new-fn
                      :new-source (list fn-name :new)
                      :new-source-hash (splice:sha256-hex (string fn-name))))
   :contracts contracts))

(defun method-patch-set (set-name gf-name specializer-names)
  "An unregistered patch set replacing GF-NAME's method on SPECIALIZER-NAMES"
  (splice::make-patch-set
   :name set-name
   :ramp '(50)
   :method-patches (list (splice::make-method-patch
                          :gf-name gf-name
                          :specializer-names specializer-names
                          :new-fn (lambda (x) (declare (ignore x)) :new)
                          :new-source (list gf-name :new)
                          :new-source-hash (splice:sha256-hex (string gf-name))))))

(defun veto-of (thunk)
  "The PATCH-VETOED condition THUNK signals, or :NO-VETO when it returns."
  (handler-case (progn (funcall thunk) :no-veto)
    (splice:patch-vetoed (c) c)))

(defun register-veto (ps)
  (veto-of (lambda () (splice:register-patch-set ps))))

(defun registered-with-contracts (name &rest contracts)
  (let ((ps (fn-patch-set name 'probe-one (lambda (x) x) :contracts contracts)))
    (splice:register-patch-set ps)
    ps))

;;; ---------------------------------------------------------------------
;;; Class shapes

(defclass shape-base () ())
(defclass shape-probe (shape-base)
  ((p :initarg :p :reader p-of)
   (q :initform 5 :accessor q-of)
   (r)))

(defclass shared-probe ()
  ((tally :allocation :class :initform 0)
   (label :documentation "A label.")))

(defun names-of (specs)
  (mapcar (lambda (spec) (getf spec :name)) specs))

(defun spec-named (name specs)
  (find name specs :key (lambda (spec) (getf spec :name))))

(defun class-patch-over-old (&key add drop)
  (splice::make-class-patch
   :class-name 'shape-probe
   :old-slot-specs (mapcar #'splice::canonicalize-slot-spec '(a (b :initform 1)))
   :add-slots add
   :added-slot-specs (mapcar #'splice::canonicalize-slot-spec  add)
   :drop-slots drop))

;;; ---------------------------------------------------------------------
;;; A class to migrate
;;; The tests redefine MIGRANT, so each one starts by putting it back.

(defparameter *migrant-slots*
  '((dollars :initarg :dollars)
    (status :initarg :status :initform :new)
    (note))
  "MIGRANT's original direct slots. Every migration test starts from them.")

(defun reset-migrant ()
  "Give MIGRANT its original shape, whatever the last test left it with."
  (sb-mop:ensure-class 'migrant
                       :direct-superclasses '(standard-object)
                       :direct-slots (mapcar #'splice::canonicalize-slot-spec
                                             *migrant-slots*)))

(defmacro with-migration-tables (&body body)
  "Run BODY against a fresh migration state, with MIGRANT in its original shape."
  `(let ((splice::*migration-state* (splice::make-migration-state)))
     (reset-migrant)
     ,@body))

(defun direct-slot-names (class-name)
  (mapcar #'sb-mop:slot-definition-name
          (sb-mop:class-direct-slots (find-class class-name))))

(defun dollars-to-cents (instance old-values)
  "The forward migration: CENTS from the old DOLLARS."
  (setf (slot-value instance 'cents) (* 100 (getf old-values 'dollars 0))))

(defun cents-to-dollars (instance new-values)
  "The backward migration: DOLLARS from the discarded CENTS."
  (setf (slot-value instance 'dollars) (/ (getf new-values 'cents 0) 100)))

(defun dollars-to-cents-noting (instance old-values)
  "A forward migration that also writes the old NOTE slot."
  (dollars-to-cents instance old-values)
  (setf (slot-value instance 'note) :migrated))

(defun refuse-migration (instance values)
  (declare (ignore instance values))
  (error "probe migration refused"))

(defun refuse-first-migration ()
  "A backward migration that fails on its first call, as a traffic thread's
touch might, and synthesizes DOLLARS on every later one."
  (let ((calls 0))
    (lambda (instance new-values)
      (when (= 1 (incf calls))
        (error "probe migration refused"))
      (cents-to-dollars instance new-values))))

(defun migrant-patch (&key (add '((cents :initform 0))) (drop '(dollars))
                        (forward #'dollars-to-cents) (backward #'cents-to-dollars))
  "A class patch on MIGRANT, dollars to cents unless told otherwise."
  (splice::make-class-patch :class-name 'migrant :add-slots add :drop-slots drop
                            :migrate-forward forward :migrate-backward backward))

(defun migrant-set (name cp)
  "An unregistered patch set holding CP, with MIGRANT's current shape captured
as registration captures it."
  (let ((ps (splice::make-patch-set :name name :class-patches (list cp))))
    (splice::capture-old-class ps cp)
    ps))

(defun make-migrant-routed (ps route &rest initargs)
  "A MIGRANT made inside a task pinned to ROUTE for PS."
  (let ((splice::*task-epochs* (list (list ps route))))
    (apply #'make-instance 'migrant initargs)))

(defun open-backward-window (ps cp)
  "Take the first two steps of ROLLBACK-CLASS-PATCH: file PS's entry for CP's
class as :backward and put its original shape back. A touch now lands where a
traffic thread's touch would during a rollback."
  (splice::file-entry (splice::entry-in-phase (splice::entry-of ps cp) :backward))
  (splice::apply-class-shape 'migrant
                             (splice::class-patch-old-slot-specs cp)
                             (splice::class-patch-old-superclass-names cp)))

(defun stop-audit-log ()
  "Mark the open log as stopped by a failed write, as a full disk would."
  (setf (splice::audit-log-failure splice:*audit-log*)
        (make-condition 'simple-error :format-control "probe write failure")))

;;; ---------------------------------------------------------------------
;;; Lifecycle

(defun bare-set (state &rest initargs)
  (apply #'splice::make-patch-set :name 'bare :state state initargs))

(defun outcome-of (thunk)
  "THUNK's value, or :REFUSED when it signals ILLEGAL-TRANSITION."
  (handler-case (funcall thunk)
    (splice:illegal-transition () :refused)))

(defun state-trail (ps)
  (mapcar #'car (splice:patch-set-lifecycle-history ps)))

(defun starved-stage-set (limit)
  "A :CANARY-100 set with an empty control ring and stage limit LIMIT."
  (let ((ps (bare-set :canary-100 :ramp '(100) :current-fraction 100 :stage-index 0
                      :stage-limit limit :runtime-contract-interval 0
                      :control-ring (splice::make-control-ring)
                      :null-ring (splice::make-control-ring))))
    (setf (splice::patch-set-stage ps) (splice::fresh-stage ps 100))
    ps))

(defun observe-new-errors (ps count)
  "Feed PS's current error test COUNT failed :NEW observations, leaving its
verdict unsettled. Returns PS"
  (dotimes (i count ps)
    (splice:mixture-observe (splice::canary-stage-error-test (splice::patch-set-stage ps))
                            :new t)))

;;; ---------------------------------------------------------------------
;;; Reconstruction

(defun fold (&rest entries)
  (reduce #'splice::apply-audit-entry entries
          :initial-value (splice::empty-reconstruction)))

(defun registered (set-name &key functions classes)
  (list :event :patch-registered :patch-set set-name
        :functions (mapcar (lambda (f) (list :name f)) functions)
        :classes classes))

(defun event (kind set-name &rest fields)
  (list* :event kind :patch-set set-name fields))

(defun impl-of (state fname) (cdr (assoc fname (getf state :functions))))
(defun shape-of (state cname) (cdr (assoc cname (getf state :classes))))
(defun state-of (state set-name) (cdr (assoc set-name (getf state :sets))))
