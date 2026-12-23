;;;; cluster-protocol.lisp: cluster protocol with no transport
;;;;
;;;; One conductor and N members exchange lists headed by a keyword. PREPARE
;;;; ships a patch set as source text plus a hash; each member compiles it
;;;; and runs the static checks, and any veto aborts the cluster. COMMIT
;;;; starts each member's local canary. Members report SPRT health; the
;;;; conductor sums their LLRs and broadcasts ROLLBACK on a member's local
;;;; rollback or a pooled reject.
;;;;
;;;; Nothing here opens a socket or reads a stream. A transport hands what
;;;; arrives to CONDUCTOR-RECEIVE or MEMBER-RECEIVE, and gives each side an
;;;; adapter: an object with methods on SEND-TO-MEMBER (the conductor's) or
;;;; on SEND-TO-CONDUCTOR, MEMBER-COMMITTED and FINAL-REPORT-FIELDS (a
;;;; member's), which the protocol calls back through. Every value in a
;;;; message is a keyword, a string, an integer or a list of those, so any
;;;; wire that carries those carries the protocol unchanged.
;;;;
;;;; Liveness is counted in ticks, which a transport delivers on a schedule
;;;; (CONDUCTOR-TICK, MEMBER-TICK). Each side sends (:HEARTBEAT) every few
;;;; ticks. A side that hears nothing from its peer past the silence limit,
;;;; or that sits in one phase past that phase's deadline, counts the peer
;;;; as lost: the conductor treats the member as gone, and the member gives
;;;; up, hangs up, and rolls back what it is canarying.
;;;;
;;;; Limitations:
;;;; - contracts run at COMMIT (inside INSTALL), not PREPARE.
;;;; - members ramp and promote independently; the conductor gates only
;;;;   rollback, never promotion. A member lost while running is reported
;;;;   :DIED and rolls the others back, unless they already promoted.

(in-package #:splice/cluster)

(defparameter *conductor-phases-with-deadlines* '(:preparing :committing :running :reporting)
  "The conductor phases that wait on members, each with a deadline")

(defparameter *member-phases-with-deadlines* '(:awaiting-prepare :preparing :running :reporting)
  "The member contact phases that wait on the conductor, each with a deadline")

;;; ---------------------------------------------------------------------
;;; Spec hashing

(defun canonical-text (value)
  "VALUE printed identically, whatever the caller's printer settings.
VALUE holds *only* keywords, strings, integers, and lists"
  (with-standard-io-syntax
    (let ((*print-pretty* nil)
          (*print-readably* nil))
      (prin1-to-string value))))

(defun spec-without-hash (spec)
  "SPEC's fields (without :HASH) in order"
  (loop for (key value) on spec by #'cddr
        unless (eq key :hash)
          append (list key value)))

(defun spec-hash (spec)
  "SHA-256 of SPEC's canonical text (without :HASH)"
  (splice:sha256-hex (canonical-text (spec-without-hash spec))))

(defun spec-with-hash (spec)
  "SPEC with :HASH set to its SPEC-HASH as the first field"
  (list* :hash (spec-hash spec) (spec-without-hash spec)))

(defun spec-with-error-rates (spec alpha-ppm beta-ppm)
  "SPEC carrying the cluster's SPRT error rates in parts per million, last,
in place of any it already had"
  (append (loop for (key value) on spec by #'cddr
                unless (member key '(:alpha-ppm :beta-ppm))
                  append (list key value))
          (list :alpha-ppm alpha-ppm :beta-ppm beta-ppm)))

;;; ---------------------------------------------------------------------
;;; Patch sets from specs
;;; The member's side of PREPARE.

(defun spec-field (spec key)
  "SPEC's KEY field. Errors without"
  (let ((value (getf spec key :missing)))
    (when (eq value :missing)
      (error "patch spec has no ~s field" key))
    value))

(defun spec-package (spec)
  "SPEC's names and source text"
  (or (find-package (spec-field spec :package))
      (error "spec package ~a does not exist in this image"
             (spec-field spec :package))))

(defun read-source (text package)
  "The one form TEXT holds, read from PACKAGE with *READ-EVAL* off.
Reading creates new symbols, as compiling the same source as a file"
  (with-standard-io-syntax
    (let ((*package* package)
          (*read-eval* nil))
      (read-from-string text))))

(defun existing-symbol (name package)
  "Symbol called NAME in the PACKAGE. A function, class, migration
or a dropped slot must exist a head of time. Missing one is a hard
error, not a fresh symbol"
  (multiple-value-bind (symbol status) (find-symbol name package)
    (unless status
      (error "~a names nothing in ~a" name (package-name package)))
    symbol))

(defun spec-fn-patch (entry package)
  "FN-PATCH from a spec's (NAME TEXT) function entry"
  (destructuring-bind (name text) entry
    (let ((form (read-source text package)))
      (splice::make-fn-patch :name (existing-symbol name package)
                             :new-fn (compile nil form)
                             :new-source form
                             :new-source-hash (splice:sha256-hex text)))))

(defun spec-class-patch (entry package)
  "CLASS-PATCH from a spec's class entry - plist of names and text"
  (destructuring-bind (&key name add-slots drop-slots
                         migrate-forward migrate-backward)
      entry
    (splice::make-class-patch
     :class-name (existing-symbol name package)
     :add-slots (read-source add-slots package)
     :drop-slots (mapcar (lambda (slot) (existing-symbol slot package))
                         drop-slots)
     :migrate-forward (fdefinition (existing-symbol migrate-forward package))
     :migrate-backward (fdefinition (existing-symbol migrate-backward package)))))

(defun spec-contract (entry package)
  "CONTRACT from a spec's (NAME TEXT). The name becomes a keyword since
it's just a label in the audit log."
  (destructuring-bind (name text) entry
    (let ((form (read-source text package)))
      (splice::make-contract :name (intern name :keyword)
                             :check-fn (compile nil form)
                             :source form))))

(defun spec-error-rate-args (spec)
  "SPEC's :ALPHA-PPM and :BETA-PPM as MAKE-PATCH-SET's :ALPHA and :BETA,
leaving out any SPEC lacks so the patch set's defaults apply"
  (flet ((rate-arg (spec-key arg-key)
           (let ((ppm (getf spec spec-key)))
             (when ppm
               (unless (and (integerp ppm) (< 0 ppm 1000000))
                 (error "patch spec ~s is ~s, not parts per million" spec-key ppm))
               (list arg-key (/ ppm 1d6))))))
    (append (rate-arg :alpha-ppm :alpha)
            (rate-arg :beta-ppm :beta))))

(defun build-patch-set (spec)
  "Check SPEC's hash, compile its source, and register the set.
Signals error + registers nothing when the hash mismatches, a missing name
or PATCH-VETOED when a static check refuses."
  (unless (equal (getf spec :hash) (spec-hash spec))
    (error "patch spec hash mismatch"))
  (let ((package (spec-package spec)))
    (splice:register-patch-set
     (apply #'splice::make-patch-set
            :name (intern (spec-field spec :name) package)
            :description (getf spec :description)
            :ramp (spec-field spec :ramp)
            :stage-limit (spec-field spec :stage-limit)
            :fn-patches (mapcar (lambda (entry) (spec-fn-patch entry package))
                                (getf spec :functions))
            :class-patches (mapcar (lambda (entry) (spec-class-patch entry package))
                                   (getf spec :classes))
            :contracts (mapcar (lambda (entry) (spec-contract entry package))
                               (getf spec :contracts))
            (spec-error-rate-args spec)))))

;;; ---------------------------------------------------------------------
;;; Liveness settings, in ticks

(defstruct (liveness (:constructor %make-liveness
                         (heartbeat-ticks silence-ticks conductor-deadlines member-deadlines)))
  (heartbeat-ticks 0 :read-only t)      ; between heartbeats, on each side
  (silence-ticks 0 :read-only t)        ; hearing nothing for longer is loss
  (conductor-deadlines '() :read-only t) ; plist of conductor phase to ticks
  (member-deadlines '() :read-only t))   ; plist of member contact phase to ticks

(defun check-deadlines (deadlines phases)
  (dolist (phase phases)
    (unless (typep (getf deadlines phase) '(integer 1))
      (error "liveness deadlines ~s give phase ~s no positive tick count" deadlines phase))))

(defun make-liveness (&key (heartbeat-ticks 5)
                        (silence-ticks 30)
                        (conductor-deadlines '(:preparing 120 :committing 120
                                               :running 780 :reporting 90))
                        (member-deadlines '(:awaiting-prepare 60 :preparing 180
                                            :running 960 :reporting 150)))
  "Liveness settings. Defaults assume one tick a second. Each member deadline
outlasts the conductor phases it spans, so the conductor normally decides first"
  (unless (and (typep heartbeat-ticks '(integer 1))
               (typep silence-ticks '(integer 1))
               (< heartbeat-ticks silence-ticks))
    (error "heartbeats every ~s ticks must come more often than the silence limit ~s"
           heartbeat-ticks silence-ticks))
  (check-deadlines conductor-deadlines *conductor-phases-with-deadlines*)
  (check-deadlines member-deadlines *member-phases-with-deadlines*)
  (%make-liveness heartbeat-ticks silence-ticks conductor-deadlines member-deadlines))

(defun conductor-deadline-ticks (liveness)
  "The conductor's phase deadlines added up: the longest a run can take while
every phase keeps to its deadline"
  (loop for phase in *conductor-phases-with-deadlines*
        sum (phase-deadline (liveness-conductor-deadlines liveness) phase)))

(defun heartbeat-due-p (liveness ticks)
  (zerop (mod ticks (liveness-heartbeat-ticks liveness))))

(defun silent-too-long-p (liveness silent-ticks)
  (> silent-ticks (liveness-silence-ticks liveness)))

;;; ---------------------------------------------------------------------
;;; Deadlines in real time

(defun deadline-in (seconds)
  "The internal real time SECONDS from now"
  (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second))))

(defun seconds-until (deadline)
  (/ (- deadline (get-internal-real-time)) internal-time-units-per-second))

;;; ---------------------------------------------------------------------
;;; Conductor's view of the cluster as a value

(defstruct (member-view (:copier nil))
  (id nil         :read-only t)
  (stage :added   :read-only t)
  (state :unknown :read-only t)
  (llr-milli 0    :read-only t)
  (n 0            :read-only t)
  (terminal nil   :read-only t)
  (final nil      :read-only t)
  (link :up       :read-only t)         ; :UP, or :LOST once the member is gone
  (silent-ticks 0 :read-only t))        ; ticks since the member was last heard

(defun member-view-with (view &key (stage (member-view-stage view))
                                (state (member-view-state view))
                                (llr-milli (member-view-llr-milli view))
                                (n (member-view-n view))
                                (terminal (member-view-terminal view))
                                (final (member-view-final view))
                                (link (member-view-link view))
                                (silent-ticks (member-view-silent-ticks view)))
  "Copy of VIEW with the named fields replaced"
  (make-member-view :id (member-view-id view)
                    :stage stage
                    :state state
                    :llr-milli llr-milli
                    :n n
                    :terminal terminal
                    :final final
                    :link link
                    :silent-ticks silent-ticks))

(defstruct (cluster (:copier nil))
  (phase :idle :read-only t)
  (members '() :read-only t)
  (spec nil :read-only t)
  (upper-milli 0 :read-only t)
  (liveness nil :read-only t)
  (rollback-sent nil :read-only t)
  (stop-cause :none :read-only t)       ; why a :STOPPED cluster stopped
  (ticks 0 :read-only t)
  (phase-ticks 0 :read-only t))         ; ticks since PHASE was entered

(defun cluster-with (cluster &key (phase (cluster-phase cluster))
                               (members (cluster-members cluster))
                               (spec (cluster-spec cluster))
                               (rollback-sent (cluster-rollback-sent cluster))
                               (stop-cause (cluster-stop-cause cluster))
                               (ticks (cluster-ticks cluster))
                               (phase-ticks (if (eq phase (cluster-phase cluster))
                                                (cluster-phase-ticks cluster)
                                                0)))
  "Copy of CLUSTER with the named fields replaced. A new phase starts its
PHASE-TICKS at zero"
  (make-cluster :phase phase
                :members members
                :spec spec
                :upper-milli (cluster-upper-milli cluster)
                :liveness (cluster-liveness cluster)
                :rollback-sent rollback-sent
                :stop-cause stop-cause
                :ticks ticks
                :phase-ticks phase-ticks))

(defun empty-cluster (alpha beta liveness)
  "Cluster with no members, whose pooled error test rejects at 2/ALPHA and
whose deadlines come from LIVENESS.
Members report session log odds that a stage change never resets, so the
pool is one test over the whole session, with half of ALPHA as its own share
beside each member's own tests. BETA sizes stage budgets, not this threshold."
  (declare (ignore beta))
  (make-cluster :upper-milli (round (* 1000 (log (/ 2d0 alpha))))
                :liveness liveness))

;;; ---------------------------------------------------------------------
;;; Reading and rebuilding the value

(defun find-view (cluster id)
  (find id (cluster-members cluster) :key #'member-view-id :test #'equal))


(defun with-view (cluster view)
  "CLUSTER with the member view that has VIEW's ids replaced by VIEW"
  (cluster-with cluster
                :members (mapcar (lambda (old)
                                   (if (equal (member-view-id old)
                                              (member-view-id view))
                                       view
                                       old))
                                 (cluster-members cluster))))

(defun member-ids (cluster)
  (mapcar #'member-view-id (cluster-members cluster)))

(defun broadcast (cluster message)
  "Send effect to every member in the order they were added"
  (mapcar (lambda (id) (list :send id message)) (member-ids cluster)))

(defun all-members-p (cluster predicate)
  (every predicate (cluster-members cluster)))

(defun cluster-finals (cluster)
  "Each Member's final report, headed :MEMBER in order"
  (mapcar (lambda (view)
            (list* :member (member-view-id view) (member-view-final view)))
          (cluster-members cluster)))

(defun pooled-llr-milli (cluster)
  "Members' latest session LLRs summed. Independent members' tests multiply,
so their log odds add. A member that stopped reporting keeps its last value,
since dropping a low one would raise the sum on a schedule the data sets"
  (reduce #'+ (cluster-members cluster) :key #'member-view-llr-milli))

(defun member-rolled-back-p (view)
  "True once member VIEW has rolled back, or is rolling back, on its own"
  (or (eq :rolled-back (member-view-terminal view))
      (splice::rolling-back-p (member-view-state view))))

(defun member-stalled-p (view)
  "True once member VIEW reported its set still undecided after its watch timed out"
  (eq :stalled (member-view-state view)))

(defun member-gone-p (view)
  "True once member VIEW's link ended or the conductor gave up on it"
  (eq :died (member-view-state view)))

(defun rollback-trigger (cluster)
  "Why the cluster should roll back right now or :NO-TRIGGER"
  (cond ((some #'member-rolled-back-p (cluster-members cluster))
         :member-local-reject)
        ((some #'member-gone-p (cluster-members cluster))
         :member-gone)
        ((some #'member-stalled-p (cluster-members cluster))
         :member-stalled)
        ((>= (pooled-llr-milli cluster) (cluster-upper-milli cluster))
         :pooled-sprt-reject)
        (t :no-trigger)))

(defun trigger-source (cluster trigger)
  "The id of the first member behind TRIGGER, or :POOLED for the pooled test"
  (flet ((first-id (predicate)
           (member-view-id (find-if predicate (cluster-members cluster)))))
    (ecase trigger
      (:member-local-reject (first-id #'member-rolled-back-p))
      (:member-gone (first-id #'member-gone-p))
      (:member-stalled (first-id #'member-stalled-p))
      (:pooled-sprt-reject :pooled))))

;;; ---------------------------------------------------------------------
;;; Step: transition for one conductor event
;;; (add a member, ship, receive a message, tick or stop).
;;; Every function from here through progress returns the same
;;; (values next-cluster effects) where effects are
;;; (:send member-id message), (:drop member-id) or (:audit event . field)

(defun step-add-member (cluster id)
  "CLUSTER with member ID added. Members join only before patch ships"
  (cond ((not (eq :idle (cluster-phase cluster)))
         (error "cannot add member ~s: the cluster is ~(~a~)"
                id (cluster-phase cluster)))
        ((find-view cluster id)
         (error "member ~s is already in the cluster" id))
        (t (values (cluster-with cluster
                                 :members (append (cluster-members cluster)
                                                  (list (make-member-view :id id))))
                   '()))))

(defun step-ship (cluster spec)
  "Start PREPARE with SPEC"
  (unless (and (eq :idle (cluster-phase cluster)) (cluster-members cluster))
    (error "cannot ship: the cluster is ~(~a~) with ~d members"
           (cluster-phase cluster) (length (cluster-members cluster))))
  (values (cluster-with cluster :phase :preparing :spec  spec)
          (cons (list :audit :cluster-prepare
                      :members (member-ids cluster)
                      :spec-hash (getf spec :hash))
                (broadcast cluster (list :prepare :spec spec)))))

(defun step-receive (cluster id message)
  "Conductor's response to MESSAGE from member ID. Fold the message into the
member's view + do whatever the cluster now calls for."
  (let ((view (find-view cluster id)))
    (cond ((not (message-p message))
           (values cluster
                   (list (list :audit :cluster-bad-message :member id))))
          ((null view)
           (values cluster
                   (list (list :audit :cluster-unknown-member
                               :member id :kind (first message)))))
          (t
           (let ((heard (heard-view view)))
             (multiple-value-bind (folded effects)
                 (fold-message (if (eq heard view) cluster (with-view cluster heard))
                               heard message)
               (multiple-value-bind (next more) (progress-phase folded)
                 (values next (append effects more)))))))))

(defun heard-view (view)
  "VIEW with its silence reset, or VIEW itself when it was not silent"
  (if (zerop (member-view-silent-ticks view))
      view
      (member-view-with view :silent-ticks 0)))

(defun step-tick (cluster)
  "CLUSTER one tick later. A member silent past the silence limit, or behind
when its phase's deadline passes, is lost: audited with its cause, dropped by
the transport, and folded as gone. A cluster under way heartbeats its members
on schedule. One that is idle or has ended does not change"
  (if (member (cluster-phase cluster) '(:idle :done :aborted :stopped))
      (values cluster '())
      (multiple-value-bind (checked lost) (fold-lost-members (ticked-cluster cluster))
        (multiple-value-bind (next more) (progress-phase checked)
          (values next (append lost more (heartbeats next)))))))

(defun ticked-cluster (cluster)
  "CLUSTER with its tick counts and each linked member's silence one higher"
  (cluster-with cluster
                :ticks (1+ (cluster-ticks cluster))
                :phase-ticks (1+ (cluster-phase-ticks cluster))
                :members (mapcar (lambda (view)
                                   (if (eq :up (member-view-link view))
                                       (member-view-with view :silent-ticks
                                                         (1+ (member-view-silent-ticks view)))
                                       view))
                                 (cluster-members cluster))))

(defun phase-overdue-p (cluster)
  (> (cluster-phase-ticks cluster)
     (phase-deadline (liveness-conductor-deadlines (cluster-liveness cluster))
                     (cluster-phase cluster))))

(defun phase-deadline (deadlines phase)
  "Ticks PHASE may last under DEADLINES, a plist. Signals when it names none"
  (let ((ticks (getf deadlines phase)))
    (unless (integerp ticks)
      (error "no deadline for phase ~s in ~s" phase deadlines))
    ticks))

(defun behind-in-phase-p (phase view)
  "True when member VIEW has not yet done what conductor PHASE waits for"
  (ecase phase
    (:preparing (not (eq :prepared (member-view-stage view))))
    (:committing (not (eq :committed (member-view-stage view))))
    (:running (not (member-view-terminal view)))
    (:reporting (not (member-view-final view)))))

(defun loss-cause (cluster view)
  "Why CLUSTER now counts member VIEW as lost: :SILENT, :PHASE-DEADLINE, or
:NOT-LOST"
  (cond ((not (eq :up (member-view-link view)))
         :not-lost)
        ((silent-too-long-p (cluster-liveness cluster) (member-view-silent-ticks view))
         :silent)
        ((and (phase-overdue-p cluster)
              (behind-in-phase-p (cluster-phase cluster) view))
         :phase-deadline)
        (t :not-lost)))

(defun heartbeats (cluster)
  "A (:HEARTBEAT) to each linked member when one is due and CLUSTER is under way"
  (if (and (member (cluster-phase cluster) *conductor-phases-with-deadlines*)
           (heartbeat-due-p (cluster-liveness cluster) (cluster-ticks cluster)))
      (loop for view in (cluster-members cluster)
            when (eq :up (member-view-link view))
              collect (list :send (member-view-id view) '(:heartbeat)))
      '()))

(defun message-p (value)
  "True when VALUE has a message's shape: a keyword, then a property list"
  (and (consp value)
       (keywordp (first value))
       (null (cdr (last value)))
       (evenp (length (rest value)))))

(defun wire-value-p (value)
  "True when VALUE holds only keywords, strings, integers, and lists"
  (typecase value
    (null t)
    (keyword t)
    (string t)
    (integer t)
    (cons (and (wire-value-p (car value)) (wire-value-p (cdr value))))
    (t nil)))

(defun step-stop (cluster cause)
  "CLUSTER stopped for CAUSE, a keyword such as :TIMED-OUT, by a transport
that gave up waiting. A cluster still under way rolls back (if it may have
installed) and says :BYE. One that already ended is left as it is"
  (let ((phase (cluster-phase cluster)))
    (ecase phase
      ((:done :aborted :stopped)
       (values cluster '()))
      ((:preparing :committing :running :reporting)
       (let ((roll-back (and (member phase '(:committing :running))
                             (not (cluster-rollback-sent cluster)))))
         (values (cluster-with cluster :phase :stopped
                                       :stop-cause cause
                                       :rollback-sent (or roll-back (cluster-rollback-sent cluster)))
                 (append (list (list :audit :cluster-stop :phase phase :cause cause))
                         (when roll-back
                           (broadcast cluster '(:rollback)))
                         (broadcast cluster '(:bye)))))))))

;;; ---------------------------------------------------------------------
;;; Fold: take one member's message into its own view
;;; Dispatched on the message type.
;;; Returns (values next-cluster effects)

(defun fold-message (cluster view message)
  "CLUSTER after member VIEW's MESSAGE with any effects the message it calls for.
Phase changes are PROGRESS-PHASE's job"
  (let ((fields (rest message)))
    (case (first message)
      (:prepared
       (values (with-view cluster (member-view-with view :stage :prepared)) '()))
      (:committed
       (values (with-view cluster (member-view-with view :stage :committed)) '()))
      (:veto
       (fold-abort cluster (member-view-id view) (getf fields :reason)))
      (:health
       (fold-health cluster view fields))
      (:stalled
       (values (with-view cluster (member-view-with view :state :stalled)) '()))
      (:terminal
       (let ((state (getf fields :state)))
         (values (with-view cluster (member-view-with view :state state
                                                           :terminal state))
                 '())))
      (:final
       (values (with-view cluster (member-view-with view :final fields))
               '()))
      ((:rollback-result :heartbeat)
       (values cluster '()))
      (:gone
       (fold-gone cluster view :link-ended))
      (t
       (values cluster
               (list (list :audit :cluster-unknown-message
                           :member (member-view-id view)
                           :kind (first message))))))))

(defun fold-health (cluster view fields)
  "CLUSTER after member VIEW's :HEALTH FIELDS, or unchanged with an audit
when the fields are not a keyword state and integer counts"
  (let ((state (getf fields :state))
        (n (getf fields :n))
        (llr-milli (getf fields :llr-milli)))
    (if (and (keywordp state) (integerp n) (integerp llr-milli))
        (values (with-view cluster (member-view-with view :state state
                                                          :n n
                                                          :llr-milli llr-milli))
                '())
        (values cluster
                (list (list :audit :cluster-bad-message
                            :member (member-view-id view) :kind :health))))))

(defun fold-abort (cluster id reason)
  "CLUSTER aborted because member ID refused it or vanished.
Only PREPARE and COMMIT can be refused. Every member gets :BYE, after a
:ROLLBACK during COMMIT, since a member that already installed is canarying"
  (if (member (cluster-phase cluster) '(:preparing :committing))
      (values (cluster-with cluster :phase :aborted)
              (append (list (list :audit :cluster-abort :member id :reason reason))
                      (when (eq :committing (cluster-phase cluster))
                        (broadcast cluster '(:rollback)))
                      (broadcast cluster '(:bye))))
      (values cluster '())))

(defun fold-gone (cluster view cause)
  "CLUSTER after member VIEW's link ended or was given up for CAUSE.
Before canary: aborts. After canary: If there's no final report its terminal
and reports :DIED, which ROLLBACK-TRIGGER reads as :MEMBER-GONE"
  (let ((lost (member-view-with view :link :lost)))
    (cond ((member (cluster-phase cluster) '(:preparing :committing))
           (fold-abort (with-view cluster lost) (member-view-id view) cause))
          ((member-view-final view)
           (values (with-view cluster lost) '()))
          (t
           (values (with-view cluster
                     (member-view-with lost
                                       :state :died
                                       :terminal (or (member-view-terminal view) :died)
                                       :final (list :state :died)))
                   '())))))

(defun fold-lost-members (cluster)
  "CLUSTER after each member it now counts as lost is folded as gone, each
loss audited with its cause and handed to the transport to drop. Once a loss
ends the cluster (an abort), the rest are left to its :BYE"
  (let ((next cluster)
        (effects '()))
    (dolist (view (cluster-members cluster) (values next effects))
      (let ((cause (loss-cause cluster view)))
        (unless (or (eq cause :not-lost)
                    (not (eq (cluster-phase next) (cluster-phase cluster))))
          (multiple-value-bind (folded more)
              (fold-lost next (find-view next (member-view-id view)) cause)
            (setf next folded
                  effects (append effects more))))))))

(defun fold-lost (cluster view cause)
  "CLUSTER after member VIEW is given up for CAUSE"
  (let ((id (member-view-id view)))
    (multiple-value-bind (next effects) (fold-gone cluster view cause)
      (values next
              (list* (list :audit :cluster-member-lost
                           :member id :phase (cluster-phase cluster) :cause cause)
                     (list :drop id)
                     effects)))))

;;; ---------------------------------------------------------------------
;;; Progress: what the cluster calls for
;;; Dispatched on the phase.
;;; Returns (values next-cluster effects)

(defun progress-phase (cluster)
  "Whatever the folded CLUSTER calls for"
  (case (cluster-phase cluster)
    (:preparing
     (if (all-members-p cluster (lambda (view) (eq :prepared (member-view-stage view))))
         (values (cluster-with cluster :phase :committing)
                 (broadcast cluster '(:commit)))
         (values cluster '())))
    (:committing
     (if (all-members-p cluster (lambda (view) (eq :committed (member-view-stage view))))
         (multiple-value-bind (running effects)
             (progress-running (cluster-with cluster :phase :running))
           (values running
                   (cons (list :audit :cluster-commit :members (member-ids cluster))
                         effects)))
         (values cluster '())))
    (:running
     (progress-running cluster))
    (:reporting
     (if (all-members-p cluster #'member-view-final)
         (values (cluster-with cluster :phase :done)
                 (cons (list :audit :cluster-final :reports (cluster-finals cluster))
                       (broadcast cluster '(:bye))))
         (values cluster '())))
    (t
     (values cluster '()))))

(defun progress-running (cluster)
  "Roll back (if called for) then report back when every member is terminal"
  (multiple-value-bind (checked rollback) (progress-rollback cluster)
    (if (all-members-p checked #'member-view-terminal)
        (values (cluster-with checked :phase :reporting)
                (append rollback (broadcast checked '(:report))))
        (values checked rollback))))

(defun progress-rollback (cluster)
  "Broadcast :ROLLBACK on a member's local rollback, a lost member, a stalled
member, or when the pooled LLR reaches the upper bound"
  (let ((trigger (rollback-trigger cluster)))
    (if (and (not (eq trigger :no-trigger))
             (not (cluster-rollback-sent cluster)))
        (values (cluster-with cluster :rollback-sent t)
                (cons (list :audit :cluster-rollback
                            :pooled-llr (/ (pooled-llr-milli cluster) 1000.0)
                            :upper (/ (cluster-upper-milli cluster) 1000.0)
                            :trigger trigger
                            :member (trigger-source cluster trigger))
                      (broadcast cluster '(:rollback))))
        (values cluster '()))))

;;; ---------------------------------------------------------------------
;;; Adapters

;;; Conductor's adapter: each one defines a method for its own type.
(defgeneric send-to-member (adapter member-id message)
  (:documentation "Deliver MESSAGE to the member ADAPTER knows as MEMBER-ID.
Called with the conductor's lock released, in the order the conductor decided
its messages. It must not block: every member's messages wait behind it, so a
transport queues MESSAGE for that member's own writer"))

(defgeneric drop-member (adapter member-id)
  (:documentation "End the link to MEMBER-ID, which the conductor has given up
on. Called like SEND-TO-MEMBER and must not block either"))

(defmethod drop-member (adapter member-id)
  "Adapter with no link of its own to end"
  (declare (ignore adapter member-id))
  :no-link)

;;; Member's adapter: each one defines methods for its own type.
;;; Only SEND-TO-CONDUCTOR has no default.
(defgeneric send-to-conductor (adapter message)
  (:documentation "Deliver MESSAGE from member to conductor. A member
can call it from several threads at once, so the method must be safe to
call like that"))

(defgeneric member-committed (adapter cluster-member patch-set)
  (:documentation "Called on the thread that delivered :COMMIT once the
PATCH-SET is installed on CLUSTER-MEMBER. Adapter with a workload starts it
and the workload calls MEMBER-SEND-HEALTH. Value is ignore"))

(defmethod member-committed (adapter cluster-member patch-set)
  "Adapter with no workload of its own"
  (declare (ignore adapter cluster-member patch-set))
  :no-workload)

(defgeneric final-report-fields (adapter patch-set)
  (:documentation "Extra fields for member's :FINAL report as a plist of wire values.
Called once PATCH-SET is terminal. It must not close the member's audit log:
the member can still give up after reporting, and that is logged"))

(defmethod final-report-fields (adapter patch-set)
  "No extra fields"
  (declare (ignore adapter patch-set))
  '())

(defgeneric hang-up-conductor (adapter)
  (:documentation "End the link to the conductor, which the member has given
up on, so whatever reads it stops. Must not block"))

(defmethod hang-up-conductor (adapter)
  "Adapter with no link of its own to end"
  (declare (ignore adapter))
  :no-link)

;;; ---------------------------------------------------------------------
;;; Conductor
;;; Cluster value behind a lock, and the effects it calls for, which run
;;; after the lock is released.

(defstruct (conductor (:constructor %make-conductor
                          (adapter alpha-ppm beta-ppm cluster)))
  (adapter nil :read-only t)
  (alpha-ppm 0 :read-only t)            ; shipped in every spec it sends
  (beta-ppm 0 :read-only t)
  (lock (sb-thread:make-mutex :name "splice conductor") :read-only t)
  (changed (sb-thread:make-waitqueue :name "splice conductor changed") :read-only t)
  ;; mutable, each only under LOCK
  cluster                               ; the current cluster value, replaced whole
  (pending-effects '())                 ; decided but not yet run, oldest first
  (effects-runner :idle))               ; :RUNNING while a thread runs effects

(defun make-conductor (&key adapter (alpha 0.01d0) (beta 0.05d0) (liveness (make-liveness)))
  "A conductor with no members. Every message goes through SEND-TO-MEMBER
on ADAPTER, in the order the conductor decided them. LIVENESS sets its
heartbeats and deadlines"
  (let ((alpha-ppm (round (* alpha 1000000)))
        (beta-ppm (round (* beta 1000000))))
    (%make-conductor adapter alpha-ppm beta-ppm
                     (empty-cluster (/ alpha-ppm 1d6) (/ beta-ppm 1d6) liveness))))

(defun run-conductor-effect (conductor effect)
  (ecase (first effect)
    (:send (destructuring-bind (id message) (rest effect)
             (check-wire-message message)
             (send-to-member (conductor-adapter conductor) id message)))
    (:drop (drop-member (conductor-adapter conductor) (second effect)))
    (:audit (apply #'splice:audit (rest effect)))))

(defun take-pending-effects (conductor)
  "The effects queued on CONDUCTOR, now the calling thread's to run, or :NONE
when none are queued or another thread is running them"
  (sb-thread:with-mutex ((conductor-lock conductor))
    (if (or (eq :running (conductor-effects-runner conductor))
            (null (conductor-pending-effects conductor)))
        :none
        (prog1 (conductor-pending-effects conductor)
          (setf (conductor-pending-effects conductor) '()
                (conductor-effects-runner conductor) :running)))))

(defun release-effects-runner (conductor)
  (sb-thread:with-mutex ((conductor-lock conductor))
    (setf (conductor-effects-runner conductor) :idle)
    (sb-thread:condition-broadcast (conductor-changed conductor))))

(defun run-pending-effects (conductor)
  "Run CONDUCTOR's queued effects in the order they were decided, one thread
at a time. A thread that finds another running them leaves its own to that
thread, which takes them before it lets go. If an effect signals, the rest of
its batch is dropped"
  (loop for effects = (take-pending-effects conductor)
        until (eq effects :none)
        do (unwind-protect
                (dolist (effect effects)
                  (run-conductor-effect conductor effect))
             (release-effects-runner conductor))))

(defun conductor-advance (conductor step)
  "Apply STEP, a function of the cluster returning (values next effects).
Under the lock it stores NEXT and queues the effects; it runs them after
releasing it. Returns NEXT's phase"
  (let ((phase (sb-thread:with-mutex ((conductor-lock conductor))
                 (multiple-value-bind (next effects) (funcall step (conductor-cluster conductor))
                   (setf (conductor-cluster conductor) next
                         (conductor-pending-effects conductor)
                         (append (conductor-pending-effects conductor) effects))
                   (sb-thread:condition-broadcast (conductor-changed conductor))
                   (cluster-phase next)))))
    (run-pending-effects conductor)
    phase))

(defun ended-and-delivered-p (conductor)
  "True once CONDUCTOR's cluster has ended and every effect it decided has
been handed to the adapter. Caller holds the lock"
  (and (member (cluster-phase (conductor-cluster conductor)) '(:done :aborted :stopped))
       (null (conductor-pending-effects conductor))
       (eq :idle (conductor-effects-runner conductor))))

(defun conductor-wait-for-end (conductor deadline)
  "The phase CONDUCTOR's cluster ends in, :DONE, :ABORTED or :STOPPED, once
its last effects (the :BYE) are handed to the adapter, so a transport that
closes next closes after them. :TIMED-OUT once DEADLINE, an internal real
time, passes. Woken when a cluster value is published or effects finish
running; the lock is released while it waits"
  (sb-thread:with-mutex ((conductor-lock conductor))
    (loop (let ((phase (cluster-phase (conductor-cluster conductor)))
                (seconds (seconds-until deadline)))
            (cond ((ended-and-delivered-p conductor)
                   (return phase))
                  ((not (plusp seconds))
                   (return :timed-out))
                  ((not (sb-thread:condition-wait (conductor-changed conductor)
                                                  (conductor-lock conductor)
                                                  :timeout seconds))
                   ;; Timed out, and the lock is not held again.
                   (return :timed-out)))))))

(defun conductor-tick (conductor)
  "Advance CONDUCTOR one tick: heartbeats and deadlines. Returns the phase"
  (conductor-advance conductor #'step-tick))

(defun conductor-stop-cause (conductor)
  "Why CONDUCTOR's cluster stopped, or :NONE"
  (cluster-stop-cause (conductor-cluster conductor)))

(defun conductor-add-member (conductor member-id)
  "Add MEMBER-ID before patch ships. Return the phase, :IDLE"
  (conductor-advance conductor
                     (lambda (cluster) (step-add-member cluster member-id))))

(defun conductor-ship (conductor patch-set-forms)
  "Start PREPARE. Send every member PATCH-SET-FORMS, a spec plist with hashes
computed here. Return the phase, :PREPARING"
  (let ((spec (spec-with-hash
               (spec-with-error-rates patch-set-forms
                                      (conductor-alpha-ppm conductor)
                                      (conductor-beta-ppm conductor)))))
    (conductor-advance conductor (lambda (cluster) (step-ship cluster spec)))))

(defun conductor-receive (conductor member-id message)
  "Hand CONDUCTOR one MESSAGE from MEMBER-ID as the transport received it.
Safe to call from several threads! Returns the phase after it"
  (conductor-advance conductor
                     (lambda (cluster) (step-receive cluster member-id message))))

(defun conductor-stop (conductor cause)
  "Stop CONDUCTOR's cluster for CAUSE, a keyword, when the transport gives up
waiting on it. Returns the phase after it, :STOPPED unless it had ended"
  (conductor-advance conductor (lambda (cluster) (step-stop cluster cause))))

(defun conductor-phase (conductor)
  (cluster-phase (conductor-cluster conductor)))

(defun conductor-finals (conductor)
  "Each member's final report (:MEMBER id :STATE state ...) in the order added"
  (cluster-finals (conductor-cluster conductor)))

;;; ---------------------------------------------------------------------
;;; Members
;;; Called CLUSTER-MEMBER because MEMBER is a COMMON-LISP symbol.
;;; The accessors are MEMBER-, like the rest of the member functions due to a
;;; little trickery.

;;; The member's contact with its conductor, as a value. Its phase follows the
;;; conductor's messages as they arrive, before the member acts on them:
;;; :AWAITING-PREPARE, :PREPARING (until :COMMIT), :RUNNING (until :REPORT),
;;; :REPORTING (until :BYE), then :ENDED, or :GAVE-UP with a cause. The set
;;; :PREPARE registered rides in the same value, so publishing it and ending
;;; the contact are one compare-and-swap apart and never interleave.

(defstruct (contact (:copier nil))
  (liveness nil :read-only t)
  (phase :awaiting-prepare :read-only t)
  (cause :none :read-only t)            ; why a :GAVE-UP contact gave up
  (patch-set :none :read-only t)        ; the set :PREPARE registered
  (ticks 0 :read-only t)
  (phase-ticks 0 :read-only t)          ; ticks since PHASE was entered
  (silent-ticks 0 :read-only t))        ; ticks since the conductor was last heard

(defun contact-with (contact &key (phase (contact-phase contact))
                               (cause (contact-cause contact))
                               (patch-set (contact-patch-set contact))
                               (ticks (contact-ticks contact))
                               (phase-ticks (if (eq phase (contact-phase contact))
                                                (contact-phase-ticks contact)
                                                0))
                               (silent-ticks (contact-silent-ticks contact)))
  "Copy of CONTACT with the named fields replaced. A new phase starts its
PHASE-TICKS at zero"
  (make-contact :liveness (contact-liveness contact)
                :phase phase
                :cause cause
                :patch-set patch-set
                :ticks ticks
                :phase-ticks phase-ticks
                :silent-ticks silent-ticks))

(defun contact-ended-p (contact)
  (member (contact-phase contact) '(:ended :gave-up)))

(defun contact-phase-after (phase kind)
  "The contact phase once a message of KIND arrives in PHASE"
  (cond ((eq kind :bye) :ended)
        ((and (eq phase :awaiting-prepare) (eq kind :prepare)) :preparing)
        ((and (eq phase :preparing) (eq kind :commit)) :running)
        ((and (eq phase :running) (eq kind :report)) :reporting)
        (t phase)))

;;; Contact steps: each returns (values next-contact effects) where effects
;;; are (:send message), (:hang-up), (:withdraw patch-set) or
;;; (:audit event . fields)

(defun step-contact-heard (contact kind)
  "CONTACT once a message of KIND arrives from the conductor"
  (if (contact-ended-p contact)
      (values contact '())
      (values (contact-with contact :phase (contact-phase-after (contact-phase contact) kind)
                                    :silent-ticks 0)
              '())))

(defun step-contact-tick (contact)
  "CONTACT one tick later. It gives up with :CONDUCTOR-SILENT once the
conductor is silent past the silence limit, or with :PHASE-DEADLINE once its
phase outlasts its deadline. Otherwise it heartbeats on schedule"
  (if (contact-ended-p contact)
      (values contact '())
      (let* ((ticked (contact-with contact
                                   :ticks (1+ (contact-ticks contact))
                                   :phase-ticks (1+ (contact-phase-ticks contact))
                                   :silent-ticks (1+ (contact-silent-ticks contact))))
             (liveness (contact-liveness ticked)))
        (cond ((silent-too-long-p liveness (contact-silent-ticks ticked))
               (step-contact-give-up ticked :conductor-silent))
              ((> (contact-phase-ticks ticked)
                  (phase-deadline (liveness-member-deadlines liveness) (contact-phase ticked)))
               (step-contact-give-up ticked :phase-deadline))
              ((heartbeat-due-p liveness (contact-ticks ticked))
               (values ticked (list (list :send '(:heartbeat)))))
              (t
               (values ticked '()))))))

(defun step-contact-lost (contact reason)
  "CONTACT once its link ended for REASON, such as :CLOSED, which gives up
unless the conductor already said :BYE"
  (if (contact-ended-p contact)
      (values contact '())
      (step-contact-give-up contact reason)))

(defun step-contact-give-up (contact cause)
  ;; Hang up first: if the audit write signals, the link still ends.
  (values (contact-with contact :phase :gave-up :cause cause)
          (list (list :hang-up)
                (list :audit :member-gave-up :phase (contact-phase contact) :cause cause))))

(defun step-contact-prepared (contact ps)
  "CONTACT holding PS, the set :PREPARE registered, and the :PREPARED reply.
A contact that has ended refuses PS and withdraws it, since MEMBER-FINISH
withdraws only the set an ended contact holds. One that already holds a set
refuses PS and withdraws it too, so PS doesn't keep its name and functions
from later sets. The withdraw can only remove PS: registration refuses a name
an unfinished set holds, and withdrawing checks the registry still holds PS"
  (cond ((contact-ended-p contact)
         (values contact
                 (list (list :audit :member-refused-late-set
                             :patch-set (splice:patch-set-name ps) :phase (contact-phase contact))
                       (list :withdraw ps))))
        ((not (eq :none (contact-patch-set contact)))
         (values contact
                 (list (second-prepare-audit contact)
                       (list :withdraw ps))))
        (t
         (values (contact-with contact :patch-set ps)
                 (list (list :send (list :prepared
                                         :name (symbol-name (splice:patch-set-name ps)))))))))

(defun step-contact-second-prepare (contact)
  "CONTACT unchanged once a :PREPARE arrives while it holds a set, and the
audit refusing it. MEMBER-PREPARE takes this step instead of compiling, so a
member never registers a second set"
  (values contact (list (second-prepare-audit contact))))

(defun second-prepare-audit (contact)
  (list :audit :member-refused-second-prepare
        :held (splice:patch-set-name (contact-patch-set contact))
        :phase (contact-phase contact)))

;;; The member

(defstruct (cluster-member (:conc-name member-)
                           (:constructor %make-cluster-member (adapter contact)))
  (adapter nil :read-only t)
  ;; mutable
  (contact nil))                        ; replaced whole by compare-and-swap

(defun member-patch-set (cluster-member)
  "The set CLUSTER-MEMBER registered for :PREPARE, or :NONE"
  (contact-patch-set (member-contact cluster-member)))

(defun make-member (&key adapter (liveness (make-liveness)))
  "Member with no patch set (yet) calling back into ADAPTER through
SEND-TO-CONDUCTOR, MEMBER-COMMITTED, FINAL-REPORT-FIELDS and
HANG-UP-CONDUCTOR. LIVENESS sets its heartbeats and deadlines"
  (%make-cluster-member adapter (make-contact :liveness liveness)))

(defun check-wire-message (message)
  "Signal unless MESSAGE is a message holding only wire values, so a bad one
fails where it is made rather than arriving unreadable"
  (unless (and (message-p message) (wire-value-p message))
    (error "not a wire message: ~s" message)))

(defun member-reply (cluster-member message)
  (check-wire-message message)
  (send-to-conductor (member-adapter cluster-member) message))

(defun run-member-effect (cluster-member effect)
  (ecase (first effect)
    (:send (member-reply cluster-member (second effect)))
    (:hang-up (hang-up-conductor (member-adapter cluster-member)))
    (:withdraw (withdraw-set (second effect)))
    (:audit (apply #'splice:audit (rest effect)))))

(defun member-advance (cluster-member step)
  "Apply STEP, a function of the contact returning (values next effects),
publish NEXT by compare-and-swap, then run the effects. Returns NEXT's phase"
  (loop (let ((old (member-contact cluster-member)))
          (multiple-value-bind (next effects) (funcall step old)
            (when (eq old (sb-ext:compare-and-swap (member-contact cluster-member) old next))
              (dolist (effect effects)
                (run-member-effect cluster-member effect))
              (return (contact-phase next)))))))

(defun member-heard (cluster-member message)
  "Note that MESSAGE arrived from the conductor. A transport calls it as each
authenticated frame arrives, before MEMBER-RECEIVE acts on it. Returns the
contact phase"
  (member-advance cluster-member
                  (lambda (contact) (step-contact-heard contact (first message)))))

(defun member-tick (cluster-member)
  "Advance CLUSTER-MEMBER's contact one tick. Returns the contact phase"
  (member-advance cluster-member #'step-contact-tick))

(defun member-link-ended (cluster-member reason)
  "Note that the link to the conductor ended for REASON. Returns the contact phase"
  (member-advance cluster-member
                  (lambda (contact) (step-contact-lost contact reason))))

(defun member-contact-phase (cluster-member)
  (contact-phase (member-contact cluster-member)))

(defun member-finish (cluster-member)
  "Close out CLUSTER-MEMBER once its transport has stopped handing it
messages. A member that gave up rolls back what it is canarying and waits for
the rollback to finish. Either way a set prepared and never installed is
withdrawn. Returns :BYE, or the cause it gave up with"
  (let ((contact (member-contact cluster-member)))
    (ecase (contact-phase contact)
      (:ended
       (withdraw-prepared-set contact)
       :bye)
      (:gave-up
       (roll-back-canary cluster-member (list :conductor-lost :cause (contact-cause contact)))
       (member-bye cluster-member)
       (withdraw-prepared-set contact)
       (contact-cause contact)))))

(defun withdraw-prepared-set (contact)
  "Withdraw the set CONTACT holds. Returns what WITHDRAW-SET returns, or
:CONTINUE when it holds none"
  (let ((ps (contact-patch-set contact)))
    (if (eq ps :none)
        :continue
        (withdraw-set ps))))

(defun withdraw-set (ps)
  "Unregister PS if it was never installed, and audit it. Returns :WITHDRAWN,
or :CONTINUE when it was installed"
  (if (eq :withdrawn (splice::withdraw-registered-set ps))
      (progn (splice:audit :member-withdrew-set :patch-set (splice:patch-set-name ps))
             :withdrawn)
      :continue))

(defun member-receive (cluster-member message)
  "Act on MESSAGE from conductor and replying through SEND-TO-CONDUCTOR. Call
it from one thread in arrival order. :REPORT may block for up to 30 seconds.
Returns MESSAGE's kind, or :UNKNOWN-MESSAGE (audited, otherwise ignored)"
  (case (first message)
    (:prepare (member-prepare cluster-member (getf (rest message) :spec)) :prepare)
    (:commit (member-commit cluster-member) :commit)
    (:rollback (member-rollback cluster-member) :rollback)
    (:report (member-report cluster-member) :report)
    (:bye (member-bye cluster-member) :bye)
    (:heartbeat :heartbeat)
    (t (splice:audit :cluster-unknown-message :kind (first message))
       :unknown-message)))

(defun member-bye (cluster-member)
  "Let a set that is rolling back finish, so its last audit entries are written
before the transport closes the log. An abort during COMMIT ends this way.
Returns the state it waited for, :TIMEOUT or :NOT-ROLLING-BACK"
  (let ((ps (member-patch-set cluster-member)))
    (if (and (not (eq ps :none)) (splice::rolling-back-p (splice:patch-set-state ps)))
        (splice::wait-until-state ps #'splice::settled-state-p :timeout 30)
        :not-rolling-back)))

(defun member-prepare (cluster-member spec)
  ;; Only this worker thread publishes a set, so the contact cannot gain one
  ;; between this read and the build.
  (if (eq :none (member-patch-set cluster-member))
      (handler-case
          (let ((ps (build-patch-set spec)))
            (member-advance cluster-member (lambda (contact) (step-contact-prepared contact ps))))
        (error (e)
          (member-reply cluster-member (list :veto :reason (princ-to-string e)))))
      (member-advance cluster-member #'step-contact-second-prepare)))

(defun member-commit (cluster-member)
  "Install the set the contact holds. A :COMMIT with no set held, or on a set
that cannot install (withdrawn once the member finished, say), is audited as
:MEMBER-REFUSED-COMMIT and installs nothing"
  (let ((ps (member-patch-set cluster-member)))
    (if (eq ps :none)
        (splice:audit :member-refused-commit :reason :no-set)
        (commit-set cluster-member ps))))

(defun commit-set (cluster-member ps)
  (handler-case
      (progn
        (splice:install ps)
        (member-reply cluster-member '(:committed))
        (start-terminal-watch cluster-member ps)
        (member-committed (member-adapter cluster-member) cluster-member ps))
    (splice:patch-vetoed (e)
      (member-reply cluster-member (list :veto :reason (princ-to-string e))))
    (splice:illegal-transition (e)
      (splice:audit :member-refused-commit :reason :illegal-transition
                                           :patch-set (splice:patch-set-name ps)
                                           :state (splice:illegal-transition-from e)))))

(defun start-terminal-watch (cluster-member ps)
  "Thread that sends conductor :TERMINAL with the state WATCH-FOR-TERMINAL
returns, so conductor always hears an end from this member"
  (sb-thread:make-thread
   (lambda ()
     (member-reply cluster-member
                   (list :terminal :state (watch-for-terminal cluster-member ps))))
   :name (format nil "splice-member-watch-~a" (splice:patch-set-name ps))))

(defun watch-for-terminal (cluster-member ps)
  "Wait for PS to settle. After 2 minutes unsettled it sends :STALLED, which
makes conductor roll the cluster back, and waits 10 more. Returns the settled
state, or :WATCH-EXPIRED when the set never settled, a pseudo-state like the
conductor's :DIED"
  (let ((first-wait (splice::wait-until-state ps #'splice::settled-state-p :timeout 120)))
    (if (eq first-wait :timeout)
        (progn
          (member-reply cluster-member (list :stalled :state (splice:patch-set-state ps)))
          (let ((second-wait (splice::wait-until-state ps #'splice::settled-state-p
                                                       :timeout 600)))
            (if (eq second-wait :timeout) :watch-expired second-wait)))
        first-wait)))

(defun roll-back-canary (cluster-member trigger)
  "Roll CLUSTER-MEMBER's set back for TRIGGER if it is still canarying.
Returns what INITIATE-ROLLBACK-LOCKED returns, or :CONTINUE when there is no
set or it has left its canary stages"
  (let ((ps (member-patch-set cluster-member)))
    (if (eq ps :none)
        :continue
        (splice::with-set-lock (ps)
          (if (splice::canary-stage-p (splice:patch-set-state ps))
              (splice::initiate-rollback-locked ps trigger)
              :continue)))))

(defun member-rollback (cluster-member)
  "Roll set back if it is still 'canary-ing', otherwise answer :CONTINUE since
the conductor gates only rollback"
  (member-reply cluster-member
                (list :rollback-result
                      :outcome (roll-back-canary cluster-member '(:conductor-command)))))

(defun member-report (cluster-member)
  "Wait for a settled state and send :FINAL with the adapter's extra fields.
A member holding no set sends :FINAL with :STATE :NO-SET, audited as
:MEMBER-REPORTED-NO-SET"
  (let ((ps (member-patch-set cluster-member)))
    (if (eq ps :none)
        (progn (splice:audit :member-reported-no-set)
               (member-reply cluster-member (list :final :state :no-set)))
        (report-set cluster-member ps))))

(defun report-set (cluster-member ps)
  (splice::wait-until-state ps #'splice::settled-state-p :timeout 30)
  (let ((extra (final-report-fields (member-adapter cluster-member) ps)))
    (member-reply cluster-member
                  (list* :final
                         :state (splice:patch-set-state ps)
                         :reversal (splice::patch-set-last-reversal-report ps)
                         extra))))

(defun health-message (ps)
  "PS's error test as a :HEALTH message. :LLR-MILLI is the whole session's
error log odds in thousandths, which a stage change never resets. Read under
the set lock, so the fields come from one moment"
  (splice::with-set-lock (ps)
    (list :health
          :state (splice:patch-set-state ps)
          :fraction (splice::patch-set-current-fraction ps)
          :n (splice::canary-stage-observations (splice::patch-set-stage ps))
          :llr-milli (round (* 1000 (splice::session-error-log-odds ps))))))

(defun member-send-health (cluster-member)
  "Send the conductor the member's current SPRT health. The host's workload
can call it as much as it wants"
  (member-reply cluster-member (health-message (member-patch-set cluster-member))))
