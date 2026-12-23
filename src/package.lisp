;;;; package.lisp: package definition for splice

(defpackage #:splice
  (:use #:common-lisp)

  (:export
   ;; patch-set declaration and registry
   #:defpatch-set #:register-patch-set #:find-patch-set #:withdraw-patch-set
   #:patch-set #:patch-set-name #:patch-set-state #:patch-set-description
   #:new                                ; contract-time accessor for new fns

   ;; lifecycle
   #:install #:promote #:roll-back #:freeze #:unfreeze #:seal-patch
   #:wait-for-state
   #:patch-set-lifecycle-history

   ;; task scope / canary router
   #:with-task #:*task-id* #:current-route #:task-route-for

   ;; SPRT
   #:make-mixture-test #:mixture-observe #:mixture-verdict #:mixture-log-odds
   #:stage-budget

   ;; outcome reporting (harness -> evaluator)
   #:report-outcome

   ;; class migration
   #:migration-journal-count #:reverse-migration-report

   ;; audit
   #:anchor-audit-log #:open-audit-log #:resume-audit-log
   #:close-audit-log #:delete-audit-log
   #:audit #:*audit-log*
   #:verify-audit-chain #:reconstruct-state #:verify-reconstruction

   ;; conditions & restarts
   #:splice-condition #:patch-vetoed #:canary-anomaly #:canary-verdict
   #:migration-failure #:rollback-initiated #:rollback-failure
   #:illegal-transition #:illegal-transition-from #:illegal-transition-requested
   #:operator-decision #:unknown-patch-set
   #:fallback-to-old #:roll-back-patch #:freeze-patch #:promote-anyway
   #:let-splice-decide #:with-operator-decisions

   ;; condition readers
   #:splice-condition-patch-set
   #:patch-vetoed-contract #:patch-vetoed-detail
   #:canary-anomaly-cause #:canary-anomaly-task
   #:canary-verdict-stream #:canary-verdict-direction
   #:canary-verdict-n #:canary-verdict-llr
   #:migration-failure-instance #:migration-failure-direction
   #:migration-failure-cause
   #:rollback-initiated-trigger #:rollback-failure-cause
   #:operator-decision-point #:operator-decision-default
   #:operator-decision-cause
   #:unknown-patch-set-name

   ;; utilities
   #:sha256-hex #:sha256-octets-hex #:sha256-self-test
   #:hmac-sha256 #:same-octets-p #:join-octets))
