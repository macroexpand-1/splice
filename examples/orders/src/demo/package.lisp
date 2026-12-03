;;;; package.lisp: the package for the live-image demo's browser-free code.

(defpackage #:splice-orders/demo
  (:use #:common-lisp)
  (:local-nicknames (#:orders #:splice-orders))
  (:export
   ;; the snapshot contract
   #:+snapshot-version+ #:*current-act* #:*act-outcome*
   #:empty-snapshot #:next-snapshot #:snapshot-get
   #:write-snapshot #:read-snapshot #:read-all-snapshots

   ;; the sampler
   #:start-sampler #:stop-sampler #:run-sampler #:sample-once

   ;; renderers and the presenter gate
   #:render-frame #:js-string #:*palette*
   #:page-html #:page-script
   #:gate #:make-gate #:open-gate #:await-gate #:release-gate #:gate-waiters

   ;; act 3: the audit log
   #:chain-result #:chain-check-js #:tamper-check-js #:reconstruction-text
   #:log-story #:tamper-story #:call-with-tampered-copy

   ;; recording and replay
   #:make-recorder #:record-snapshot #:close-recorder #:take-snapshot #:load-recording #:replay-recording
   #:start-player #:stop-player #:jump-player #:pause-player #:play-span

   ;; the deck: stepping through recorded runs
   #:deck-beats #:beat-action #:step-index #:recording-holds #:resume-index
   #:check-recording #:splice-commit

   ;; the act driver
   #:*gate* #:*demo-log-path*
   #:start-act #:run-act #:stop-act #:reset-between-acts
   #:start-recording #:stop-recording #:restart-sampler))
