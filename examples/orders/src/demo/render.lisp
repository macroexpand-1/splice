;;;; render.lisp: pure renderers from snapshots to JavaScript strings for the page.

(in-package #:splice-orders/demo)

(defparameter *chapters*
  '("A Clean Patch Promotes" "A Faulty Patch Rolls Back" "The Audit Trail")
  "The demo's three parts, in order, as the bar across the top of the page names them")

(defparameter *palette*
  '(:bg "#f2f1ec" :card "#ffffff" :line "#e2e0d8"
    :ink "#16181d" :muted "#686c75" :faint "#b8bbc2"
    :old "#9ba1aa" :new "#1d5bd6"
    :reject "#cf3a2f" :accept "#1f8a4c" :hold "#b4690e")
  "Every color the page uses, by role. Injected into the page CSS as --role.")

(defun color (key)
  "A CSS reference to palette entry KEY."
  (format nil "var(--~(~a~))" key))

;;; ---------------------------------------------------------------------
;;; Page skeleton

(defun page-css ()
  (format nil ":root{~{--~(~a~):~a;~}}~a~a~a~a~a" *palette*
          (base-css) (header-css) (card-css) (panel-css) (chain-css)))

(defun base-css ()
  ":root{--sans:-apple-system,BlinkMacSystemFont,'SF Pro Text','Segoe UI','Helvetica Neue',Arial,sans-serif;
--mono:'SF Mono',ui-monospace,Menlo,Consolas,monospace}
html{font-size:clamp(14px,1.1vw,24px)}
body{margin:0;background:var(--bg);color:var(--ink);font-family:var(--sans);line-height:1.4;
font-variant-numeric:tabular-nums;-webkit-font-smoothing:antialiased}
[hidden]{display:none!important}
.app{display:flex;flex-direction:column;height:100vh}
button{font:inherit;font-size:1rem;font-weight:600;border-radius:.6rem;padding:.7rem 1.3rem;cursor:pointer;
border:1px solid var(--ink);background:var(--ink);color:var(--card)}
button.hold{background:var(--hold);border-color:var(--hold)}
button.quiet{background:var(--card);color:var(--ink);border-color:var(--line)}
button:disabled{background:var(--card);border-color:var(--line);color:var(--faint);cursor:default}
kbd{font-family:var(--mono);font-size:.75rem;font-weight:500;margin-left:.6rem;padding:.1rem .4rem;
border:1px solid currentColor;border-radius:.3rem;opacity:.7}
")

(defun header-css ()
  ".top{display:grid;grid-template-columns:minmax(0,1fr) auto auto;align-items:center;gap:2.5rem;
padding:1.2rem 1.75rem;background:var(--card);border-bottom:1px solid var(--line)}
.story{display:flex;list-style:none;margin:0;padding:0 1.75rem;background:var(--card);border-bottom:1px solid var(--line)}
.chapter{flex:1;display:flex;align-items:center;gap:.65rem;padding:.75rem 0 .65rem;margin-bottom:-1px;
border-bottom:3px solid transparent;font-size:1rem;font-weight:600;color:var(--faint)}
.chapter+.chapter{padding-left:1.25rem}
.num{flex:none;width:1.5rem;height:1.5rem;border-radius:50%;border:2px solid var(--line);box-sizing:border-box;
display:grid;place-items:center;font-size:.78rem;font-weight:700}
.chapter.now{color:var(--ink);border-bottom-color:var(--new)}
.chapter.now .num{border-color:var(--ink)}
.chapter.past{color:var(--muted)}
.chapter.past .num{background:var(--muted);border-color:var(--muted);color:var(--card);font-size:0}
.chapter.past .num::after{content:'\\2713';font-size:.8rem}
.headline{font-size:2.1rem;font-weight:700;letter-spacing:-.015em;line-height:1.15}
.detail{font-size:1.05rem;color:var(--muted);margin-top:.25rem;min-height:1.45em}
body[data-tone=hold] .headline{color:var(--hold)}
body[data-tone=good] .headline{color:var(--accept)}
body[data-tone=bad] .headline{color:var(--reject)}
.stepper{display:flex;align-items:center;list-style:none;margin:0;padding:0}
.step{display:flex;align-items:center;gap:.5rem;font-size:.95rem;font-weight:600;color:var(--faint)}
.step+.step::before{content:'';width:2rem;height:2px;background:var(--line);margin:0 .6rem}
.mark{width:1.55rem;height:1.55rem;border-radius:50%;border:2px solid var(--line);box-sizing:border-box;
display:grid;place-items:center;font-size:.8rem;color:var(--card);background:var(--card)}
.step.done{color:var(--ink)}.step.done .mark{background:var(--ink);border-color:var(--ink)}
.step.done+.step::before{background:var(--ink)}
.step.current{color:var(--new)}
.step.current .mark{border-color:var(--new);box-shadow:0 0 0 .3rem color-mix(in srgb,var(--new) 16%,transparent)}
.step.current .mark::after{content:'';width:.55rem;height:.55rem;border-radius:50%;background:var(--new)}
.step.failed{color:var(--reject)}.step.failed .mark{background:var(--reject);border-color:var(--reject)}
.actions{display:flex;align-items:center;gap:.75rem}
#controls{display:flex;gap:.75rem}
.faults{font-size:.9rem;font-weight:600;color:var(--card);background:var(--reject);padding:.35rem .8rem;border-radius:999px}
.replay{display:flex;gap:1.5rem;align-items:center;padding:.7rem 1.75rem;background:var(--card);
border-bottom:1px solid var(--line);color:var(--muted)}
.replay input{flex:1;accent-color:var(--new)}
")

(defun card-css ()
  ".card{background:var(--card);border:1px solid var(--line);border-radius:14px;padding:1.1rem 1.35rem;
display:flex;flex-direction:column;min-width:0;min-height:0;transition:opacity .4s ease,box-shadow .4s ease}
.card h2{margin:0;font-size:1.15rem;font-weight:700;letter-spacing:-.005em}
.card .sub{margin:.15rem 0 .9rem;font-size:.9rem;color:var(--muted)}
#card-lanes .sub{margin-bottom:.6rem}
body[data-focus~=split] #card-split,body[data-focus~=evidence] #card-evidence,
body[data-focus~=field] #card-field,body[data-focus~=lanes] #card-lanes{border-color:var(--new);
box-shadow:0 0 0 2px var(--new),0 .6rem 2rem color-mix(in srgb,var(--ink) 10%,transparent)}
.legend{display:flex;flex-wrap:wrap;gap:.3rem 1.25rem;font-size:.85rem;color:var(--muted);margin-top:auto;padding-top:.6rem}
.born{margin-left:auto}
.key{display:inline-block;width:.75rem;height:.75rem;border-radius:50%;margin-right:.4rem;vertical-align:-.05rem}
.key.old{background:color-mix(in srgb,var(--old) 45%,var(--card))}.key.new{background:var(--new)}
.key.stranded{box-sizing:border-box;border:2px solid var(--reject)}
.stranded-key{display:none}#card-field:has(.dot.stranded) .stranded-key{display:inline}
.key.code-old{border-radius:3px;background:color-mix(in srgb,var(--old) 30%,var(--card))}
.key.code-new{border-radius:3px;background:var(--new)}
")

(defun panel-css ()
  ".panels{display:grid;grid-template-columns:minmax(0,5fr) minmax(0,7fr);
grid-template-rows:auto minmax(0,1fr) auto;grid-template-areas:'split evidence' 'field evidence' 'lanes evidence';
gap:1.1rem;padding:1.1rem 1.75rem 1.5rem;flex:1;min-height:0}
#card-split{grid-area:split}#card-evidence{grid-area:evidence}#card-field{grid-area:field}#card-lanes{grid-area:lanes}
.fn{display:grid;grid-template-columns:minmax(8.5rem,auto) minmax(4rem,1fr) minmax(9rem,auto);align-items:center;gap:1rem}
.fn+.fn{margin-top:.75rem}
.fn-row{display:contents}
.fn code{order:1;font-family:var(--mono);font-size:1rem;font-weight:600}
.fn .bar{order:2}
.fn-tag{order:3;text-align:right;font-size:.9rem;color:var(--muted)}.fn-tag.bad{color:var(--reject);font-weight:600}
.bar{height:.8rem;border-radius:999px;background:color-mix(in srgb,var(--old) 30%,var(--card));overflow:hidden}
.bar-new{display:block;height:100%;background:var(--new);border-radius:999px;transition:width .5s ease}
.bar.foreign{background:repeating-linear-gradient(45deg,var(--reject) 0 6px,var(--card) 6px 12px)}
#field{width:100%;flex:1 1 0;min-height:2.5rem}
#card-field{overflow:hidden}
.dot{transition:fill .4s ease}
.dot.old{fill:color-mix(in srgb,var(--old) 45%,var(--card))}
.dot.new{fill:var(--new)}
.dot.stranded{fill:var(--card);stroke:var(--reject);stroke-width:3}
.foot{margin:.6rem 0 0;font-size:.85rem;color:var(--muted)}
#lanes{display:flex;flex-wrap:wrap;gap:.5rem}
.lane{display:inline-flex;align-items:center;gap:.5rem;padding:.3rem .35rem .3rem .7rem;
border:1px solid var(--line);border-radius:999px}
.lane:not(:has(.chip)){padding-right:.7rem}
body[data-tone=hold] .lane:has(.chip.old){border-color:var(--hold);border-width:2px;
background:color-mix(in srgb,var(--hold) 8%,var(--card))}
body[data-tone=hold] .lane:has(.chip.old) .chip.old{border-color:var(--hold)}
.thread{font-family:var(--mono);font-size:.85rem;color:var(--muted)}
.chip{font-size:.8rem;font-weight:600;padding:.15rem .65rem;border-radius:999px}
.chip.old{color:var(--ink);border:1.5px solid var(--old)}
.chip.new{color:var(--card);background:var(--new);border:1.5px solid var(--new)}
#evidence{flex:1;min-height:0}#evidence svg{width:100%;height:100%}
svg text{font-family:var(--sans)}
.banner{display:none;margin:1.5rem 1.75rem;font-size:1.4rem;font-weight:600}
.chain{display:none;flex-direction:column;gap:1.1rem;padding:1.1rem 1.75rem 1.5rem;flex:1;min-height:0}
body[data-mode=chain] .panels,body[data-mode=banner] .panels,body[data-mode=chain] .replay{display:none!important}
body[data-mode=chain] .chain,body[data-mode=banner] .banner{display:flex}
body[data-mode=chain] #controls{visibility:hidden}
")

(defun chain-css ()
  "#chain-verdict{flex:none}
#chain-record{flex:1;min-height:0;display:flex;flex-direction:column}
#chain-record h2{margin:0}
#chain-record:empty{display:none}
body[data-chain=tamper] #chain-record{opacity:.32}
.verdict{display:flex;align-items:center;gap:1.1rem}
.seal{flex:none;width:2.6rem;height:2.6rem;border-radius:50%;display:grid;place-items:center;
font-size:1.3rem;font-weight:700;color:var(--card)}
.seal.good{background:var(--accept)}.seal.bad{background:var(--reject)}
.verdict-title{font-size:1.45rem;font-weight:700}.verdict-sub{color:var(--muted);margin-top:.1rem}
#chain-verdict{flex-direction:row;align-items:center;gap:2rem}
.note{margin:0 0 0 auto;max-width:30rem;padding-left:1.5rem;border-left:1px solid var(--line);font-size:.92rem;color:var(--muted)}
body[data-chain=tamper] #chain-verdict{flex-direction:column;align-items:stretch;gap:0}
body[data-chain=tamper] .note{display:none}
.acts{display:grid;grid-template-columns:1fr 1fr;gap:2rem;min-height:0;overflow:hidden}
.act-log h3{margin:0 0 .4rem;font-size:.95rem;font-weight:700;color:var(--ink)}
table.log{width:100%;border-collapse:collapse;font-size:.84rem}
.log td{padding:.2rem .7rem .2rem 0;border-top:1px solid var(--line);white-space:nowrap;vertical-align:baseline}
.log .seq{text-align:right;color:var(--muted);width:4.5rem}
.log .time{font-family:var(--mono);color:var(--muted);width:5.5rem}
.log .event{font-family:var(--mono);font-weight:600}
.log .detail{color:var(--muted);width:100%}
.log .hash{font-family:var(--mono);color:var(--faint);text-align:right}
.routine{display:flex;flex-wrap:wrap;align-items:baseline;gap:.5rem 1.4rem;margin-top:auto;padding-top:.9rem;
border-top:1px solid var(--line);font-size:.9rem;color:var(--muted)}
.count{font-family:var(--mono)}.count b{font-family:var(--sans);color:var(--ink)}
.link{display:flex;align-items:stretch;gap:1rem;margin-top:1.1rem;padding-top:1.1rem;border-top:1px solid var(--line)}
.entry{flex:1;min-width:0;border:1px solid var(--line);border-radius:10px;padding:.9rem 1rem}
.entry-head{font-weight:700;margin-bottom:.5rem}.entry-head span{font-family:var(--mono);font-weight:500;color:var(--muted);margin-left:.4rem}
.excerpt{display:block;font-family:var(--mono);font-size:.85rem;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;
background:var(--bg);border-radius:6px;padding:.5rem .6rem;margin-bottom:.6rem}
.excerpt del{color:var(--muted)}
.excerpt ins{text-decoration:none;font-weight:700;color:var(--card);background:var(--reject);border-radius:3px;padding:0 .15rem}
.hashline{font-size:.95rem;color:var(--muted)}.hashline code{font-family:var(--mono);color:var(--ink)}
.hashline code.bad{color:var(--reject);font-weight:600}
.link-break{align-self:center;font-weight:700;color:var(--reject);white-space:nowrap}
")

(defun page-html ()
  "The page skeleton. Frames fill it in; nothing in it depends on a snapshot."
  (format nil "<style>~a</style><div class='app'>~a~a~a~a~a</div>"
          (page-css) (story-html (story-chapters 0)) (header-html) (replay-html)
          (panels-html) (chain-html)))

(defun story-chapters (current)
  "Each of *chapters* as (name . :past, :now or :next), given CURRENT, the part on stage
counting from 1. CURRENT 0 means none has started"
  (loop for name in *chapters*
        for number from 1
        collect (cons name (cond ((< number current) :past)
                                 ((= number current) :now)
                                 (t :next)))))

(defun story-html (chapters)
  (format nil "<ol class='story' id='story'>~a</ol>" (chapters-html chapters)))

(defun chapters-html (chapters)
  (format nil "~{~a~}"
          (loop for (name . place) in chapters
                for number from 1
                collect (format nil "<li class='chapter ~(~a~)'><span class='num'>~d</span>~a</li>"
                                place number name))))

(defun story-js (current)
  "Mark CURRENT, counting from 1, as the part on stage in the bar across the top"
  (set-html "story" (chapters-html (story-chapters current))))

(defun header-html ()
  "<header class='top'><div>
<div class='headline' id='state'>Waiting to start</div><div class='detail' id='detail'></div></div>
<ol class='stepper' id='stepper'></ol>
<div class='actions'><span id='faults' class='faults' hidden></span><span id='controls'>
<button id='release' class='hold' disabled onclick='this.disabled=true'>Release</button>
<button id='next' disabled onclick='this.disabled=true'>Next<kbd>Space</kbd></button></span>
<button id='back' hidden></button><button id='forward' hidden></button></div></header>")

(defun replay-html ()
  "<div class='replay' id='replay' hidden><span id='replay-label'></span>
<input id='scrub' type='range' min='0' max='0' value='0'>
<button id='pause' class='quiet'>Pause</button><button id='play' class='quiet'>Play</button></div>
<div class='banner card' id='banner'></div>")

(defun panels-html ()
  "<main class='panels'>
<section class='card' id='card-split'><h2>Traffic Split</h2><p class='sub'>Where calls to each patched function go</p>
<div id='call-graph'></div><div class='legend'><span><span class='key code-old'></span>Old Code</span>
<span><span class='key code-new'></span>New Code</span></div></section>
<section class='card' id='card-evidence'><h2>Canary Test</h2>
<p class='sub'>Evidence that new code is worse than old, per signal</p><div id='evidence'></div></section>
<section class='card' id='card-field'><h2>Orders in Memory</h2><p class='sub'>Each dot is a live order object</p>
<svg id='field' viewBox='0 0 600 30'></svg>
<div class='legend'><span><span class='key old'></span>Old Shape</span>
<span><span class='key new'></span>New Shape</span>
<span class='stranded-key'><span class='key stranded'></span>Left on the Old Shape at Promotion</span>
<span class='born' id='canary-born'></span></div></section>
<section class='card' id='card-lanes'><h2>Tasks in Flight</h2><p class='sub'>The code each running task is pinned to</p>
<div id='lanes'></div></section></main>")

(defun chain-html ()
  "<div class='chain'><section class='card' id='chain-verdict'></section>
<section class='card' id='chain-record'></section></div>")

(defun page-script ()
  "Page-side helpers: spliceDot and spliceClear for the field, and the keys. Space is Next
while Next is enabled and a step forward otherwise; the arrow keys step through a deck."
  "(function(){
var NS='http://www.w3.org/2000/svg',cols=34,step=30;
function field(){return document.getElementById('field');}
function addDot(f){var n=f.childNodes.length,c=document.createElementNS(NS,'circle');
 c.setAttribute('cx',(n%cols)*step+step/2);c.setAttribute('cy',Math.floor(n/cols)*step+step/2);
 c.setAttribute('r',11);f.appendChild(c);
 f.setAttribute('viewBox','0 0 '+cols*step+' '+(Math.floor(n/cols)+1)*step);}
window.spliceClear=function(){var f=field();while(f.firstChild){f.removeChild(f.firstChild);}};
window.spliceDot=function(i,style){var f=field();
 while(f.childNodes.length<=i){addDot(f);}
 f.childNodes[i].setAttribute('class','dot '+style);};
function click(id){document.getElementById(id).click();}
document.addEventListener('keydown',function(e){
 if(e.key===' '){e.preventDefault();click(document.getElementById('next').disabled?'forward':'next');}
 else if(e.key==='ArrowRight'){e.preventDefault();click('forward');}
 else if(e.key==='ArrowLeft'){e.preventDefault();click('back');}});
})();")

;;; ---------------------------------------------------------------------
;;; Script builders

(defun js-string (string)
  "STRING as a double-quoted JavaScript literal, inert even inside a script element."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for (char next) on (coerce string 'list)
          do (write-string (js-escape char next) out))
    (write-char #\" out)))

(defun js-escape (char next)
  (case char
    (#\\ "\\\\")
    (#\" "\\\"")
    (#\Newline "\\n")
    (#\Return "\\r")
    (#\< (if (eql next #\/) "<\\" "<"))
    (t (string char))))

(defun js-bool (flag)
  (if flag "true" "false"))

(defun html-escape (text)
  "TEXT with the four characters that matter in markup replaced by entities."
  (with-output-to-string (out)
    (loop for char across (princ-to-string text)
          do (write-string (case char
                             (#\& "&amp;") (#\< "&lt;") (#\> "&gt;") (#\' "&#39;")
                             (t (string char)))
                           out))))

(defun set-property (id name value)
  "JavaScript assigning VALUE, already a JavaScript literal, to property NAME of element ID."
  (format nil "document.getElementById(~a)[~a]=~a;" (js-string id) (js-string name) value))

(defun set-text (id text)
  (set-property id "textContent" (js-string (princ-to-string text))))

(defun set-html (id html)
  (set-property id "innerHTML" (js-string html)))

(defun set-disabled (id flag)
  (set-property id "disabled" (js-bool flag)))

(defun set-hidden (id flag)
  (set-property id "hidden" (js-bool flag)))

(defun set-body-data (name value)
  "JavaScript setting the body's data-NAME attribute to VALUE, a string"
  (format nil "document.body.dataset[~a]=~a;" (js-string name) (js-string value)))

(defun set-mode (mode)
  (set-body-data "mode" mode))

;;; ---------------------------------------------------------------------
;;; Frames

(defun same-input-p (input previous next)
  "True when PREVIOUS exists and INPUT, a function of a snapshot, gives equal results for both."
  (and previous (equal (funcall input previous) (funcall input next))))

(defun render-frame (previous next)
  "JavaScript strings that bring a page showing PREVIOUS up to NEXT.
PREVIOUS is NIL for a fresh page, which gets every region."
  (if (eql +snapshot-version+ (getf next :version))
      (remove :unchanged
              (list (if previous :unchanged (set-mode "live"))
                    (render-strip previous next)
                    (render-call-graph previous next)
                    (render-field previous next)
                    (render-lanes previous next)
                    (render-evidence previous next)
                    (render-replay previous next)))
      (list (render-version-banner next))))

(defun render-version-banner (snapshot)
  (concatenate 'string
               (set-mode "banner")
               (set-text "banner" (format nil "Unknown snapshot version ~a: update the view or re-record"
                                          (getf snapshot :version)))))

;;; ---------------------------------------------------------------------
;;; Status: what the act is doing, as one keyword

(defun canary-state-p (state)
  (member state '(:canary-5 :canary-25 :canary-100)))

(defun draining-p (set)
  (and (eq :promoting (getf set :state))
       (plusp (or (getf set :pinned-old) 0))))

(defun status-of (snapshot)
  "One of :idle :paused :canary :draining :promoting :promoted :rolling-back
:rolled-back :frozen or :other, from SNAPSHOT's act, pause and set state"
  (let* ((set (getf snapshot :set))
         (state (getf set :state)))
    (cond ((null (getf (getf snapshot :session) :act)) :idle)
          ((integerp (getf snapshot :paused-at)) :paused)
          ((draining-p set) :draining)
          ((canary-state-p state) :canary)
          ((member state '(:promoting :swapping)) :promoting)
          ((eq state :promoted) :promoted)
          ((member state '(:rolling-back :restoring)) :rolling-back)
          ((eq state :rolled-back) :rolled-back)
          ((eq state :frozen) :frozen)
          (t :other))))

(defun stage-fraction (set index)
  "The percent of tasks stage INDEX of SET's ramp routes to new code"
  (or (nth index (getf set :ramp)) 0))

(defun headline (snapshot)
  "The big line for SNAPSHOT"
  (let ((set (getf snapshot :set)))
    (ecase (status-of snapshot)
      (:idle "Waiting to start")
      (:paused (format nil "Ready for the ~d% stage" (stage-fraction set (getf snapshot :paused-at))))
      (:canary (format nil "~d% of tasks on new code" (or (getf set :fraction) 0)))
      (:draining (format nil "Waiting for ~d task~:p on old code" (getf set :pinned-old)))
      (:promoting "Promoting")
      (:promoted "Promoted")
      (:rolling-back "Rolling back")
      (:rolled-back "Rolled back")
      (:frozen "Frozen")
      (:other (format nil "~:(~a~)" (getf set :state))))))

(defun detail (snapshot)
  "The line under the headline for SNAPSHOT"
  (ecase (status-of snapshot)
    (:idle "")
    (:paused (format nil "Press Next to route ~d% of tasks to the new code"
                     (stage-fraction (getf snapshot :set) (getf snapshot :paused-at))))
    (:canary "The test compares errors and latency with the old code, task by task")
    (:draining "Promotion never swaps code under a running task")
    (:promoting "Installing the new code for good")
    (:promoted "The new code is the only code now")
    (:rolling-back "The test found harm, so the old code is coming back")
    (:rolled-back "Old code restored, and every order is back in its old shape")
    (:frozen "Waiting for an operator to decide")
    (:other "")))

(defun tone (status)
  "The headline's tone for STATUS: neutral, hold, good or bad"
  (ecase status
    ((:idle :paused :canary :promoting :other) "neutral")
    ((:draining :frozen) "hold")
    (:promoted "good")
    ((:rolling-back :rolled-back) "bad")))

(defun focus-panels (snapshot)
  "The panels that matter at SNAPSHOT's beat, space-separated. Empty means all of them"
  (ecase (status-of snapshot)
    ((:idle :frozen :other) "")
    (:paused (if (eql 0 (getf snapshot :paused-at)) "split evidence" "evidence"))
    (:canary "evidence")
    (:draining "lanes")
    (:rolling-back "evidence split")
    (:rolled-back "evidence split field")
    ((:promoting :promoted) "split field")))

;;; ---------------------------------------------------------------------
;;; Header

(defun next-enabled-p (snapshot)
  "True while the pacer holds a stage: :paused-at is a stage index, not :none."
  (integerp (getf snapshot :paused-at)))

(defun strip-input (snapshot)
  (list (getf (getf snapshot :session) :act)
        (getf snapshot :set)
        (getf snapshot :paused-at)
        (getf snapshot :faults)))

(defun render-strip (previous next)
  (if (same-input-p #'strip-input previous next)
      :unchanged
      (concatenate 'string
                   (status-js next)
                   (set-html "stepper" (stepper-html next))
                   (set-text "faults" (faults-text (getf next :faults)))
                   (set-hidden "faults" (null (getf next :faults)))
                   (set-disabled "next" (not (next-enabled-p next)))
                   (set-disabled "release" (not (draining-p (getf next :set)))))))

(defun status-js (snapshot)
  (concatenate 'string
               (story-js (session-act snapshot))
               (set-text "state" (headline snapshot))
               (set-text "detail" (detail snapshot))
               (set-body-data "tone" (tone (status-of snapshot)))
               (set-body-data "focus" (focus-panels snapshot))))

(defun faults-text (faults)
  "The badge text for FAULTS, the sampler's strings from the previous frame."
  (format nil "~d fault~:p: ~a" (length faults) (or (first faults) "")))

(defun session-act (snapshot)
  "The act SNAPSHOT's session runs, 1 or 2, or 0 between sessions"
  (let ((act (getf (getf snapshot :session) :act)))
    (if (member act '(1 2)) act 0)))

;;; ---------------------------------------------------------------------
;;; Stepper: the ramp's stages, then promotion

(defun step-states (snapshot)
  "One of :done :current :failed or :todo per ramp stage, then one for promotion"
  (let* ((set (getf snapshot :set))
         (stages (length (getf set :ramp)))
         (index (or (getf set :stage-index) 0)))
    (ecase (status-of snapshot)
      ((:paused :canary :frozen :other) (steps-at index stages :current))
      ((:rolling-back :rolled-back) (steps-at index stages :failed))
      ((:draining :promoting) (steps-at stages stages :current))
      (:promoted (steps-at (1+ stages) stages :current))
      (:idle '()))))

(defun steps-at (index stages mark)
  "STAGES+1 step states: :done before INDEX, MARK at INDEX, :todo after"
  (loop for step from 0 to stages
        collect (cond ((< step index) :done)
                      ((= step index) mark)
                      (t :todo))))

(defun step-labels (snapshot)
  (append (mapcar (lambda (percent) (format nil "~d%" percent))
                  (getf (getf snapshot :set) :ramp))
          (list "Promote")))

(defun stepper-html (snapshot)
  (format nil "~{~a~}" (mapcar #'step-html (step-states snapshot) (step-labels snapshot))))

(defun step-html (state label)
  (format nil "<li class='step ~(~a~)'><span class='mark'>~a</span>~a</li>"
          state (step-mark state) (html-escape label)))

(defun step-mark (state)
  (ecase state
    (:done "&#10003;")
    (:failed "&#10005;")
    ((:current :todo) "")))

;;; ---------------------------------------------------------------------
;;; Traffic split

(defun call-graph-input (snapshot)
  (list (getf snapshot :functions)
        (getf (getf snapshot :set) :fraction)))

(defun render-call-graph (previous next)
  (if (same-input-p #'call-graph-input previous next)
      :unchanged
      (set-html "call-graph" (call-graph-html next))))

(defun call-graph-html (snapshot)
  (let ((fraction (or (getf (getf snapshot :set) :fraction) 0)))
    (format nil "~{~a~}" (mapcar (lambda (fn) (function-row-html fn fraction))
                                 (getf snapshot :functions)))))

(defun function-row-html (fn fraction)
  "FN's name, where its calls go, and a bar whose filled part is the new share"
  (destructuring-bind (tag bar-class new-percent) (split-parts (getf fn :installed) fraction)
    (format nil "<div class='fn'><div class='fn-row'><code>~a</code>~a</div><div class='bar ~a'><span class='bar-new' style='width:~d%'></span></div></div>"
            (html-escape (string-downcase (getf fn :name))) tag bar-class new-percent)))

(defun split-parts (installed fraction)
  "The tag HTML, bar class and new-code percent for a function whose name resolves to INSTALLED"
  (ecase installed
    (:split (list (format nil "<span class='fn-tag'>~d% old · ~d% new</span>" (- 100 fraction) fraction)
                  "split" fraction))
    (:new (list "<span class='fn-tag'>New Code Only</span>" "all-new" 100))
    (:old (list "<span class='fn-tag bad'>New Code Removed</span>" "all-old" 0))
    (:foreign (list "<span class='fn-tag bad'>Changed outside splice</span>" "foreign" 0))))

;;; ---------------------------------------------------------------------
;;; Order field

(defun render-field (previous next)
  (let ((script (format nil "~a~{~a~}~a"
                        (if (field-reset-p previous next) "spliceClear();" "")
                        (changed-dots (if (field-reset-p previous next) #() (field-styles previous))
                                      (field-styles next))
                        (canary-born-text previous next))))
    (if (string= script "") :unchanged script)))

(defun field-reset-p (previous next)
  "True when the field must be cleared and drawn whole (fresh page or new order count)"
  (or (null previous)
      (/= (length (getf previous :orders)) (length (getf next :orders)))))

(defun field-styles (snapshot)
  (let ((set-state (getf (getf snapshot :set) :state))
        (shape (getf (getf snapshot :class) :shape)))
    (map 'vector (lambda (state) (dot-style state set-state shape)) (getf snapshot :orders))))

(defun dot-style (state set-state shape)
  "The shape an order shows: \"old\", \"new\", or \"stranded\" for one promotion left untouched.
A :CURRENT order holds whatever shape the class has; a :PENDING one still holds the old"
  (ecase state
    (:migrated "new")
    (:pending (if (eq set-state :promoted) "stranded" "old"))
    (:current (if (eq shape :original) "old" "new"))))

(defun changed-dots (old new)
  "One spliceDot call per position whose style differs between OLD and NEW"
  (loop for style across new
        for i from 0
        unless (and (< i (length old)) (equal style (aref old i)))
          collect (format nil "spliceDot(~d,~a);" i (js-string style))))

(defun canary-born-text (previous next)
  (if (same-input-p (lambda (s) (getf s :canary-born)) previous next)
      ""
      (set-text "canary-born" (canary-born-line (getf next :canary-born)))))

(defun canary-born-line (born)
  (let ((old (or (getf born :old) 0))
        (new (or (getf born :new) 0)))
    (if (= 0 old new)
        ""
        (format nil "Created in the canary: ~:d by old code · ~:d by new" old new))))

;;; ---------------------------------------------------------------------
;;; Thread lanes

(defun render-lanes (previous next)
  (if (same-input-p (lambda (s) (getf s :threads)) previous next)
      :unchanged
      (set-html "lanes" (format nil "~{~a~}" (mapcar #'lane-html (getf next :threads))))))

(defun lane-html (thread)
  (format nil "<span class='lane'><span class='thread'>~a</span>~{~a~}</span>"
          (html-escape (string-downcase (getf thread :name)))
          (mapcar #'pin-chip-html (getf thread :pins))))

(defun pin-chip-html (pin)
  "A chip for PIN. (set-name . route) pair"
  (format nil "<span class='chip ~(~a~)'>~:(~a~) Code</span>"
          (cdr pin) (html-escape (string (cdr pin)))))

;;; ---------------------------------------------------------------------
;;; Canary test evidence

(defun render-evidence (previous next)
  (if (same-input-p (lambda (s) (getf s :sprt)) previous next)
      :unchanged
      (set-html "evidence" (evidence-svg (getf next :sprt)))))

(defun evidence-svg (sprt)
  (svg 800 580
       (append (stream-chart "Errors" (getf sprt :errors) sprt 0)
               (stream-chart "Latency" (getf sprt :slow) sprt 290))))

(defun stream-chart (label points sprt top)
  "One stream's POINTS as SVG parts, TOP pixels down against SPRT's shared bounds
Walks without bounds yet is a label alone"
  (list* (svg-text (plot-left) (+ top 26) label :ink :size 24 :weight 700)
         (if (getf sprt :trimmed) (svg-text (plot-right) (+ top 26) "Trimmed" :muted :anchor "end") "")
         (if (getf sprt :upper)
             (walk-parts points sprt top)
             (list (svg-rect (plot-left) (+ top 44) (plot-width) 180 :bg :radius 10)
                   (svg-text (+ (plot-left) (round (plot-width) 2)) (+ top 140)
                             "No Observations Yet" :muted :anchor "middle")))))

(defun plot-left ()
  "The x where a walk's plot starts. Left of it is the margin that names the lines"
  150)

(defun plot-right ()
  780)

(defun plot-width ()
  (- (plot-right) (plot-left)))

(defun walk-parts (points sprt top)
  (let ((x (x-scale points sprt))
        (y (y-scale points sprt top)))
    (list (plot-frame y sprt top)
          (bound-line y (getf sprt :upper) "Roll Back" :reject)
          (if (<= (getf sprt :budget) (x-max points sprt))
              (budget-line x (getf sprt :budget) top)
              (budget-note (getf sprt :budget) top))
          (walk-line x y points)
          (walk-end x y points)
          (top-arrow x points sprt top))))

(defun x-max (points sprt)
  "The observation count at the chart's right edge: a quarter past the newest n, never past
the budget unless the walk is, so a walk that rejects early still fills the chart"
  (let ((newest (or (car (first (last points))) 0)))
    (max 1 newest (min (getf sprt :budget) (ceiling (* 5 newest) 4)))))

(defun x-scale (points sprt)
  "Pixel x for an observation count N, from X-MIN at the plot's left edge to X-MAX at its right"
  (let ((x-min (x-min points))
        (x-max (x-max points sprt)))
    (lambda (n) (round (+ (plot-left) (* (plot-width) (/ (- n x-min) (max 1 (- x-max x-min)))))))))

(defun x-min (points)
  "The observation count at the chart's left edge: the oldest point kept, which is past 0
once old points are trimmed, so the walk always starts at the left edge"
  (if points (car (first points)) 0))

(defun y-floor (points sprt)
  "The log odds at the chart's bottom edge: just under the walk's lowest point, so a walk
that never drops below 0 fills the chart, and never deeper than the reject line is high"
  (let ((lowest (reduce #'min points :key #'cdr :initial-value 0)))
    (max (- (+ (getf sprt :upper) 1)) (- lowest 1))))

(defun y-scale (points sprt top)
  "Pixel y for log odds, from Y-FLOOR up to one beyond the reject line, clamped to both."
  (let* ((hi (+ (getf sprt :upper) 1))
         (lo (y-floor points sprt)))
    (lambda (log-odds)
      (round (+ top 44 (* 180 (/ (- hi (max lo (min hi log-odds))) (- hi lo))))))))

(defun plot-frame (y sprt top)
  "The plot's background, a tinted zone past the reject line, and the zero line named in
the margin"
  (format nil "~a<rect x='~d' y='~d' width='~d' height='~d' fill='~a' fill-opacity='0.07'/>~a~a"
          (svg-rect (plot-left) (+ top 44) (plot-width) 180 :bg :radius 0)
          (plot-left) (+ top 44) (plot-width) (- (funcall y (getf sprt :upper)) top 44) (color :reject)
          (svg-line (plot-left) (funcall y 0) (plot-right) (funcall y 0) 2 :line)
          (margin-label (funcall y 0) "No Difference" :muted)))

(defun bound-line (y value label key)
  (format nil "~a~a"
          (svg-line (plot-left) (funcall y value) (plot-right) (funcall y value) 3 key)
          (margin-label (funcall y value) label key)))

(defun margin-label (line-y label key)
  "LABEL in the margin left of the plot, level with the line at LINE-Y"
  (svg-text (- (plot-left) 12) (+ line-y 6) label key :size 17 :weight 700 :anchor "end"))

(defun budget-line (x budget top)
  "A dashed vertical line where the stage passes, at BUDGET scored observations."
  (format nil "<line x1='~d' y1='~d' x2='~d' y2='~d' stroke='~a' stroke-width='3' stroke-dasharray='6 6' data-role='budget'/>~a"
          (funcall x budget) (+ top 44) (funcall x budget) (+ top 224) (color :accept)
          (svg-text (funcall x budget) (+ top 250) "Stage Passes" :accept :size 17 :weight 600
                                                                          :anchor "end")))

(defun budget-note (budget top)
  "Where the stage passes, when that is past the chart's right edge"
  (svg-text (plot-right) (+ top 250) (format nil "Stage Passes at ~:d Observations" budget) :muted
            :size 17 :anchor "end"))

(defun walk-line (x y points)
  (format nil "<polyline fill='none' stroke='~a' stroke-width='3.5' stroke-linejoin='round' stroke-linecap='round' data-role='walk' points='~{~a~^ ~}'/>"
          (color :ink)
          (mapcar (lambda (point) (format nil "~d,~d" (funcall x (car point)) (funcall y (cdr point))))
                  points)))

(defun walk-end (x y points)
  "A dot on the newest point, so the eye finds the walk's head"
  (let ((newest (first (last points))))
    (if newest
        (format nil "<circle cx='~d' cy='~d' r='7' fill='~a'/>"
                (funcall x (car newest)) (funcall y (cdr newest)) (color :ink))
        "")))

(defun top-arrow (x points sprt top)
  "An arrow at the top edge when the newest point is past the top of the scale."
  (let ((newest (first (last points))))
    (if (and newest (> (cdr newest) (+ (getf sprt :upper) 1)))
        (format nil "<polygon fill='~a' data-role='arrow' points='~d,~d ~d,~d ~d,~d'/>"
                (color :reject) (- (funcall x (car newest)) 10) (+ top 54)
                (funcall x (car newest)) (+ top 38) (+ (funcall x (car newest)) 10) (+ top 54))
        "")))

;;; ---------------------------------------------------------------------
;;; SVG helpers

(defun svg (width height parts)
  (format nil "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 ~d ~d' preserveAspectRatio='xMidYMin meet'>~{~a~}</svg>"
          width height parts))

(defun svg-rect (x y width height key &key (radius 6))
  (format nil "<rect x='~d' y='~d' width='~d' height='~d' rx='~d' fill='~a'/>"
          x y width height radius (color key)))

(defun svg-line (x1 y1 x2 y2 width key)
  (format nil "<line x1='~d' y1='~d' x2='~d' y2='~d' stroke='~a' stroke-width='~d' data-role='~(~a~)'/>"
          x1 y1 x2 y2 (color key) width key))

(defun svg-text (x y text key &key (size 20) (weight 400) (anchor "start"))
  (format nil "<text x='~d' y='~d' font-size='~d' font-weight='~d' text-anchor='~a' fill='~a'>~a</text>"
          x y size weight anchor (color key) (html-escape text)))

;;; ---------------------------------------------------------------------
;;; Replay row

(defun render-replay (previous next)
  (if (same-input-p (lambda (s) (getf s :replay)) previous next)
      :unchanged
      (replay-js (getf next :replay))))

(defun replay-js (replay)
  (if replay
      (concatenate 'string
                   (set-hidden "replay" nil)
                   (set-hidden "controls" t)
                   (set-text "replay-label" (format nil "Replay of a rehearsal recorded ~a"
                                                    (getf replay :started)))
                   (set-property "scrub" "max" (princ-to-string (1- (getf replay :frames))))
                   (set-property "scrub" "value" (princ-to-string (getf replay :index))))
      (concatenate 'string (set-hidden "replay" t) (set-hidden "controls" nil))))

;;; ---------------------------------------------------------------------
;;; Act 3: the audit log's chain

(defun chain-check-js (label result reconstruction story)
  "Switch the page to act 3: RESULT's verdict, RECONSTRUCTION's line, and STORY, a plist
from log-story, as what the log recorded"
  (concatenate 'string
               (set-mode "chain")
               (set-body-data "chain" "verify")
               (chain-header-js label result)
               (set-html "chain-verdict" (concatenate 'string
                                                      (verdict-html result reconstruction)
                                                      (chain-note-html)))
               (set-html "chain-record" (record-html story))))

(defun tamper-check-js (label result tamper)
  "Switch the page to act 3's tamper check: RESULT's verdict and TAMPER, a plist from
tamper-story, as the broken link. What the log recorded stays, faded"
  (concatenate 'string
               (set-mode "chain")
               (set-body-data "chain" "tamper")
               (chain-header-js label result)
               (set-html "chain-verdict" (concatenate 'string
                                                      (verdict-html result "Reconstruction runs only on the original log")
                                                      (link-html tamper)))))

(defun chain-header-js (label result)
  "The header for act 3: its title, LABEL under the headline, and no stepper or buttons"
  (concatenate 'string
               (story-js 3)
               (set-text "state" (if (getf result :ok) "Every entry checks out" "Tampering detected"))
               (set-text "detail" label)
               (set-body-data "tone" (if (getf result :ok) "good" "bad"))
               (set-body-data "focus" "")
               (set-html "stepper" "")
               (set-disabled "next" t)
               (set-disabled "release" t)))

(defun verdict-html (result reconstruction)
  (format nil "<div class='verdict'><span class='seal ~a'>~a</span><div><div class='verdict-title'>~a</div><div class='verdict-sub'>~a</div></div></div>"
          (if (getf result :ok) "good" "bad")
          (if (getf result :ok) "&#10003;" "&#10005;")
          (html-escape (chain-detail-text result))
          (html-escape reconstruction)))

(defun chain-note-html ()
  "<p class='note'>Each entry stores the SHA-256 of the line before it. Verifying recomputes every link, and rebuilding replays every entry.</p>")

(defun record-html (story)
  (format nil "<h2>What the Log Recorded</h2><p class='sub'>Milestones from both runs, out of ~:d entries</p><div class='acts'>~{~a~}</div>~a"
          (getf story :entries)
          (loop for act in (getf story :acts)
                for number from 1
                collect (act-log-html number act))
          (routine-html (getf story :routine))))

(defun act-log-html (number milestones)
  (format nil "<div class='act-log'><h3>~a</h3><table class='log'>~{~a~}</table></div>"
          (or (nth (1- number) *chapters*) (format nil "Session ~d" number))
          (mapcar #'milestone-row-html milestones)))

(defun milestone-row-html (milestone)
  (format nil "<tr><td class='seq'>~:d</td><td class='time'>~a</td><td class='event'>~(~a~)</td><td class='detail'>~a</td><td class='hash'>~a</td></tr>"
          (getf milestone :seq) (getf milestone :time) (getf milestone :event)
          (html-escape (getf milestone :detail)) (getf milestone :hash)))

(defun routine-html (routine)
  (format nil "<div class='routine'><span>Also in the Log</span>~{~a~}</div>"
          (mapcar (lambda (pair)
                    (format nil "<span class='count'><b>~:d</b> ~(~a~)</span>" (cdr pair) (car pair)))
                  routine)))

(defun link-html (tamper)
  "Entry SEQ as edited, its new hash, and the next entry still holding the old one"
  (format nil "<div class='link'>~a<div class='link-break'>&#10005; Link Broken</div>~a</div>"
          (edited-entry-html tamper) (next-entry-html tamper)))

(defun edited-entry-html (tamper)
  (destructuring-bind (&key seq event before after old-hash new-hash &allow-other-keys) tamper
    (format nil "<div class='entry'><div class='entry-head'>Entry ~:d <span>~(~a~)</span></div><code class='excerpt'>…~a<del>~a</del><ins>~a</ins>~a…</code><div class='hashline'>Its hash was <code>~a…</code>, now <code class='bad'>~a…</code></div></div>"
            seq event
            (html-escape (getf before :prefix)) (html-escape (getf before :char))
            (html-escape (getf after :char)) (html-escape (getf before :suffix))
            (subseq old-hash 0 16) (subseq new-hash 0 16))))

(defun next-entry-html (tamper)
  (destructuring-bind (&key next-seq next-prev-hash &allow-other-keys) tamper
    (format nil "<div class='entry'><div class='entry-head'>Entry ~:d</div><div class='hashline'>Still links to <code>~a…</code>, the hash entry ~:d had before the edit. Verifying stops here.</div></div>"
            next-seq (subseq next-prev-hash 0 16) (getf tamper :seq))))

(defun chain-detail-text (result)
  "One line saying what RESULT, a plist from chain-result, found"
  (destructuring-bind (&key reason entries break-seq first-bad-seq &allow-other-keys) result
    (ecase reason
      (:intact
       (format nil "Hash chain intact over ~:d entries" entries))
      (:hash-mismatch
       (format nil "Chain breaks at seq ~d: entry ~d was changed (~:d entries in the file)"
               break-seq first-bad-seq entries))
      (:unreadable
       (format nil "Entry ~d does not read (~:d entries in the file)" break-seq entries))
      (:torn-tail
       (format nil "The last entry, ~d, was cut off mid-write (~:d entries in the file)"
               break-seq entries))
      (:unanchored
       (format nil "Chain intact over ~:d entries, but no checkpoint says none are missing"
               entries))
      (:truncated
       (format nil "Chain intact over ~:d entries, but the checkpoint names an entry that is gone"
               entries))
      (:unreadable-checkpoint
       (format nil "Chain intact over ~:d entries, but its checkpoint does not read" entries)))))
