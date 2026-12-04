;;;; render.lisp: pure renderers from snapshots to JavaScript strings for the page.

(in-package #:splice-orders/demo)

(defparameter *chapters*
  '("A Clean Patch Promotes" "A Faulty Patch Rolls Back" "The Audit Trail")
  "The demo's three parts, in order, as the bar across the top of the page names them")

(defparameter *palette*
  '(:bg "#f2f1ec" :card "#ffffff" :line "#e2e0d8"
    :ink "#16181d" :muted "#5d616a" :faint "#b8bbc2"
    :old "#9ba1aa" :new "#1d5bd6"
    :reject "#c8352a" :accept "#1a7d44" :hold "#a95f0b")
  "Every color the page uses, by role. Injected into the page CSS as --role.")

(defvar *pricing-example*)              ; bound under "Opening", once PRICE-BOTH-WAYS exists

(defparameter *odds-cap* 1000000
  "Odds past this show as more than it: past a million to one the digits stop meaning anything")

(defun color (key)
  "A CSS reference to palette entry KEY."
  (format nil "var(--~(~a~))" key))

;;; ---------------------------------------------------------------------
;;; Page skeleton

(defun page-css ()
  (format nil ":root{~{--~(~a~):~a;~}}~a~a~a~a~a~a" *palette*
          (base-css) (header-css) (card-css) (tile-css) (panel-css) (chain-css)))

(defun base-css ()
  ":root{--sans:-apple-system,BlinkMacSystemFont,'SF Pro Text','Segoe UI','Helvetica Neue',Arial,sans-serif;
--mono:'SF Mono',ui-monospace,Menlo,Consolas,monospace}
html{font-size:clamp(15px,1.2vw,26px)}
body{margin:0;background:var(--bg);color:var(--ink);font-family:var(--sans);line-height:1.35;
font-variant-numeric:tabular-nums;-webkit-font-smoothing:antialiased}
[hidden]{display:none!important}
.app{display:flex;flex-direction:column;height:100vh}
button{font:inherit;font-size:1.05rem;font-weight:700;border-radius:.6rem;padding:.7rem 1.4rem;cursor:pointer;
border:1px solid var(--ink);background:var(--ink);color:var(--card)}
button.hold{background:var(--hold);border-color:var(--hold)}
button.quiet{background:var(--card);color:var(--ink);border-color:var(--line)}
button:disabled{background:var(--card);border-color:var(--line);color:var(--faint);cursor:default}
#next{display:none}
")

(defun header-css ()
  ".top{display:grid;grid-template-columns:minmax(0,1fr) auto auto;align-items:center;gap:2.5rem;
padding:1rem 1.75rem;background:var(--card);border-bottom:1px solid var(--line)}
.story{display:flex;list-style:none;margin:0;padding:0 1.75rem;background:var(--card);border-bottom:1px solid var(--line)}
.chapter{flex:1;display:flex;align-items:center;gap:.65rem;padding:.65rem 0 .55rem;margin-bottom:-1px;
border-bottom:3px solid transparent;font-size:.95rem;font-weight:600;color:var(--muted)}
.chapter+.chapter{padding-left:1.25rem}
.num{flex:none;width:1.5rem;height:1.5rem;border-radius:50%;border:2px solid var(--line);box-sizing:border-box;
display:grid;place-items:center;font-size:.78rem;font-weight:700}
.chapter.now{color:var(--ink);border-bottom-color:var(--ink)}
.chapter.now .num{border-color:var(--ink)}
.chapter.past .num{background:var(--muted);border-color:var(--muted);color:var(--card);font-size:0}
.chapter.past .num::after{content:'\\2713';font-size:.8rem}
.headline{font-size:2.6rem;font-weight:800;letter-spacing:-.02em;line-height:1.1}
.detail{font-size:1.15rem;color:var(--muted);margin-top:.3rem;min-height:1.4em}
body[data-tone=hold] .headline{color:var(--hold)}
body[data-tone=good] .headline{color:var(--accept)}
body[data-tone=bad] .headline{color:var(--reject)}
.stepper{display:flex;align-items:center;list-style:none;margin:0;padding:0}
.step{display:flex;align-items:center;gap:.5rem;font-size:1.05rem;font-weight:700;color:var(--faint)}
.step+.step::before{content:'';width:1.6rem;height:2px;background:var(--line);margin:0 .55rem}
.mark{width:1.55rem;height:1.55rem;border-radius:50%;border:2px solid var(--line);box-sizing:border-box;
display:grid;place-items:center;font-size:.8rem;color:var(--card);background:var(--card)}
.step.done{color:var(--ink)}.step.done .mark{background:var(--ink);border-color:var(--ink)}
.step.done+.step::before{background:var(--ink)}
.step.current{color:var(--ink)}
.step.current .mark{border-color:var(--ink);box-shadow:0 0 0 .3rem color-mix(in srgb,var(--ink) 12%,transparent)}
.step.current .mark::after{content:'';width:.55rem;height:.55rem;border-radius:50%;background:var(--ink)}
.step.failed{color:var(--reject)}.step.failed .mark{background:var(--reject);border-color:var(--reject)}
.actions{display:flex;align-items:center;gap:.75rem}
#controls{display:flex;gap:.75rem}
.faults{font-size:.9rem;font-weight:600;color:var(--card);background:var(--reject);padding:.35rem .8rem;border-radius:999px}
.replay{display:flex;gap:1.5rem;align-items:center;padding:.7rem 1.75rem;background:var(--card);
border-bottom:1px solid var(--line);color:var(--muted)}
.replay input{flex:1;accent-color:var(--ink)}
")

(defun card-css ()
  ".card{background:var(--card);border:1px solid var(--line);border-radius:14px;padding:1rem 1.35rem;
display:flex;flex-direction:column;min-width:0;min-height:0;transition:box-shadow .3s ease}
.card h2{margin:0 0 .6rem;font-size:1rem;font-weight:700;color:var(--muted)}
body[data-catch=playing] #stepper{visibility:hidden}
body[data-catch=playing] .panels>.card:not(#card-verdict){display:none}
body[data-catch=playing] #card-verdict{grid-row:1/-1;justify-content:center;padding:2.5rem 3rem}
body[data-catch=playing] .tiles{grid-auto-flow:row;grid-template-columns:1fr 1fr;gap:3rem 4rem}
body[data-catch=playing] .tile+.tile{padding-left:0;border-left:0}
body[data-catch=playing] .tile-label{font-size:1.3rem}
body[data-catch=playing] .tile-big{font-size:min(5.5rem,17cqi)}
body[data-catch=playing] .tile-sub{font-size:1.2rem}
body:not([data-status]) .panels>.card:not(#card-verdict),body[data-status=idle] .panels>.card:not(#card-verdict){display:none}
body[data-focus~=field] #card-field,body[data-focus~=lanes] #card-lanes{border-color:var(--ink);
box-shadow:0 0 0 2px var(--ink)}
")

(defun tile-css ()
  ".tiles{display:grid;grid-auto-flow:column;grid-auto-columns:minmax(0,1fr);gap:1.75rem}
.tile{display:flex;flex-direction:column;min-width:0;container-type:inline-size}
.tile-big .long{font-size:min(1em,11.5cqi)}
.tile+.tile{padding-left:1.75rem;border-left:1px solid var(--line)}
.tile-label{font-size:1rem;font-weight:700;color:var(--muted)}
.tile-big{font-size:2.9rem;font-weight:800;letter-spacing:-.02em;line-height:1.1;margin:.2rem 0 .25rem;white-space:nowrap}
.tile-big small{font-size:1rem;font-weight:700;color:var(--muted);letter-spacing:0;margin:0 .7rem 0 .3rem}
.tile-sub{font-size:1rem;color:var(--muted)}
.tile.good .tile-big{color:var(--accept)}.tile.bad .tile-big{color:var(--reject)}
.meter{height:.55rem;border-radius:999px;background:var(--line);overflow:hidden;margin-top:.6rem}
.meter span{display:block;height:100%;background:var(--ink);border-radius:999px}
.tile.good .meter span{background:var(--accept)}.tile.bad .meter span{background:var(--reject)}
")

(defun panel-css ()
  ".panels{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));grid-template-rows:auto minmax(0,1fr);
grid-template-areas:'verdict verdict verdict' 'split field lanes';gap:1.1rem;padding:1.1rem 1.75rem 1.5rem;flex:1;min-height:0}
#card-verdict{grid-area:verdict;padding:1.3rem 1.6rem}#card-split{grid-area:split}
#card-field{grid-area:field}#card-lanes{grid-area:lanes}
body[data-status=promoted] .panels,body[data-status=rolled-back] .panels{grid-template-columns:repeat(2,minmax(0,1fr));
grid-template-areas:'verdict verdict' 'split field'}
body[data-status=promoted] #card-lanes,body[data-status=rolled-back] #card-lanes{display:none}
.split-label{font-size:1.6rem;font-weight:800;letter-spacing:-.01em}.split-label.bad{color:var(--reject)}
.bar{height:1rem;border-radius:999px;background:color-mix(in srgb,var(--old) 30%,var(--card));overflow:hidden;margin:.7rem 0 1rem}
.bar-new{display:block;height:100%;background:var(--new);border-radius:999px;transition:width .5s ease}
.bar.foreign{background:repeating-linear-gradient(45deg,var(--reject) 0 6px,var(--card) 6px 12px)}
.fns{display:flex;flex-wrap:wrap;gap:.45rem}
.fn{font-family:var(--mono);font-size:.95rem;padding:.25rem .65rem;border-radius:.4rem;border:1.5px solid var(--line)}
.fn.split{border-color:var(--new)}.fn.new{background:var(--new);border-color:var(--new);color:var(--card)}
.fn.old{color:var(--reject);border-color:var(--reject);text-decoration:line-through}
.fn.foreign{color:var(--reject);border-color:var(--reject);border-style:dashed}
.key{display:inline-block;width:.75rem;height:.75rem;border-radius:3px;margin-right:.4rem;vertical-align:-.05rem}
.key.old{background:color-mix(in srgb,var(--old) 30%,var(--card))}.key.new{background:var(--new)}
.legend{display:flex;gap:1.25rem;font-size:.95rem;color:var(--muted);margin-top:auto;padding-top:.8rem}
.big{font-size:2.9rem;font-weight:800;letter-spacing:-.02em;line-height:1.1}
.big small{font-size:1.1rem;font-weight:700;color:var(--muted);letter-spacing:0;margin-left:.4rem}
.say{font-size:1.05rem;margin-top:.3rem}.note-line{font-size:1rem;color:var(--muted);margin-top:auto;padding-top:.8rem}
.reversal{display:grid;grid-template-columns:auto 1fr;gap:.35rem 1rem;align-items:baseline}
.reversal b{font-size:2rem;font-weight:800;text-align:right}.reversal span{font-size:1rem}
.reversal .zero{color:var(--muted)}
.verified{font-size:1.05rem;font-weight:700;color:var(--accept);margin-top:auto;padding-top:.8rem}
.verified.bad{color:var(--reject)}
#lanes{display:flex;flex-wrap:wrap;gap:.55rem}
.lane{display:inline-flex;align-items:center;gap:.5rem;padding:.35rem .4rem .35rem .75rem;
border:1px solid var(--line);border-radius:999px}
.lane:not(:has(.chip)){padding-right:.75rem}
body[data-tone=hold] .lane:has(.chip.old){border-color:var(--hold);border-width:2px;
background:color-mix(in srgb,var(--hold) 8%,var(--card))}
body[data-tone=hold] .lane:has(.chip.old) .chip.old{border-color:var(--hold)}
.thread{font-family:var(--mono);font-size:.95rem;color:var(--ink)}
.chip{font-size:.9rem;font-weight:700;padding:.15rem .65rem;border-radius:999px}
.chip.old{color:var(--ink);border:1.5px solid var(--old)}
.chip.new{color:var(--card);background:var(--new);border:1.5px solid var(--new)}
.banner{display:none;margin:1.5rem 1.75rem;font-size:1.4rem;font-weight:600}
.chain{display:none;flex-direction:column;gap:1.1rem;padding:1.1rem 1.75rem 1.5rem;flex:1;min-height:0}
body[data-mode=chain] .panels,body[data-mode=banner] .panels,body[data-mode=chain] .replay{display:none!important}
body[data-mode=chain] .chain,body[data-mode=banner] .banner{display:flex}
body[data-mode=chain] #controls{visibility:hidden}
")

(defun chain-css ()
  "#chain-verdict{flex:none}
#chain-record{flex:1;min-height:0;display:flex;flex-direction:column}
#chain-record h2{margin:0;font-size:1.2rem;color:var(--ink)}
#chain-record .sub{margin:.15rem 0 .9rem;font-size:.95rem;color:var(--muted)}
#chain-record:empty{display:none}
body[data-chain=tamper] #chain-record{opacity:.32}
.verdict{display:flex;align-items:center;gap:1.1rem}
.seal{flex:none;width:2.6rem;height:2.6rem;border-radius:50%;display:grid;place-items:center;
font-size:1.3rem;font-weight:700;color:var(--card)}
.seal.good{background:var(--accept)}.seal.bad{background:var(--reject)}
.verdict-title{font-size:1.5rem;font-weight:800}.verdict-sub{color:var(--muted);margin-top:.1rem}
#chain-verdict{flex-direction:row;align-items:center;gap:2rem}
.note{margin:0 0 0 auto;max-width:30rem;padding-left:1.5rem;border-left:1px solid var(--line);font-size:.95rem;color:var(--muted)}
body[data-chain=tamper] #chain-verdict{flex-direction:column;align-items:stretch;gap:0}
body[data-chain=tamper] .note{display:none}
.acts{display:grid;grid-template-columns:1fr 1fr;gap:2rem;min-height:0;overflow:hidden}
.act-log h3{margin:0 0 .4rem;font-size:.95rem;font-weight:700;color:var(--ink)}
table.log{width:100%;border-collapse:collapse;font-size:.86rem}
.log td{padding:.2rem .7rem .2rem 0;border-top:1px solid var(--line);white-space:nowrap;vertical-align:baseline}
.log .seq{text-align:right;color:var(--muted);width:4.5rem}
.log .time{font-family:var(--mono);color:var(--muted);width:5.5rem}
.log .event{font-family:var(--mono);font-weight:600}
.log .detail{color:var(--muted);width:100%;font-size:inherit;margin:0;min-height:0}
.log .hash{font-family:var(--mono);color:var(--muted);text-align:right}
.routine{display:flex;flex-wrap:wrap;align-items:baseline;gap:.5rem 1.4rem;margin-top:auto;padding-top:.9rem;
border-top:1px solid var(--line);font-size:.95rem;color:var(--muted)}
.count b{color:var(--ink)}.count.lead{color:var(--ink);font-weight:600}
.link{display:flex;align-items:stretch;gap:1rem;margin-top:1.1rem;padding-top:1.1rem;border-top:1px solid var(--line)}
.entry{flex:1;min-width:0;border:1px solid var(--line);border-radius:10px;padding:.9rem 1rem}
.entry-head{font-weight:700;margin-bottom:.5rem}.entry-head span{font-family:var(--mono);font-weight:500;color:var(--muted);margin-left:.4rem}
.swap{display:flex;align-items:baseline;gap:.8rem;margin:.2rem 0 .7rem;font-family:var(--mono)}
.swap code{font-size:1.2rem;font-weight:600}
.swap .was,.swap .now{font-size:2.6rem;font-weight:800;line-height:1}
.swap .was{color:var(--muted);text-decoration:line-through}.swap .now{color:var(--reject)}
.swap .arrow{font-size:1.6rem;color:var(--muted)}
.excerpt{display:block;font-family:var(--mono);font-size:.9rem;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;
background:var(--bg);border-radius:6px;padding:.5rem .6rem;margin-bottom:.6rem}
.excerpt del{color:var(--muted)}
.excerpt ins{text-decoration:none;font-weight:700;color:var(--card);background:var(--reject);border-radius:3px;padding:0 .15rem}
.hashline{font-size:1rem;color:var(--muted)}.hashline code{font-family:var(--mono);color:var(--ink)}
.hashline code.bad{color:var(--reject);font-weight:600}
.link-break{align-self:center;font-weight:800;font-size:1.1rem;color:var(--reject);white-space:nowrap}
")

(defun page-html ()
  "The page skeleton, showing the opening: the patch the demo runs. Frames fill it in;
nothing in it depends on a snapshot."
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
  "The header. Next is never shown: the presenter presses Space, which clicks it. Release
shows only while promotion waits for a task"
  (format nil "<header class='top'><div>
<div class='headline' id='state'>~a</div><div class='detail' id='detail'>~a</div></div>
<ol class='stepper' id='stepper'></ol>
<div class='actions'><span id='faults' class='faults' hidden></span><span id='controls'>
<button id='release' class='hold' disabled hidden onclick='this.disabled=true'>Release</button>
<button id='next' disabled onclick='this.disabled=true'>Next</button></span>
<button id='back' hidden></button><button id='forward' hidden></button></div></header>"
          (html-escape (idle-headline)) (html-escape (idle-detail))))

(defun replay-html ()
  "<div class='replay' id='replay' hidden><span id='replay-label'></span>
<input id='scrub' type='range' min='0' max='0' value='0'>
<button id='pause' class='quiet'>Pause</button><button id='play' class='quiet'>Play</button></div>
<div class='banner card' id='banner'></div>")

(defun panels-html ()
  (format nil "<main class='panels'>
<section class='card' id='card-verdict'><div id='verdict'>~a</div></section>
<section class='card' id='card-split'><h2>Traffic Split</h2><div id='split'></div>
<div class='legend'><span><span class='key old'></span>Old Code</span><span><span class='key new'></span>New Code</span></div></section>
<section class='card' id='card-field'><h2>Orders in Memory</h2><div id='field'></div></section>
<section class='card' id='card-lanes'><h2>Tasks in Flight</h2><div id='lanes'></div></section></main>"
          (tiles-html (opening-tiles))))

(defun chain-html ()
  "<div class='chain'><section class='card' id='chain-verdict'></section>
<section class='card' id='chain-record'></section></div>")

(defun page-script ()
  "Page-side keys, and the catch replay. Space is Next while Next is enabled and a step
forward otherwise; the arrow keys step through a deck. spliceCatch plays a rollback's
frames once per KEY: a later call with the same key only replaces the final frame"
  "(function(){
function click(id){document.getElementById(id).click();}
function show(f){document.getElementById('verdict').innerHTML=f[1];
 document.getElementById('state').textContent=f[2];
 document.getElementById('detail').textContent=f[3];document.body.dataset.tone=f[4];}
window.spliceCatchStop=function(){var s=window.spliceCatchState;
 if(s){clearTimeout(s.timer);}window.spliceCatchState=null;delete document.body.dataset.catch;};
window.spliceCatch=function(key,frames,fin){var s=window.spliceCatchState;
 if(s&&s.key===key){s.fin=fin;show(s.done?fin:s.frames[s.at]);return;}
 spliceCatchStop();
 s=window.spliceCatchState={key:key,frames:frames,fin:fin,at:0,done:false,timer:null};
 document.body.dataset.catch='playing';
 function step(){if(s!==window.spliceCatchState){return;}
  if(s.at>=s.frames.length){s.done=true;document.body.dataset.catch='done';show(s.fin);return;}
  show(s.frames[s.at]);s.timer=setTimeout(function(){s.at++;step();},s.frames[s.at][0]);}
 step();};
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
                    (render-verdict previous next)
                    (render-split previous next)
                    (render-field previous next)
                    (render-lanes previous next)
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

(defun idle-headline ()
  "Splice")

(defun idle-detail ()
  "Canary deploys inside one running Lisp image")

(defun headline (snapshot)
  "The big line for SNAPSHOT"
  (let ((set (getf snapshot :set)))
    (ecase (status-of snapshot)
      (:idle (idle-headline))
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
    (:idle (idle-detail))
    (:paused (format nil "Next, ~d% of tasks go to the new code"
                     (stage-fraction (getf snapshot :set) (getf snapshot :paused-at))))
    (:canary "Old and new code run side by side; the test compares them task by task")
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
  "The one card the story points at, or empty when the verdict strip carries the beat"
  (ecase (status-of snapshot)
    ((:idle :paused :canary :promoting :promoted :rolling-back :frozen :other) "")
    (:draining "lanes")
    (:rolled-back "field")))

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
      (let ((draining (draining-p (getf next :set))))
        (concatenate 'string
                     (status-js next)
                     (set-html "stepper" (stepper-html next))
                     (set-text "faults" (faults-text (getf next :faults)))
                     (set-hidden "faults" (null (getf next :faults)))
                     (set-disabled "next" (not (next-enabled-p next)))
                     (set-disabled "release" (not draining))
                     (set-hidden "release" (not draining))))))

(defun status-js (snapshot)
  (concatenate 'string
               (story-js (session-act snapshot))
               (set-text "state" (headline snapshot))
               (set-text "detail" (detail snapshot))
               (set-body-data "tone" (tone (status-of snapshot)))
               (set-body-data "status" (string-downcase (status-of snapshot)))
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
;;; Numbers as text

(defun odds-text (log-odds)
  "LOG-ODDS as plain odds that new code is worse: \"600 : 1\" above zero, \"1 : 40\" below"
  (let ((cap (log (float *odds-cap* 1d0)))
        (log-odds (float log-odds 1d0)))
    (cond ((>= log-odds cap) (format nil "> ~:d : 1" *odds-cap*))
          ((<= log-odds (- cap)) (format nil "1 : > ~:d" *odds-cap*))
          ((>= log-odds 0) (format nil "~:d : 1" (round (exp log-odds))))
          (t (format nil "1 : ~:d" (round (exp (- log-odds))))))))

(defun meter-share (value whole)
  "VALUE as a share of WHOLE from 0 to 1"
  (if (plusp whole)
      (max 0 (min 1 (/ value whole)))
      0))

(defun pair-html (new old)
  "Two counts side by side, labeled new and old, sized to fit their tile"
  (format nil "<span class='pair~:[~; long~]'>~:d<small>new</small>~:d<small>old</small></span>"
          (> (length (format nil "~:d~:d" new old)) 4) new old))

(defun duration-text (ms)
  "MS as milliseconds, or as microseconds below one millisecond. The unit never wraps
away from its number"
  (if (< ms 1)
      (format nil "~d~cµs" (round (* 1000 ms)) #\No-break_space)
      (format nil "~,1f~cms" ms #\No-break_space)))

(defun percent-text (share)
  (format nil "~,1f%" (* 100 share)))

(defun fit-html (text)
  "TEXT for a tile's big line, shrunk to fit its tile when it runs long"
  (format nil "<span~:[~; class='long'~]>~a</span>" (> (length text) 8) (html-escape text)))

;;; ---------------------------------------------------------------------
;;; Opening: the patch, before act 1

(defun price-both-ways (count cents)
  "COUNT items at CENTS each: the float the original PRICE-ORDER stores for them, and the
exact total in cents the patch's integer arithmetic stores. A plist (:count :cents :old :new)"
  (let ((order (make-instance 'orders:order :item-count count :unit-price (/ cents 100.0))))
    (list :count count
          :cents cents
          :old (funcall (getf orders::*pristine-fns* 'orders::price-order) order)
          :new (* count cents))))

(defvar *pricing-example* (price-both-ways 9 1299)
  "One order priced both ways, for the opening: the old code's float shows its error")

(defun dollars-text (cents)
  (multiple-value-bind (dollars rest) (floor cents 100)
    (format nil "$~d.~2,'0d" dollars rest)))

(defun opening-tiles ()
  "What the strip shows before act 1: what the patch changes, and how it ships"
  (destructuring-bind (&key count cents old new) *pricing-example*
    (list (tile "Old Code Stores" (fit-html (princ-to-string old))
                (format nil "for ~d × ~a, in float dollars" count (dollars-text cents))
                :tone :bad)
          (tile "New Code Stores" (format nil "~:d<small>cents</small>" new)
                (format nil "exactly ~a, as an integer" (dollars-text new))
                :tone :good)
          (tile "Swapped Live" "3 Functions" "plus a method and the order class, in one running image")
          (tile "The Ramp" (fit-html "5 → 25 → 100%") "then promote, unless the test finds harm first"))))

;;; ---------------------------------------------------------------------
;;; Verdict strip: the numbers that decide the beat
;;; A tile is a plist: :label :big (HTML) :sub, then :tone (:neutral :good :bad) and
;;; :meter (a share from 0 to 1, or :none).

(defun tile (label big sub &key (tone :neutral) (meter :none))
  (list :label label :big big :sub sub :tone tone :meter meter))

(defun tile-html (tile)
  (destructuring-bind (&key label big sub (tone :neutral) (meter :none)) tile
    (format nil "<div class='tile ~(~a~)'><div class='tile-label'>~a</div><div class='tile-big'>~a</div><div class='tile-sub'>~a</div>~a</div>"
            tone (html-escape label) big (html-escape sub) (meter-html meter))))

(defun meter-html (meter)
  (if (eq meter :none)
      ""
      (format nil "<div class='meter'><span style='width:~d%'></span></div>" (round (* 100 meter)))))

(defun tiles-html (tiles)
  (format nil "<div class='tiles'>~{~a~}</div>" (mapcar #'tile-html tiles)))

(defun verdict-input (snapshot)
  (list (status-of snapshot)
        (getf snapshot :stage)
        (getf snapshot :passed)
        (getf snapshot :rollback)
        (getf snapshot :anomaly)
        (getf (getf snapshot :sprt) :first-ms)))

(defun render-verdict (previous next)
  "The strip for NEXT. A rollback a test decided plays its catch first, when the walk
holds it"
  (cond ((same-input-p #'verdict-input previous next) :unchanged)
        ((catch-replay-p next) (catch-js next))
        (t (concatenate 'string
                        "window.spliceCatchStop&&spliceCatchStop();"
                        (set-html "verdict" (tiles-html (strip-tiles next)))))))

(defun strip-tiles (snapshot)
  "The tiles for SNAPSHOT's beat"
  (let ((stage (getf snapshot :stage))
        (anomaly (getf snapshot :anomaly)))
    (ecase (status-of snapshot)
      (:idle (opening-tiles))
      (:paused (hold-tiles snapshot))
      ((:canary :draining :promoting :frozen :other) (live-tiles stage anomaly))
      (:promoted (promoted-tiles (append (getf snapshot :passed) (list stage))))
      ((:rolling-back :rolled-back) (rollback-tiles stage (getf snapshot :rollback) anomaly)))))

(defun hold-tiles (snapshot)
  "At a hold: the stage that just passed, or before the first stage what it will do"
  (let ((passed (getf snapshot :passed)))
    (if passed
        (passed-tiles (first (last passed)))
        (upcoming-tiles (getf snapshot :stage)))))

(defun upcoming-tiles (stage)
  (if (eq stage :none)
      (opening-tiles)
      (list (tile "Next Stage" (format nil "~d%" (getf stage :fraction)) "of tasks go to the new code")
            (tile "Passes After" (format nil "~:d" (getf stage :budget))
                  "tasks on new code with no harm found")
            (tile "Rolls Back At" (html-escape (odds-text (getf (getf stage :errors) :log-reject)))
                  "odds that the new code is worse"))))

(defun live-tiles (stage anomaly)
  (if (eq stage :none)
      (opening-tiles)
      (list (progress-tile stage)
            (errors-tile (getf stage :errors) anomaly)
            (latency-tile (getf stage :latency))
            (verdict-tile (featured-test stage)))))

(defun passed-tiles (stage)
  (list (tile (format nil "~d% Stage Passed" (getf stage :fraction))
              (format nil "~:d" (getf stage :scored))
              "tasks on new code, no harm found"
              :tone :good :meter 1)
        (errors-tile (getf stage :errors) :none)
        (latency-tile (getf stage :latency))
        (verdict-tile (featured-test stage))))

(defun progress-tile (stage)
  (tile (format nil "~d% Stage" (getf stage :fraction))
        (format nil "~:d" (getf stage :scored))
        (format nil "of ~:d tasks on new code; then it passes" (getf stage :budget))
        :meter (meter-share (getf stage :scored) (getf stage :budget))))

(defun anomaly-text (anomaly fallback)
  "ANOMALY's newest error text, quoted, or FALLBACK when there is no anomaly"
  (if (eq anomaly :none)
      fallback
      (format nil "New code's error: “~a”" (getf anomaly :cause))))

(defun errors-tile (test anomaly)
  "TEST, the error test's plist, as failed tasks per code path. ANOMALY, :none or the
session's anomalies, names what failed"
  (ecase (getf test :kind)
    (:two-sample (tile "Errors" (pair-html (getf test :hits) (getf test :misses))
                       (anomaly-text anomaly "failed tasks on each code path")))
    (:one-sample (tile "Errors" (format nil "~:d" (getf test :hits))
                       (format nil "in ~:d tasks on new code; old code's rate ~a"
                               (+ (getf test :hits) (getf test :misses))
                               (percent-text (getf test :null-share)))))))

(defun latency-tile (latency)
  "LATENCY, the latency test's plist or :unscored or :untested, as slow tasks per path"
  (if (consp latency)
      (tile "Slow Tasks" (pair-html (getf latency :hits) (getf latency :misses))
            (format nil "slower than old code's p95 of ~a" (duration-text (getf latency :threshold-ms))))
      (ecase latency
        (:unscored (tile "Slow Tasks" "—" "measuring old code's latency first"))
        (:untested (tile "Slow Tasks" "—" "no test at 100%: no old code left to compare")))))

(defun scored-tests (stage)
  "STAGE's tests that have a plist: the error test, and the latency test once it scores"
  (let ((latency (getf stage :latency)))
    (if (consp latency)
        (list (getf stage :errors) latency)
        (list (getf stage :errors)))))

(defun strongest-test (stage)
  "STAGE's test with the most evidence of harm"
  (reduce (lambda (a b) (if (>= (getf a :log-odds) (getf b :log-odds)) a b))
          (scored-tests stage)))

;;; ---------------------------------------------------------------------
;;; Verdicts: worse, no difference, or better
;;; A test is :worse past its roll-back line. It is :better when the odds that new code
;;; is worse fall past the same line the other way and new code's share of the events
;;; is below its share of the tasks. Anything in between is :no-difference.

(defun event-share (test)
  "New code's share of TEST's events: hits over hits and misses, or 0 with none"
  (let ((events (+ (getf test :hits) (getf test :misses))))
    (if (zerop events) 0 (/ (getf test :hits) events))))

(defun test-verdict (test)
  "What TEST says about new code: :worse, :better or :no-difference"
  (let ((log-odds (getf test :log-odds))
        (line (getf test :log-reject)))
    (cond ((>= log-odds line) :worse)
          ((and (<= log-odds (- line)) (< (event-share test) (getf test :null-share))) :better)
          (t :no-difference))))

(defun featured-test (stage)
  "The test STAGE's verdict rests on: one that found harm, otherwise one that found new
code better, otherwise the one with the most evidence of harm"
  (let ((tests (scored-tests stage)))
    (or (find :worse tests :key #'test-verdict)
        (find :better tests :key #'test-verdict)
        (strongest-test stage))))

(defun verdict-word (test)
  (ecase (test-verdict test)
    (:worse (ecase (getf test :signal) (:errors "More Errors") (:latency "Slower")))
    (:better (ecase (getf test :signal) (:errors "Fewer Errors") (:latency "Faster")))
    (:no-difference "No Difference")))

(defun share-text (test)
  "TEST's events as a share of new code's work, against what no difference would give"
  (ecase (getf test :kind)
    (:two-sample (format nil "~a of the ~a came from new code, which ran ~d% of tasks"
                         (percent-text (event-share test))
                         (ecase (getf test :signal) (:errors "failed tasks") (:latency "slow tasks"))
                         (round (* 100 (getf test :null-share)))))
    (:one-sample (format nil "new code failed ~a of tasks; old code's rate ~a"
                         (percent-text (event-share test)) (percent-text (getf test :null-share))))))

(defun verdict-tile (test)
  "TEST's verdict as a word, with the numbers behind it"
  (let ((verdict (test-verdict test)))
    (tile "Verdict So Far" (fit-html (verdict-word test))
          (ecase verdict
            ((:worse :better) (share-text test))
            (:no-difference (format nil "odds new code is worse ~a; rolls back at ~a"
                                    (odds-text (getf test :log-odds)) (odds-text (getf test :log-reject)))))
          :tone (ecase verdict (:worse :bad) (:better :good) (:no-difference :neutral))
          :meter (if (eq verdict :no-difference)
                     (meter-share (getf test :log-odds) (getf test :log-reject))
                     :none))))

(defun better-stages (stages)
  "STAGES whose verdict found new code better, oldest first"
  (remove-if-not (lambda (stage) (eq :better (test-verdict (featured-test stage)))) stages))

(defun run-verdict-tile (stages)
  "The whole run's verdict: better where a stage found it, otherwise no harm"
  (let ((better (better-stages stages)))
    (if better
        (let ((stage (first (last better))))
          (tile "Verdict" (fit-html (verdict-word (featured-test stage)))
                (format nil "~a, at the ~d% stage" (share-text (featured-test stage)) (getf stage :fraction))
                :tone :good))
        (tile "Verdict" "No Harm" (format nil "no test reached its roll-back line of ~a"
                                          (odds-text (getf (getf (first stages) :errors) :log-reject)))
              :tone :good))))

(defun promoted-tiles (stages)
  "The run's totals over STAGES, every one passed"
  (list (tile "Stages Passed" (format nil "~d of ~:*~d" (length stages))
              (format nil "~{~d%~^ · ~}" (mapcar (lambda (stage) (getf stage :fraction)) stages))
              :tone :good :meter 1)
        (tile "Tasks on New Code" (format nil "~:d" (reduce #'+ stages :key (lambda (s) (getf s :observations))))
              "observed across every stage")
        (tile "Errors" (pair-html (reduce #'+ stages :key #'new-errors)
                                  (reduce #'+ stages :key #'old-errors))
              "failed tasks on each code path, every stage")
        (run-verdict-tile stages)))

(defun new-errors (stage)
  (getf (getf stage :errors) :hits))

(defun old-errors (stage)
  "Old code's errors in STAGE. A one-sample stage has no old arm"
  (let ((test (getf stage :errors)))
    (ecase (getf test :kind)
      (:two-sample (getf test :misses))
      (:one-sample 0))))

(defun test-decided-p (rollback)
  "True when ROLLBACK, :none or the snapshot's rollback, was decided by a test"
  (and (consp rollback) (consp (getf rollback :test))))

(defun rollback-tiles (stage rollback anomaly)
  "The rejection: the test that found harm, how soon, and how fast the old code came back.
A rollback no test decided shows its cause instead"
  (if (test-decided-p rollback)
      (test-rollback-tiles stage rollback (getf rollback :test) anomaly)
      (list (cause-tile rollback) (restored-tile rollback))))

(defun test-rollback-tiles (stage rollback test anomaly)
  (list (rejected-test-tile test anomaly)
        (tile "Caught After" (format nil "~:d" (getf test :n))
              (format nil "tasks on new code, of a ~:d-task stage" (getf stage :budget))
              :tone :bad)
        (tile "Odds New Code Is Worse" (html-escape (odds-text (getf test :log-odds)))
              (format nil "rolled back at ~a" (odds-text (getf test :log-reject)))
              :tone :bad :meter 1)
        (restored-tile rollback)))

(defun cause-tile (rollback)
  "What made splice roll back, when no test decided it; :none until the decision is seen"
  (if (consp rollback)
      (tile "Cause" (html-escape (string-capitalize (substitute #\Space #\- (symbol-name (getf rollback :cause)))))
            "what made splice roll back" :tone :bad)
      (tile "Cause" "…" "reading the rollback decision" :tone :bad)))

(defun rejected-test-tile (test anomaly)
  (ecase (getf test :signal)
    (:errors (tile "Errors" (pair-html (getf test :hits) (getf test :misses))
                   (anomaly-text anomaly "failed tasks on each code path") :tone :bad))
    (:latency (tile "Slow Tasks" (pair-html (getf test :hits) (getf test :misses))
                    "slower than old code's p95 on each path" :tone :bad))))

(defun restored-tile (rollback)
  (let ((restored (if (consp rollback) (getf rollback :restored) :pending)))
    (cond ((eq restored :pending) (tile "Restoring" "…" "putting the old code and orders back"))
          ((not (getf restored :verified)) (tile "Restored" "Unverified" "the restore check failed" :tone :bad))
          ((eq :unknown (getf rollback :decided-ms)) (tile "Restored" "Verified" "every order checked" :tone :good))
          (t (tile "Restored In" (format nil "~:d<small>ms</small>"
                                         (- (getf restored :ms) (getf rollback :decided-ms)))
                   "from the decision to a verified restore" :tone :good)))))

;;; ---------------------------------------------------------------------
;;; The catch, slowed down
;;; A test's rejection happens in milliseconds, so the page replays it from the walk:
;;; one frame per task on new code, lingering on each error, then the real strip.
;;; Each rise in the error test's log odds is a failed task on new code and each fall
;;; one on old code. A frame is (ms strip-html headline detail tone).

(defparameter *catch-ms* '(:task 90 :quiet-total 4000 :error 650 :verdict 1600)
  "How long the replay shows a quiet task, at most all quiet tasks together, an error,
and the rejecting task")

(defun catch-points (snapshot)
  "The error test's points up to the one that rejected"
  (let ((n (getf (getf (getf snapshot :rollback) :test) :n)))
    (remove-if (lambda (point) (> (car point) n))
               (getf (getf snapshot :sprt) :errors))))

(defun catch-replay-p (snapshot)
  "True when SNAPSHOT's rollback was an error test's rejection and its walk holds every
step of it, along with when the stage's first step ran"
  (let ((rollback (getf snapshot :rollback))
        (walk (getf snapshot :sprt)))
    (and (test-decided-p rollback)
         (eq :errors (getf (getf rollback :test) :signal))
         (integerp (getf rollback :decided-ms))
         (integerp (getf walk :first-ms))
         (not (getf walk :trimmed))
         (eql (getf (getf rollback :test) :n) (car (first (last (catch-points snapshot))))))))

(defun point-event (previous log-odds)
  "What moved the log odds from PREVIOUS to LOG-ODDS: :new-error, :old-error or :none"
  (cond ((> log-odds (+ previous 1e-4)) :new-error)
        ((< log-odds (- previous 1e-4)) :old-error)
        (t :none)))

(defun catch-steps (points)
  "POINTS as steps, each a plist (:n :log-odds :event :new :old) with the errors so far"
  (loop for previous = 0.0 then log-odds
        for (n . log-odds) in points
        for event = (point-event previous log-odds)
        count (eq event :new-error) into new
        count (eq event :old-error) into old
        collect (list :n n :log-odds log-odds :event event :new new :old old)))

(defun quiet-ms (steps)
  "How long the replay shows each quiet step of STEPS, so a late catch stays short"
  (let ((quiet (count :none steps :key (lambda (step) (getf step :event)))))
    (min (getf *catch-ms* :task)
         (floor (getf *catch-ms* :quiet-total) (max 1 quiet)))))

(defun step-ms (step last steps)
  "How long the replay shows STEP, one of STEPS; LAST is true for the rejecting step"
  (cond (last (getf *catch-ms* :verdict))
        ((eq :none (getf step :event)) (quiet-ms steps))
        (t (getf *catch-ms* :error))))

(defun catch-ms (steps)
  "How long the replay of STEPS runs"
  (loop for (step . rest) on steps
        sum (step-ms step (null rest) steps)))

(defun step-tiles (step stage test slowdown real-ms)
  (let ((line (getf test :log-reject)))
    (list (tile "Errors" (pair-html (getf step :new) (getf step :old))
                "failed tasks on each code path"
                :tone (if (plusp (getf step :new)) :bad :neutral))
          (tile "Tasks on New Code" (format nil "~:d" (getf step :n))
                (format nil "of a ~:d-task stage" (getf stage :budget)))
          (tile "Odds New Code Is Worse" (html-escape (odds-text (getf step :log-odds)))
                (format nil "rolls back at ~a" (odds-text line))
                :tone (if (>= (getf step :log-odds) line) :bad :neutral)
                :meter (meter-share (getf step :log-odds) line))
          (tile "Slow Motion" (format nil "~:d×" slowdown)
                (format nil "the real catch took ~:d ms" real-ms)))))

(defun catch-frames (snapshot)
  "The replay's frames for SNAPSHOT, oldest first"
  (let* ((steps (catch-steps (catch-points snapshot)))
         (rollback (getf snapshot :rollback))
         (real-ms (max 1 (- (getf rollback :decided-ms) (getf (getf snapshot :sprt) :first-ms))))
         (slowdown (round (catch-ms steps) real-ms)))
    (loop for (step . rest) on steps
          collect (list (step-ms step (null rest) steps)
                        (tiles-html (step-tiles step (getf snapshot :stage) (getf rollback :test)
                                                slowdown real-ms))
                        (if rest "Watching the test" "Harm found")
                        (format nil "Every task on new code, replayed ~:d times slower" slowdown)
                        (if rest "neutral" "bad")))))

(defun frame-js (frame)
  (destructuring-bind (ms html headline detail tone) frame
    (format nil "[~d,~a,~a,~a,~a]" ms (js-string html) (js-string headline)
            (js-string detail) (js-string tone))))

(defun catch-js (snapshot)
  "Play SNAPSHOT's catch, then show its strip. Keyed by the decision's time, so a later
frame of the same rollback only replaces the ending"
  (format nil "spliceCatch(~d,[~{~a~^,~}],~a);"
          (getf (getf snapshot :rollback) :decided-ms)
          (mapcar #'frame-js (catch-frames snapshot))
          (frame-js (list 0 (tiles-html (strip-tiles snapshot)) (headline snapshot)
                          (detail snapshot) (tone (status-of snapshot))))))

;;; ---------------------------------------------------------------------
;;; Traffic split

(defun split-input (snapshot)
  (list (getf snapshot :functions)
        (getf (getf snapshot :set) :fraction)))

(defun render-split (previous next)
  (if (same-input-p #'split-input previous next)
      :unchanged
      (set-html "split" (split-html next))))

(defun installed-state (functions)
  "Where every function in FUNCTIONS resolves: :split, :new, :old or :foreign when they
agree, otherwise :mixed. :none before the set has functions"
  (let ((states (remove-duplicates (mapcar (lambda (fn) (getf fn :installed)) functions))))
    (cond ((null states) :none)
          ((rest states) :mixed)
          (t (first states)))))

(defun split-html (snapshot)
  (let ((fraction (or (getf (getf snapshot :set) :fraction) 0))
        (functions (getf snapshot :functions)))
    (destructuring-bind (label bad bar-class new-percent) (split-parts (installed-state functions) fraction)
      (format nil "<div class='split-label~:[~; bad~]'>~a</div><div class='bar ~a'><span class='bar-new' style='width:~d%'></span></div><div class='fns'>~{~a~}</div>"
              bad label bar-class new-percent (mapcar #'function-chip-html functions)))))

(defun split-parts (installed fraction)
  "The label, whether it is bad news, the bar class and the new-code percent for INSTALLED"
  (ecase installed
    (:none (list "Not installed yet" nil "split" 0))
    (:split (list (format nil "~d% new · ~d% old" fraction (- 100 fraction)) nil "split" fraction))
    (:new (list "New code only" nil "all-new" 100))
    (:old (list "New code removed" t "all-old" 0))
    (:foreign (list "Changed outside splice" t "foreign" 0))
    (:mixed (list "Functions disagree" t "foreign" 0))))

(defun function-chip-html (fn)
  (format nil "<span class='fn ~(~a~)'>~a</span>"
          (getf fn :installed) (html-escape (string-downcase (getf fn :name)))))

;;; ---------------------------------------------------------------------
;;; Orders in memory

(defun field-input (snapshot)
  (list (status-of snapshot)
        (getf snapshot :orders)
        (getf (getf snapshot :class) :shape)
        (getf snapshot :canary-born)
        (getf snapshot :rollback)))

(defun render-field (previous next)
  (if (same-input-p #'field-input previous next)
      :unchanged
      (set-html "field" (field-html next))))

(defun field-html (snapshot)
  (let ((rollback (getf snapshot :rollback)))
    (if (and (consp rollback) (consp (getf rollback :restored)))
        (reversal-html (getf rollback :restored))
        (moved-html snapshot))))

(defun order-moved-p (state shape)
  "True when an order in STATE holds the new shape, the class being in SHAPE"
  (ecase state
    (:migrated t)
    (:pending nil)
    (:current (not (eq shape :original)))))

(defun moved-html (snapshot)
  (let* ((orders (coerce (getf snapshot :orders) 'list))
         (shape (getf (getf snapshot :class) :shape))
         (moved (count-if (lambda (state) (order-moved-p state shape)) orders)))
    (format nil "<div class='big'>~:d<small>of ~:d</small></div><div class='say'>pre-existing orders in the new shape, each moved the first time a task touched it</div>~a"
            moved (length orders) (field-note snapshot orders))))

(defun field-note (snapshot orders)
  "The line under the count: orders still waiting after promotion, or the canary's births"
  (let ((pending (count :pending orders))
        (born (getf snapshot :canary-born)))
    (cond ((and (eq :promoted (status-of snapshot)) (plusp pending))
           (format nil "<div class='note-line'>~:d not touched yet: each moves on its first touch</div>" pending))
          ((and (member (status-of snapshot) '(:canary :draining :promoting))
                (plusp (+ (or (getf born :old) 0) (or (getf born :new) 0))))
           (format nil "<div class='note-line'>New orders this run: ~:d by tasks on old code · ~:d on new</div>"
                   (getf born :old) (getf born :new)))
          (t ""))))

(defun reversal-total (reversal key)
  "KEY summed over REVERSAL, one plist per class"
  (reduce #'+ reversal :key (lambda (class) (or (getf class key) 0))))

(defun reversal-html (restored)
  (let ((reversal (getf restored :reversal)))
    (format nil "<div class='reversal'>~{~a~}</div><div class='verified~:[ bad~;~]'>~:*~:[Restoration not verified~;&#10003; Restoration verified~]</div>"
            (mapcar (lambda (row) (reversal-row-html (reversal-total reversal (first row)) (second row)))
                    '((:journal-exact "restored exactly from the journal")
                      (:synthesized "rebuilt by the backward migration")
                      (:old-born-unchanged "born under old code; added slots dropped")
                      (:failed "failed")))
            (getf restored :verified))))

(defun reversal-row-html (count label)
  (format nil "<b~:[~; class='zero'~]>~:d</b><span>~a</span>" (zerop count) count (html-escape label)))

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
               "window.spliceCatchStop&&spliceCatchStop();"
               (story-js 3)
               (set-text "state" (if (getf result :ok) "Every entry checks out" "Tampering detected"))
               (set-text "detail" label)
               (set-body-data "tone" (if (getf result :ok) "good" "bad"))
               (set-body-data "focus" "")
               (set-html "stepper" "")
               (set-disabled "next" t)
               (set-disabled "release" t)
               (set-hidden "release" t)))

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
  "ROUTINE's counts, the observations behind the verdicts first, since they are most of the chain"
  (format nil "<div class='routine'>~{~a~}</div>"
          (mapcar #'routine-count-html
                  (stable-sort (copy-list routine) #'> :key (lambda (pair) (if (eq :sprt-step (car pair)) 1 0))))))

(defun routine-count-html (pair)
  (if (eq :sprt-step (car pair))
      (format nil "<span class='count lead'>Every one of the <b>~:d</b> observations behind the verdicts is in the chain</span>" (cdr pair))
      (format nil "<span class='count'><b>~:d</b> ~(~a~)</span>" (cdr pair) (car pair))))

(defun link-html (tamper)
  "Entry SEQ as edited, its new hash, and the next entry still holding the old one"
  (format nil "<div class='link'>~a<div class='link-break'>&#10005; Link Broken</div>~a</div>"
          (edited-entry-html tamper) (next-entry-html tamper)))

(defun edited-field (prefix)
  "The keyword whose value the edit lands in: the last :NAME in PREFIX, or \"\""
  (let ((at (position #\: prefix :from-end t)))
    (if at
        (subseq prefix at (or (position #\Space prefix :start at) (length prefix)))
        "")))

(defun edited-value (excerpt char)
  "The whole number the edited digit sits in, with CHAR as that digit: the digits that end
EXCERPT's :prefix, CHAR, then the digits that start its :suffix"
  (let* ((prefix (getf excerpt :prefix))
         (suffix (getf excerpt :suffix))
         (start (or (position-if-not #'digit-char-p prefix :from-end t) -1))
         (end (or (position-if-not #'digit-char-p suffix) (length suffix))))
    (concatenate 'string (subseq prefix (1+ start)) char (subseq suffix 0 end))))

(defun edited-entry-html (tamper)
  (destructuring-bind (&key seq event before after old-hash new-hash &allow-other-keys) tamper
    (format nil "<div class='entry'><div class='entry-head'>Entry ~:d <span>~(~a~)</span></div><div class='swap'><code>~a</code><span class='was'>~a</span><span class='arrow'>&#8594;</span><span class='now'>~a</span></div><code class='excerpt'>…~a<del>~a</del><ins>~a</ins>~a…</code><div class='hashline'>Its hash was <code>~a…</code>, now <code class='bad'>~a…</code></div></div>"
            seq event
            (html-escape (edited-field (getf before :prefix)))
            (html-escape (edited-value before (getf before :char)))
            (html-escape (edited-value before (getf after :char)))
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
