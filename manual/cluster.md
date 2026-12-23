# Cluster Rollouts

The cluster systems roll one patch set out across several SBCL images.
One conductor ships it, and each member image runs its own canary.
The conductor pools the members' error evidence.
It rolls every member back when one member rejects or the pooled test does.

The cluster is a prototype.
Its gaps are listed under [Known Gaps](#known-gaps) and in [Limitations](limitations.md).

## How a Rollout Runs

1. The conductor adds each member, then ships the patch set to all of them.
2. Each member checks the patch's hash, compiles its source, and registers it, or vetoes.
3. Once every member is prepared, the conductor tells them to commit.
   Each member installs the patch set, which runs its contracts.
4. Each member ramps through its stages on its own and reports its health while it runs.
5. When every member has finished, the conductor collects one final report per member and says goodbye.

A veto or a lost member during prepare or commit aborts the cluster.
Contracts run inside install, so a contract failure arrives during commit, not prepare.

Each side sends the other a heartbeat every 5 seconds.
The conductor counts a member as lost when it hears nothing from it for 30 seconds, or when the member is still behind as a phase's deadline passes.
A member gives up on its conductor the same way, then rolls back what it is canarying.
[Heartbeats and Deadlines](#heartbeats-and-deadlines) has the numbers.

The conductor rolls back every member on the first of four triggers:

- A member rolls back on its own.
- A member is lost while the others canary: its link ends, it falls silent, or it misses the running deadline.
- A member's set stays undecided for 2 minutes.
- The pooled error test rejects.

A member whose set has already left its canary stages keeps its state.

## Running the Demo

`examples/orders/scripts/demo-cluster.lisp` runs a conductor and two member images on one machine.

```sh
sbcl --non-interactive --load examples/orders/scripts/demo-cluster.lisp
```

It loads `splice-orders/cluster`, then starts two `sbcl` processes, so `sbcl` must be on `PATH`.
Each calls `splice-orders:run-orders-member`, one on port 7801 and one on port 7802 with the `:latent` fault.
The conductor ships `currency-patch-spec` to both.
Each member drives its own orders workload and sends health every 200 tasks.
When the conductor asks for the final report, the member tells its workload to stop and waits up to 10 seconds for it; a workload still running then is audited as `:member-workload-stuck`, and the report goes out anyway.

The faulty member's canary rejects, so the conductor rolls back both.
The script prints each member's state, chain, and reconstruction results, and whether the conductor's log verifies.
It kills both member processes on the way out.
Before it starts them, it opens and closes a listener on each port, so a port another program holds stops the script with `cluster-port-taken` naming it.

## Known Gaps

- The running deadline is a fixed 13 minutes, not a deadline on each member's progress.
  A member that freezes for an operator doesn't hold it.
- The conductor can order a rollback, but members promote without its approval.
  A healthy member can promote before a cluster rollback reaches it, and then keeps its state.
- The pooled test sums each member's latest log odds.
  Those values go stale when a member stops reporting, and they reset at each of its stages.
  So the sum is not one valid sequential test, and it can reject a healthy cluster more often than alpha.
- The pooled threshold is `2/alpha` (log odds `log(2/alpha)`), while each member rejects at `2k/alpha` for a ramp of `k` stages.
  The pool takes a single stage's share and none of the per-stage split.
- A member listens on loopback only, so every image runs on one machine, although the conductor dials whatever host it is given.
- Messages are authenticated but not encrypted.

## Running Over TCP

Load `splice/cluster-tcp` for the TCP transport.

- `run-member` serves the first conductor that authenticates on a local port, and returns when that session ends.
- `run-conductor` connects to each member, runs the rollout, and returns one final report per member.
  It signals `cluster-failed` when it can't reach a member, when a member vetoes or vanishes, or when it stops the cluster.

Both sides read a shared key, `cluster.key` in the splice directory (`~/.local/share/splice/` under the XDG data home).
Make one with `(splice/cluster:write-cluster-key (splice/cluster:cluster-key-path))` and copy it to every host.
Both sides refuse a key file other users can read, as `ssh` does with keys.

A patch ships as source, in a plist of strings, keywords, and integers.
`examples/orders/src/cluster-spec.lisp` builds one in `currency-patch-spec`.
[Patch Specs](#patch-specs) lists the fields.

## Details

### Systems

| System | Files | Contents |
| --- | --- | --- |
| `splice/cluster` | `src/cluster-package.lisp`, `src/cluster-protocol.lisp` | The protocol as values; no sockets, no contribs |
| `splice/cluster-tcp` | `src/cluster-tcp.lisp` | A TCP transport with authenticated frames |

The protocol system holds specs, the conductor, and the member.
The TCP system depends on the contribs `sb-bsd-sockets`, `sb-posix`, and `sb-concurrency`.
Both export from the package `splice/cluster`.

### Protocol Messages

The rollout steps above map to these messages.

1. The conductor adds each member while the cluster is `:idle`.
2. `conductor-ship` sends `(:prepare :spec spec)` to every member.
3. Each member replies `:prepared`, or `:veto` with a reason.
4. Once every member is prepared, the conductor sends `(:commit)`.
5. Each member calls `splice:install` and replies `:committed`, or `:veto`.
6. Each member sends `:health` reports while it runs.
7. When every member is terminal, the conductor sends `(:report)`, collects one `:final` report per member, and sends `(:bye)`.

An abort during commit sends `(:rollback)` before `(:bye)`, since a member that already installed is canarying.
A transport reports a closed link to the conductor as the message `(:gone)`.
Both sides send `(:heartbeat)` on a schedule; it changes nothing but the sender's silence count.

The conductor's phases are `:idle`, `:preparing`, `:committing`, `:running`, `:reporting`, `:done`, `:aborted`, and `:stopped`.

### Patch Specs

| Field | Value |
| --- | --- |
| `:name` | Patch set name, interned in `:package` |
| `:package` | Name of a package that already exists on every member |
| `:description` | Free text |
| `:functions` | List of `(name source-text)`, each one lambda form |
| `:classes` | List of class plists (see below) |
| `:contracts` | List of `(name source-text)` |
| `:ramp` | Stage percentages, such as `(5 25 100)` |
| `:stage-limit` | Observations before an undecided stage times out |

Each class plist has `:name`, `:add-slots` (source text), `:drop-slots`, `:migrate-forward`, and `:migrate-backward`.

`conductor-ship` adds `:alpha-ppm` and `:beta-ppm` from the conductor's error rates, then puts `:hash` first.
Each member reads source with `*read-eval*` off.
Function, class, slot, and migration names must already exist in the member's package.
A missing one is an error, not a fresh symbol.
A spec carries no method patches, and no `:min-effect`, so the patch set's default applies.

| Function | Behavior |
| --- | --- |
| `spec-hash spec` | SHA-256 of the spec's canonical printed text, leaving out `:hash` |
| `spec-with-hash spec` | The spec with `:hash` set to its `spec-hash`, as the first field |
| `build-patch-set spec` | Checks the hash, compiles the source, and registers the set |

`build-patch-set` signals on a hash mismatch, a missing name, or a static veto.

### Health and Rollback

A member's `:health` message carries its state, its traffic fraction, and its observation count `:n`.
It also carries its error test's log odds in thousandths (`:llr-milli`).
The conductor keeps the latest report from each member and sums their log odds.
It broadcasts `(:rollback)` once, on the first of these triggers.

| Trigger | Cause |
| --- | --- |
| `:member-local-reject` | A member rolled back, or is rolling back, on its own |
| `:member-gone` | A member was lost while running, and is reported `:died` |
| `:member-stalled` | A member's set stayed undecided for 2 minutes |
| `:pooled-sprt-reject` | The summed log odds reached the pooled threshold |

The `:cluster-rollback` audit entry names the trigger and, in `:member`, the member behind it, or `:pooled` for the pooled test.

A member that receives `(:rollback)` rolls back if its set is still in a canary stage.
Otherwise it answers `:continue` and keeps its state.

After `:commit`, each member starts a watch thread.
It sends `:terminal` once the set is finished or frozen, or `:stalled` after 2 minutes without that.
After 10 more minutes it gives up and sends `:terminal` with the pseudo-state `:watch-expired`.
So the conductor always hears an end.

### Heartbeats and Deadlines

Liveness is counted in ticks, which the transport hands each side once a second.
The ticks arrive as events (`conductor-tick`, `member-tick`), so the pure step functions own every deadline, and a test drives them without a clock.
`make-liveness` sets them all, and both `make-conductor` and `make-member` take one as `:liveness`.

| Setting | Default | Meaning |
| --- | --- | --- |
| `:heartbeat-ticks` | 5 | Ticks between heartbeats, on each side |
| `:silence-ticks` | 30 | Hearing nothing from the peer for longer is loss |
| `:conductor-deadlines` | `(:preparing 120 :committing 120 :running 780 :reporting 90)` | Ticks each conductor phase may last |
| `:member-deadlines` | `(:awaiting-prepare 60 :preparing 180 :running 960 :reporting 150)` | Ticks each member contact phase may last |

The conductor's deadlines fit what each phase waits on.
Prepare compiles the spec and runs the static checks, and commit runs install with its contracts and migrations; each gets 2 minutes.
Running gets 13 minutes, a minute past the member watch's own 12-minute limit.
Reporting gets 90 seconds, covering the member's 30-second wait for a settled state (finished or frozen) plus its log checks.

When a deadline passes, each member still behind in that phase is lost: not prepared, not committed, not terminal, or without a final report.
The conductor audits `:cluster-member-lost` with the member, the phase, and the cause, `:silent` or `:phase-deadline`.
It asks the transport to drop the link, then folds the member as gone.
Before canary that aborts the cluster.
While running, the member is reported `:died` and the conductor rolls the others back with the trigger `:member-gone`.

The whole run has one more deadline, a backstop should ticks stop arriving.
It defaults to the conductor's phase deadlines added up plus a minute, 1,170 seconds by default.
`run-conductor` refuses a `:deadline-seconds` shorter than the phase deadlines' sum.

A member tracks its own phase from the conductor's messages: `:awaiting-prepare`, then `:preparing` from `:prepare`, `:running` from `:commit`, and `:reporting` from `:report`.
Each member deadline is the conductor's deadlines for the phases it spans, plus a minute.
So the conductor normally decides first.
A member that hears nothing for 30 seconds gives up with `:conductor-silent`, and one past its phase's deadline gives up with `:phase-deadline`.
A closed or refused link gives up at once, with `:closed` or the refusal reason.
Giving up audits `:member-gave-up` with the phase and cause, and hangs up.
Once its transport stops, the member rolls back a set still in a canary stage, with the trigger `(:conductor-lost :cause cause)`, and waits for the rollback to finish.
A set that has left its canary stages keeps its state, as with a cluster `(:rollback)`.
A set the member prepared but never installed is withdrawn, whether the member gave up or was told `:bye`, and audited as `:member-withdrew-set`.
The prepared set is part of the member's contact value, published by the same compare-and-swap that tracks its phase.
So a `:prepare` that finishes compiling after the contact ended (a worker still busy when its transport stopped) can't attach its set to the member.
The member refuses it, audits `:member-refused-late-set` with the set and the phase, and withdraws it, so no set outlives its session.
Withdrawing moves the set to the terminal state `:withdrawn`, under the same lock as its removal from the registry.
`install` refuses a withdrawn set, as do `freeze`, `unfreeze`, `roll-back`, `promote`, and `seal-patch`.
So a `:commit` still queued behind the worker after the member finished installs nothing.
The member audits it as `:member-refused-commit` with the reason `:illegal-transition`, or `:no-set` when it holds no set at all.

A member holds one set per session.
A second `:prepare` while it holds one is refused before anything compiles: the member keeps its first set and audits `:member-refused-second-prepare` with the set it holds and its phase.
Registration refuses a second set of the same name anyway (see the name check in [Patch Sets](patch-sets.md#registration-checks)), so the first set is never displaced.

### Conductor Audit Log

The conductor writes its own audit log with these events:

- `:cluster-prepare`, `:cluster-commit`, `:cluster-rollback`, `:cluster-abort`, `:cluster-stop`, and `:cluster-final`.
- `:cluster-member-lost`, when a member is silent or behind at a phase deadline.
- `:cluster-member-unreachable`, with the member and the last connection error, from the TCP transport.
- `:cluster-member-silent-at-hello`, with the member and why its hello was missing, from the TCP transport.
- `:cluster-bad-message`, `:cluster-unknown-member`, and `:cluster-unknown-message`, for input it refuses.

A member's log adds `:member-gave-up`, `:member-withdrew-set`, `:member-refused-late-set`, `:member-refused-second-prepare`, `:member-refused-commit`, and `:member-reported-no-set`, plus `:member-worker-failed` and `:member-worker-stuck` from the TCP transport.

### Protocol API

| Function | Behavior |
| --- | --- |
| `make-liveness &key heartbeat-ticks silence-ticks conductor-deadlines member-deadlines` | Liveness settings; refuses a heartbeat no faster than the silence limit, or a phase with no deadline |
| `make-conductor &key adapter (alpha 0.01d0) (beta 0.05d0) liveness` | A conductor with no members that sends through `adapter` |
| `conductor-add-member conductor member-id` | Adds a member while idle; returns `:idle` |
| `conductor-ship conductor patch-set-forms` | Hashes the spec and starts prepare; returns `:preparing` |
| `conductor-receive conductor member-id message` | Folds in one member message; returns the new phase |
| `conductor-tick conductor` | One tick: heartbeats, silence, and phase deadlines; returns the new phase |
| `conductor-stop conductor cause` | Stops a cluster still under way, rolling back and saying `:bye`; returns the new phase |
| `conductor-wait-for-end conductor deadline` | Blocks until the cluster ends and its last effects are handed over, or until `deadline`, an internal real time |
| `conductor-phase conductor` | The current phase |
| `conductor-stop-cause conductor` | Why a `:stopped` cluster stopped, otherwise `:none` |
| `conductor-finals conductor` | One `(:member id :state state ...)` report per member, in the order added |
| `make-member &key adapter liveness` | A member with no patch set yet |
| `member-heard cluster-member message` | Notes a message's arrival, before `member-receive` acts on it; returns the contact phase |
| `member-receive cluster-member message` | Acts on one conductor message and returns its kind |
| `member-tick cluster-member` | One tick: heartbeats, silence, and phase deadlines; returns the contact phase |
| `member-link-ended cluster-member reason` | Notes the link ended, giving up unless told `:bye`; returns the contact phase |
| `member-finish cluster-member` | After the transport stops: rolls back a canary if the member gave up, and withdraws a set prepared but never installed; returns `:bye` or the cause |
| `member-send-health cluster-member` | Sends the member's current `:health` report |

The conductor keeps the cluster as one immutable value and replaces it whole under a lock.
It runs the effects a step calls for after releasing the lock, in the order they were decided.
`conductor-wait-for-end` waits on a condition variable that each publish and each finished batch of effects signals, and releases the lock while it waits.
`conductor-receive` and `conductor-tick` are safe to call from several threads.
A member keeps its contact with the conductor as one immutable value too, replaced by compare-and-swap, so `member-heard`, `member-tick`, and `member-link-ended` are safe from any thread.
`member-receive` expects one thread, in arrival order.
Its `:report` handling waits until the set is finished or frozen, for up to 30 seconds, so a transport calls `member-heard` as frames arrive and `member-receive` on a thread of its own.
A finished set (`:withdrawn` included) or a frozen one reports at once.
A member holding no set reports `(:final :state :no-set)` at once and audits `:member-reported-no-set`.

### Transport Generics

A transport hands what arrives to `conductor-receive` or `member-heard` and `member-receive`, ticks each side once a second, and supplies an adapter object.

| Generic | Called With | Purpose |
| --- | --- | --- |
| `send-to-member` | `adapter member-id message` | The conductor's send |
| `drop-member` | `adapter member-id` | Ends the link to a member the conductor counts as lost |
| `send-to-conductor` | `adapter message` | A member's send |
| `hang-up-conductor` | `adapter` | Ends the link to a conductor the member gave up on |
| `member-committed` | `adapter cluster-member patch-set` | Called after install |
| `final-report-fields` | `adapter patch-set` | Extra plist fields for `:final` |

- `send-to-member` is called with the conductor's lock released, and must not block, since every member's messages wait behind it.
  A transport queues the message for that member's own writer.
- `drop-member` and `hang-up-conductor` must not block either; each defaults to `:no-link`.
- `send-to-conductor` can be called from several threads at once.
- `member-committed` is where a host starts its workload; the default returns `:no-workload`.
- `final-report-fields` defaults to `()`.

Only `send-to-conductor` has no default method.

### The TCP Transport

`open-member-listener &key (port 7801)` binds `127.0.0.1:port` and listens.
`member-listener-port` reads back the port it bound, which the system chooses when `port` is 0.
When another socket holds the port, it signals `cluster-port-taken`, whose `cluster-port-taken-port` names it.
`close-member-listener` closes a listener that never reaches `run-member`.

`run-member listener &key log-path key-file host liveness` serves the first conductor that authenticates on `listener`, and closes it on the way out.
It returns how that session ended: `:bye`, or the cause it gave up with, after rolling back what it was canarying.
The causes are `:closed`, the reason a frame was refused, `:conductor-silent`, `:phase-deadline`, and `:worker-failed`.
The member's reader only notes each frame and queues it; a worker thread acts on the messages in order, so the reader hears heartbeats while a spec compiles.
A connection whose first frame doesn't authenticate within 10 seconds is audited as `:cluster-connection-refused` with its peer address, closed, and the member goes back to accepting.
Its audit log defaults to `member-<port>.log` in the splice directory, named for the port the listener bound.
`host`, when given, receives `member-committed` and `final-report-fields`.

`run-conductor spec members-spec &key (alpha 0.01d0) (beta 0.05d0) log-path key-file liveness deadline-seconds (dial-seconds 60)` connects to each `(host port)` in `members-spec`.
It keeps trying each member every quarter second for `dial-seconds`, while the member starts.
If one still refuses, it closes the connections already open to the others and signals `cluster-failed` with `:member-unreachable`.
A member that accepts must send its hello within 10 seconds.
If it sends none, or a malformed one, the conductor closes that connection and the others, and signals `cluster-failed` with `:member-silent-at-hello`.
`deadline-seconds` bounds the whole run, on top of the phase deadlines in `liveness`.
It defaults to their sum plus 60 seconds, and a value below their sum signals an error before anything connects.
It runs the rollout and returns one final report per member, headed `:host` and `:port`.
Its audit log defaults to `conductor.log` in the splice directory.
Each TCP member adds `:chain` (`:intact` or `:broken`), `:entries`, and `:reconstruction` (`:matches` or `:differs`), checked on its own audit log through the last synced entry.
The log stays open after the report, so a member that gives up while waiting for `:bye` still records it; `run-member` alone closes the log, once the session is over.
Every message is checked against the wire's value rules as it is sent, so one that a peer couldn't read signals at the sender.

`cluster-failed-outcome` names why a run failed:

| Outcome | Meaning |
| --- | --- |
| `:member-unreachable` | A member refused every connection for `dial-seconds`, so nothing was shipped |
| `:member-silent-at-hello` | A member accepted the connection but sent no valid hello within 10 seconds, so nothing was shipped |
| `:aborted` | A member vetoed, or was lost before commit: its link ended, it went silent, or it was behind at a phase deadline |
| `:timed-out` | The whole-run deadline passed, which takes ticks that stopped arriving, so the conductor stopped the cluster |
| `:receive-failed` | Handing a member's message to the conductor signaled, a bug rather than a lost member, so the conductor stopped the cluster |

For `:member-unreachable`, `:member-silent-at-hello`, and `:receive-failed`, `cluster-failed-failure` names the member and its error, through `member-failure-member-id` and `member-failure-condition`.
For `:member-silent-at-hello` the error is a `hello-missing`, whose `hello-missing-reason` is `:timed-out`, `:closed`, `:bad-hello`, or `:malformed-header`.
For the other outcomes it is `:none`.

The splice directory is `splice/` under the XDG data home, made with mode 700.
Both sides refuse it, and the key file, when other users can reach them.
Both sides delete any existing log at their path, then open a fresh one.

#### The Wire

When a member accepts a connection it sends a hello line, `splice-cluster 1` and a fresh random nonce in hex.
Every message after that, in both directions, is a frame: a header line `MAC SEQUENCE LENGTH`, then `LENGTH` octets of the message's canonical text.
The MAC is HMAC-SHA256 under the shared key, over the nonce, the direction, the sequence number, the length, and the text.
Sequence numbers count from zero in each direction on each connection.

A frame with a bad header, a wrong sequence number, or a wrong MAC is refused before its text is read, and the link closes.
An authentic frame whose text isn't a message is audited as `:cluster-bad-message`; an unknown kind is audited as `:cluster-unknown-message`.
Text is read with `*read-eval*` off, in a package holding only `nil`, so an empty list reads back as `nil` and any other bare symbol makes the message unreadable.

Each connection has one writer thread fed by an outbox, so a send never blocks.
A peer that stops reading stalls only its own writer, and closing shuts the socket after 10 seconds, which ends a write stuck on it.
