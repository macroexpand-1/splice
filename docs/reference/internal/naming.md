# Naming Conventions

How names are formed in `src/`: parameters, accessors, lookups, predicates, and function prefixes.
A new name should follow the pattern its neighbors already use.

## Short Parameter Names for the Patch Types

The four patch types appear in almost every function, so their parameters use two-letter names.

| Parameter | Type | Example |
| --- | --- | --- |
| `ps` | `patch-set` | `(promote-locked ps operator)` |
| `fp` | `fn-patch` | `(check-arity-compatibility ps fp)` |
| `mp` | `method-patch` | `(capture-old-method ps mp)` |
| `cp` | `class-patch` | `(ledger-of ps cp)` |

The abbreviations stop there.
Every other type is spelled out: `cluster-member`, `conductor`, `entry`, `ledger`, `instance`, `condition`.
When a patch set is known only by its name, the parameter is `name` or `set-name`, never `ps`.
A parameter that may be either takes both names: `name-or-ps` in `resolve-patch-set`, `patch-set-or-nil` in `name-of`.

When a function takes the set and one of its patches, the set comes first: `(capture-old-function ps fp)`, `(entry-of ps cp)`.
Two values of one kind get role names, such as `old` and `new` in `check-arity-covers`.

## Accessors

Struct accessors keep the default `type-slot` form: `patch-set-state`, `class-patch-drop-slots`, `fn-patch-old-fn`.
The one exception is `cluster-member`, whose `:conc-name` is `member-`, so its accessors read `(member-adapter cluster-member)`.

A derived value that reads like a slot is named like an accessor, with the type as prefix.
`class-patch-union-slots` and `class-patch-final-slots` in `class-shape.lisp` compute from other slots.
`patch-set-lifecycle-history` reverses the stored `history` slot into time order.

Every `defstruct` marks fixed slots `:read-only t` and lists the changing slots last, under a `;; mutable` comment line.

## Copiers

A copier that returns a changed copy is the type name plus `-with`, taking keyword arguments that default to the current slots: `cluster-with`, `member-view-with`.
A copier that changes one field names that field: `spec-with-hash`, `spec-with-error-rates`, and its inverse `spec-without-hash`.

## Lookups

The suffix says what the lookup is keyed on.

| Form | Keyed on | Example |
| --- | --- | --- |
| `x-of` | The objects that own it | `(ledger-of ps cp)`, `(entry-of ps cp)` |
| `x-named` | Plain names | `(ledger-named set-name class-name)` |
| `x-for-class` | One class name | `(entry-for-class class-name)` |

The `-of` form exists so the right set travels with the data.
`entry-of` signals when the entry belongs to another set, which `entry-for-class` alone cannot see.

`find-` and `resolve-` differ in what a miss does.
`find-patch-set` returns the set or NIL.
`resolve-patch-set` signals `unknown-patch-set`.
Lookups in newer code return a named keyword on a miss instead of NIL: `ledger-named` returns `:none` and `entry-for-class` returns `:untracked`.

## Predicates

Predicates end in `-p`, hyphenated even when the stem is several words: `old-function-restored-p`, `runtime-contract-due-p`, `missing-final-newline-p`.
The state predicates in `types.lisp` take a state keyword, not a set: `(canary-stage-p state)`, `(promoting-p state)`.

## Lock Suffix

A function ending in `-locked` runs with the set's lock already held, inside `with-set-lock`.
The public operator function takes a name, resolves the set, takes the lock, and calls its `-locked` twin with `ps`.
`promote` and `promote-locked`, `freeze` and `freeze-locked`, `roll-back` and `roll-back-locked` are the pairs.
A `-locked` function never signals or waits under the lock; it pushes the effect onto `*deferred-effects*` with `defer`, and `with-set-lock` runs it after release (see `refuse-locked`).

## Function Prefixes

The first word says what kind of work the function does.

| Prefix | Meaning | Example |
| --- | --- | --- |
| `check-` | Signal or veto when a rule fails; returns nothing useful | `check-overlap`, `check-added-slots` |
| `refuse-` | Signal a refusal that names what was asked | `refuse-locked`, `refuse-broken-chain` |
| `capture-old-` | Record the original for rollback | `capture-old-function`, `capture-old-class` |
| `audit-` | Write one audit log entry | `audit-registration`, `audit-forward` |
| `fail-` | Record a failure, then signal | `fail-forward`, `fail-rollback` |
| `run-` | Run a group of checks or a stored function | `run-static-checks`, `run-pre-flight-contracts` |
| `install-` / `remove-` | Put shims in and take them out | `install-fn-shims`, `remove-method-shims` |
| `make-` | Construct; `%make-` is the raw constructor a `make-` function wraps | `make-member`, `%make-cluster-member` |

## Stage Words

Functions that return a transition, the next value plus effects, start with a stage word.
`cluster-protocol.lisp` and `sprt.lisp` use them.

| Stage Word | Meaning | Example |
| --- | --- | --- |
| `step-` | The transition for one event | `step-add-member`, `step-receive` |
| `fold-` | Take one input into the value | `fold-message`, `fold-two-sample` |
| `progress-` | Decide what the folded value now calls for | `progress-phase`, `progress-rollback` |

A stage word is only ever a verb.
Queries, copiers, and small helpers keep natural names.

## Macros and Globals

Macros that wrap a body start with `with-`: `with-set-lock`, `with-migration-lock`, `with-task`, `with-operator-decisions`.
When the body logic lives in a function, that function is `call-with-` plus the same stem (`call-with-task`).

Specials wear earmuffs (`*patch-sets*`, `*migration-state*`) and constants wear plus signs (`+sha256-k+`).
Both sit at the top of their file, after `in-package`.

## Conditions and Outcomes

Condition names are nouns or past participles that say what happened: `patch-vetoed`, `canary-verdict`, `migration-failure`, `illegal-transition`.
All of them inherit from `splice-condition` except `unknown-patch-set`, which is a plain `error`.

A function that can end in more than one way returns a keyword per outcome rather than NIL: `:no-change` from `promote-locked`, `:refused` from `refuse-locked`, `:none` from `ledger-named`.
The docstring lists each keyword.
