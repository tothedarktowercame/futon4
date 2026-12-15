# M-formal-cascade-live — evidence-derived development state

**Date:** 2026-12-15  
**Status:** BLOCKED — scoped on 2026-12-15; resume after the aligned War
Machine port produces an accepted runtime certificate, not merely its now
specified Hazel-verifiable certificate shape
**Owner:** Joe (operator); technical driver to be assigned  
**Repos:** `futon3c` (Cascade Live generator and Agency records), `futon2`
(War Machine contracts and implementation), `futon4` (this mission), and the
Hazel verification substrate  
**Related:** `M-formal-arxana`, `M-self-representing-stack`, the War Machine
aligned Clojure build manifest, and `cascades/select-tasks-from-cascade-live`

**Lifecycle event, 2026-12-15:** `greenfield -> scoped -> blocked`. The
success conditions, boundary, fixtures, and completion order are stated
below. Joe directed that this mission resume when the WM Hazel specification
is in hand. The certificate schema and the first Hazel-to-Lean crosswalk now
exist; the remaining blocker is the absence of an accepted implementation
witness and runtime certificate that Cascade Live can consume.

## HEAD

### Operator-voice anchor

Joe, 2026-12-15:

> Cascade Live is itself another AIF "layer" just like WM/FUTON/TC.

and:

> [It] will know which tasks have been checked out, not based on sayso but on
> concrete details. E.g. you are clocked on to M-wm-wiring ergo it can't be
> completed.

### Claim

Cascade Live is a supervisory active-inference layer over development work.
It observes attributable work events, derives the current state of missions
and tasks, supports policies for choosing what to do next, and records the
outcome back into the same history. It does not obtain authority merely from
what Claude, Codex, Joe, or a page says.

A displayed state is valid only when it names its subject and predicate,
cites machine-readable evidence, records the evidence revision and time, and
fails closed when evidence is absent, contradictory, or stale.

### Principal invariant

Agents and people may append attributable events. They may not directly set a
task's derived state. In particular, `complete` is a conclusion over the
current event history, not a writable label.

An active mutating checkout is evidence that the checked-out task is not
complete:

```text
active-author-or-integrator-lease(task, seat, job, base-revision)
----------------------------------------------------------------
derived-state(task) = in-progress
derived-state(task) != complete
```

Read-only census work does not reopen a task. A reviewer checkout derives
`checking`, not `in-progress`. The role on a lease is therefore semantic.

### Boundary with the War Machine Clojure rebuild

This mission does not block the Hazel specification of the aligned War
Machine port. The WM build manifest and its Hazel result are produced by that
work. Cascade Live may later consume the pinned result as evidence about the
WM task; it does not duplicate or reinterpret the WM proof.

The correspondence preserves:

- the manifest revision that was checked;
- the verifier and verifier revision;
- the result and declared residuals;
- the time of the check; and
- the artifact revision to which the result applies.

It does not preserve a live operational claim indefinitely. Operational
standing additionally requires fresh runtime evidence under the declared
freshness rule.

#### Deferred stronger certification

The current Hazel-to-Lean crosswalk checks a directional correspondence: it
pins the Hazel room bytes and Lean revision, confirms that every named Lean
declaration exists, and prints every declared reduction. That prevents silent
drift and unnamed weakening, but it does not prove that a Hazel predicate is
logically equivalent to its Lean proposition.

A later strengthening may make a Hazel certificate generate Lean values or
proof terms, then ask Lean to check those terms. The idea-carrying step would
be explicit: the concrete finite Hazel witness inhabits the corresponding
Lean proposition under the printed reductions. Parsing, normalisation, and
serialization steps should remain collapsed into pinned transport facts.

This stronger bridge is useful for Cascade Live because a runtime certificate
could then carry both an executable Hazel result and a Lean-checked witness.
It is deferred: it is not a prerequisite for finishing the aligned Clojure
build, and this mission must not treat the present textual crosswalk as that
stronger proof.

### Interface signature

#### Input ports

| Name | Type | Source | Description |
|---|---|---|---|
| `task-events` | append-only `CascadeTaskEvent/v1` stream | Agency, git, checkers, reviewers, and runtime observers | leases, artifacts, checks, reviews, dependency changes, and observations |
| `wm-build-certificate` | `AlignedBuildCertificate/v1` plus `AlignedBuildResidualSnapshot/v1` | aligned WM build verifier | pinned alignment result and declared residual for the WM task |
| `selection-roster` | finite versioned set of evidenced pattern cascades | Cascade Live history and reviewed pattern library | task-selection policies eligible for outer-loop scoring |

#### Output ports

| Name | Type | Consumer | Description |
|---|---|---|---|
| `task-state-certificate` | `CascadeTaskStateCertificate/v1` | Cascade Live renderer and dispatch guard | derived task state, evidence boundary, violations, freshness, and residuals |
| `dispatch-decision` | `CascadeDispatchDecision/v1` | Agency dispatcher | allow/refuse with the selected task, policy, active leases, and reasons |
| `selection-observation` | `CascadeSelectionObservation/v1` | later outer-loop learning | selected policy, selected task, circumstances, enactment, and observed result |

#### Composition constraint

The WM input is accepted only when its authority pins, denominator digest,
artifact revision, and residual digest are present and internally agree. The
task-state output is specified by this mission, must be produced by the
deterministic snapshot builder, tested by the positive trace and every named
falsifier, and consumed without strengthening `specified`, `certified`, or
`operational` into one another. Those implementation and test references are
currently absent, which is part of this mission's declared blocked state.

### Existing breadcrumbs

The first implementation should reuse, then tighten:

- Agency job IDs, seats, start/done records, and stable handoff IDs;
- Cascade Live's task map, gap index, and source pins;
- the 22-row War Machine click checklist;
- existing Hazel row rooms and positive/falsifying snapshots;
- git commits and checker receipts; and
- the design-pattern cascades already evidenced as task-selection policies.

The current map notion `clear` means only "no indexed gaps of this kind". It
must not be treated as implemented, certified, complete, or operational.

## 1. IDENTIFY

### Gap

Cascade Live can currently render a locally clear gap class while the larger
machine remains stopped or unimplemented. Narrative and map states therefore
permit an invalid inference from "nothing is listed in this category" to
"the component works".

The missing object is a formal, inspectable derivation from concrete work
events to task state. Without it:

- an active task can appear complete;
- two workers can be dispatched to the same mutating task;
- a check against an old revision can certify a newer artifact;
- stale operational evidence can remain green;
- a local absence of gaps can masquerade as global readiness; and
- task selection can learn from authored labels rather than development
  history.

### Scope in

- An append-only task-event vocabulary.
- Typed leases for author, integrator, reviewer, and read-only work.
- Deterministic task-state derivation.
- Evidence identity, revision binding, freshness, and supersession.
- A finite selection-policy roster whose policies are evidenced pattern
  cascades.
- A Hazel or equivalent finite verifier for snapshots and falsifiers.
- A generated certificate consumed by Cascade Live and dispatch tooling.
- Explicit ingestion of the future WM port certificate.

### Scope out

- Re-proving the War Machine model or its Clojure port.
- Treating Cascade Live prose or colour as authority.
- Predicting completion dates.
- Assigning semantic confidence from an agent's identity alone.
- Solving retrieval quality or pattern mining inside this mission.
- Requiring every read-only inspection to acquire a mutating lease.

## 2. MAP — event and state vocabulary

### Task events

Every event has an event ID, task ID, event kind, actor or producer, time,
source revision, and provenance. Relevant event kinds include:

- `task/declared` — specification, dependencies, completion contract;
- `lease/opened` — seat, Agency job ID, role, base revision, expiry rule;
- `lease/heartbeat` — evidence that a bounded lease remains live;
- `lease/closed`, `lease/abandoned`, or `lease/revoked`;
- `artifact/committed` — repository, path set, and commit SHA;
- `check/reported` — checker identity and revision, checked artifact SHA,
  result, and receipt;
- `review/reported` — reviewer, reviewed SHA, decision, and residuals;
- `runtime/observed` — named operation, input, result, artifact SHA, time;
- `task/reopened` — cause and evidence invalidated;
- `task/superseded` — replacement task and preservation declaration; and
- `dependency/changed` — changed prerequisite and affected task.

Stable Agency job ID and stable handoff ID deduplicate repeated delivery of
the same work. A repeated message is not a second event unless it has a new
event identity and represents a new occurrence.

### Derived task states

The initial finite state vocabulary is:

```text
declared -> ready -> checked-out -> submitted -> checking -> complete
                       |              |             |
                       +-> blocked    +-> blocked   +-> reopened
                       +-> abandoned

any state -> superseded
missing or contradictory evidence -> unknown
expired evidence -> stale
```

The names describe evidence standing, not sentiment. A page may render them
with colours, but colour has no semantic authority.

### Completion rule

A task derives `complete` exactly when all required conditions hold:

```text
dependencies complete
and no active mutating lease
and candidate artifact pinned
and required checks passed on that exact artifact
and required review accepted that exact artifact
and declared residuals satisfy the task contract
and no later event reopened, invalidated, or superseded it
```

If the task's contract requires operation, a fresh runtime receipt on the
same artifact is an additional conjunct. Missing duration or evidence is
`unknown`, never zero or implicitly successful.

### Local map predicates

Local predicates remain useful but are named by scope:

- `gap-class-empty(task, class)`;
- `mapped(task)`;
- `specified(task)`;
- `implemented(task)`;
- `tested(task)`;
- `certified(task)`; and
- `operational(task, freshness-window)`.

No implication from `gap-class-empty` to any later predicate is admitted
without an explicit rule and evidence.

## 3. DERIVE — Cascade Live as an AIF layer

### Generative-model reading

- **Hidden state:** actual maturity, obstruction, and dependency condition of
  each task.
- **Observations:** leases, commits, checks, reviews, dependency changes, and
  runtime receipts.
- **Policies:** evidenced pattern cascades for selecting and dispatching a
  task, requesting evidence, checking, reopening, revoking, or accepting.
- **Preferences:** truthful state, no conflicting mutating assignment, fresh
  and reproducible evidence, bounded residuals, and completed dependencies.
- **Transition model:** learned or declared effects of work and selection
  policies on task state.
- **Precision:** reliability of evidence channels in their declared scope,
  never personal prestige.

The outer loop selects a task-selection policy, not an unevidenced task
directly. A selection policy earns membership in the finite roster when the
history records that work was selected through that pattern cascade, under
stated circumstances, with an observed result.

### Data flow

```text
append-only task events
        |
        v
deterministic snapshot builder
        |
        v
Hazel/logic validation plus falsifiers
        |
        v
derived task-state certificate
        |                     \
        v                      v
Cascade Live rendering     dispatch guard
```

The renderer consumes the certificate. It never silently strengthens it.
The dispatch guard refuses a second incompatible lease and records the
refusal as another observation.

## 4. VERIFY — bounded fixtures and falsifiers

### Positive fixture

For `M-wm-wiring`, construct a trace with declared dependencies, one author
lease, committed artifacts, a closed lease, successful checks on the same
SHA, review on that SHA, and the required runtime receipt. The derived states
must progress in order and finish at `complete`.

### Required falsifiers

Each adversarial trace changes one relevant fact and must be refused:

1. **Active checkout:** an author lease remains active; `complete` is false.
2. **Conflicting checkout:** a second mutating lease is requested; dispatch is
   refused or the task derives a conflict, never ordinary completion.
3. **Wrong revision:** the check passed on an earlier SHA.
4. **Stale operation:** the runtime receipt is outside its freshness window.
5. **Missing dependency:** a prerequisite is not complete.
6. **Forged green label:** prose says complete but no evidence events do.
7. **Local/global confusion:** a gap class is empty while another required
   class remains open.
8. **Reopened work:** a later counterexample invalidates an earlier result.
9. **Duplicate delivery:** the same job and handoff are delivered twice; they
   count once.
10. **WM boundary mismatch:** a valid Hazel result names a different manifest
    or artifact revision.

The conforming trace must yield zero violations. Each falsifier must be
caught by the intended invariant rather than accidentally by an unrelated
one.

## 5. INSTANTIATE — completion order

1. Freeze the event and evidence schemas with worked EDN examples.
2. Build the deterministic snapshot function.
3. Encode completion, lease, revision, freshness, and dependency invariants
   in Hazel or the established logic substrate.
4. Run the positive fixture and one falsifier per invariant.
5. Emit a versioned task-state certificate.
6. Make dispatch consult the certificate before opening a mutating lease.
7. Make Cascade Live render the certificate and expose its provenance.
8. Add the WM port certificate as a pinned input when that Hazel spec exists.
9. Only then replace ambiguous visible `clear` states with scoped predicates.

The earlier implementation is a breadcrumb for behaviour and sequencing, not
an authority. Existing job receipts, checklists, rooms, maps, and selection
history should be adapted rather than discarded.

## 6. DOCUMENT — visible contract

For every rendered task state, Cascade Live must show or link to:

- the exact predicate being claimed;
- the certificate and schema version;
- the event-history boundary or digest;
- source and artifact revisions;
- check and review receipts;
- freshness time and expiry, when applicable;
- active leases and their roles; and
- declared residuals.

The page must distinguish “no indexed gaps of this kind” from “complete” in
words, not only colour. When the certificate is missing, unreadable, stale, or
contradictory, the visible result is correspondingly unknown, stale, or
blocked.

## Declared residuals

- The exact storage substrate for task events is not selected here.
- Lease duration and heartbeat policy remain to be chosen per work class.
- The first finite roster of task-selection cascades remains to be compiled
  from observed history.
- Retrieval and improvement of patterns are shared implementation concerns,
  not completion conditions for this formal semantics.
- Cascade Live does not yet consume a WM runtime certificate. The schema,
  executable Hazel rooms, and versioned Hazel-to-Lean crosswalk exist, but
  their witness ledger still has zero accepted implementation witnesses.
- Generating Lean values or proof terms from Hazel witnesses is a deferred
  strengthening, not a prerequisite for the aligned Clojure build.
- This mission specifies the contract; it does not claim the current Cascade
  Live generator or dispatcher satisfies it.
