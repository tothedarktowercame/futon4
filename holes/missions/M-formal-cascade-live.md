# M-formal-cascade-live — evidence-derived development state

**Date:** 2026-12-15  
**Status:** CLOSED — COMPLETE — the
authoritative bootstrap fixture, 14 criterion checks, adversarial plants, and
inspectable projection pass. The authority packet is durable, the public
producer and admission boundary have executable checks, specification history
is browsable through typed transformations, and the five-move public walkthrough
passes in Playwright. The missing accepted WM runtime certificate keeps that
hall nonconformant; it does not make this mission incomplete.
**Maturity:** `:active` — next steps and concrete evidence both exist; the
system dynamics and synchronisation costs remain under test
**Phase:** DOCUMENT — INSTANTIATE completed the bounded working model. The
construction and argument/design closure have formal witnesses and named
falsifiers; the War Machine case remains honestly nonconformant, while
effectiveness, probability, and benefit remain evidence obligations rather
than being promoted by completion.
**Owner:** Joe (operator); technical driver to be assigned  
**Repos:** `futon3c` (Cascade Live generator and Agency records), `futon2`
(War Machine contracts and implementation), `futon4` (this mission), and the
Hazel verification substrate  
**Related:** `M-formal-arxana`, `M-self-representing-stack`,
`futon3c/holes/missions/M-cascade-live-causal.md`,
`mathlib4/DarkTower/BusinessModels/BenefitShape.lean`, the War Machine aligned
Clojure build manifest, and `cascades/select-tasks-from-cascade-live`

**Lifecycle event, 2026-12-15:** `greenfield -> scoped -> blocked`. The
success conditions, boundary, fixtures, and completion order are stated
below. Joe directed that this mission resume when the WM Hazel specification
is in hand. The certificate schema and the first Hazel-to-Lean crosswalk now
exist; the remaining blocker is the absence of an accepted implementation
witness and runtime certificate that Cascade Live can consume.

**Lifecycle event, 2026-12-16:** `blocked -> active`. Joe narrowed the first
completion target to a maintained registry of FUTON halls and supplied the
first desynchronisation case: Cascade Live's War Machine layer read as done
while the separate aligned WM Hazel layer was still being built and checked
against implementation. The certificate remains a hall-local completion
dependency. It is no longer a reason to postpone the registry that makes the
disagreement visible.

**Lifecycle event, 2026-12-16:** `active -> complete (working model)`. The
fixture `instantiate-working-model-v1.json` satisfies all fourteen declared
completion criteria under `verify_instantiate_working_model.py`; fourteen
adversarial plants are rejected. `build_demo.py` derives
`formal-cascade-live-demo.html` from the append-only registry, verified
room/mission/benefit alignment, hygiene projection, and the same instantiate
fixture. Completion is the bootstrap working model only: it neither converts
the WM holder's failed denominator into conformance nor establishes empirical
benefits or probabilities.

**Lifecycle event, 2026-12-16:** `complete (working model) -> active`. Closure
review found solvable in-scope tensions rather than work to export to a
successor mission. The working model remains a completed and verified
milestone, but the mission continues through durable check-in, clean-checkout
reproduction, operational ingestion/admission evidence, publication gates,
and a coherent UI for browsing earlier specification states through the
already-defined transformation language. Benefit truth, empirical effect,
probability, and governance authority remain distinct evidence questions and
must not be forced green merely to close the build.

**Lifecycle event, 2026-12-16:** `active -> complete`. The authority packet was
checked in and reproduced; the public producer renders the append-only registry,
typed specification transformations, proposal refusal, benefit admission, and
bounded counterfactual; a supported source change invalidates the cache and runs
the producer; and the atomic dispatch guard refuses a second incompatible
mutating lease. The independent public smoke test, outside page verifier, and
five-move Playwright walkthrough pass. Empirical benefit, probability, affected-
party, governance, and War Machine conformance standings remain honestly open.

**Semantic extension, 2026-12-17:** The first abstract admission kernel is
proved in `mathlib4/DarkTower/CascadeLive/Admission.lean` and described in
`holes/missions/M-formal-cascade-live/cascade-live-semantics-v0.md`.  An
admission constructively retains both a named hole-to-mission witness and a
named mission-to-benefit witness; Lean proves that a mission lacking either
relation cannot be admitted.  This does not reopen the completed working-model
milestone.  Correspondence between the formal constructor and every live
mutating checkout is the next, explicitly open, semantic obligation.

**Admission trace VERIFY, 2026-12-17:**
`futon3c.logic.cascade-live-admission-invariants` now states that
correspondence as an offline core.logic/pldb design: admission retains hole,
benefit and source-pin evidence; independent review precedes admission; the
surface exposes the admitted evidence ID; and a mutating checkout names that
same admission.  A conforming trace is clean and six isolated adversarial
traces are caught.  This is a verified design, not live-harness conformance.
Future work must also improve `futon3c/holes/missions/M-autoclock-in.md` so an
automatic clock promotion can retain and expose the admission evidence ID.
That autoclock-in change is deliberately not part of this VERIFY slice.

## HEAD

### Operator-voice anchor

Joe, 2026-12-15:

> Cascade Live is itself another AIF "layer" just like WM/FUTON/TC.

and:

> [It] will know which tasks have been checked out, not based on sayso but on
> concrete details. E.g. you are clocked on to M-wm-wiring ergo it can't be
> completed.

Joe, 2026-12-16:

> all we need to do here is to create a kind of registry [of] FUTON halls
> and keep it up to date

and, retaining the interactive-fiction/MUD origin:

> the different levels would have rooms inside of them and the rooms would
> have some kinds of completion criteria and all of those were going to be
> specified in Hazel

and as the benefits question the first implementation must expose rather
than silently settle:

> what about not working on anything unless we see the benefit of doing so,
> unless we've already kind of reasoned about the benefit of doing so?

### Claim

Cascade Live is a supervisory active-inference layer over development work.
It observes attributable work events, derives the current state of missions
and tasks, supports policies for choosing what to do next, and records the
outcome back into the same history. It does not obtain authority merely from
what Claude, Codex, Joe, or a page says.

A displayed state is valid only when it names its subject and predicate,
cites machine-readable evidence, records the evidence revision and time, and
fails closed when evidence is absent, contradictory, or stale.

Its first concrete object is a **registry of FUTON halls**. A hall is one
named layer or working collective (for example War Machine, FUTON, Triangle
Cubed) with rooms, authorities, current evidence standing, and declared
benefit relations. Rooms are inspectable work contexts with completion
contracts; they are not decorative boxes. A hall's displayed state is derived
from its registered rooms and evidence, not copied from an older Cascade Live
map.

The MUD/wizard metaphor is retained as an extension operation: a person or
agent may propose a new room, but the proposal must name its hall, purpose,
completion contract, evidence holders, provenance, and benefit hypothesis.
Who may create or alter rooms is deliberately not settled by this mission.
A room proposal cannot make the room complete by saying so.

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
| `admission-evidence` | `CascadeAdmissionEvidence/v1` | co-admission constructor plus independent reviewer | named hole and benefit witnesses, source pins, author, reviewer, and admission identity |
| `checkout-observations` | `CascadeCheckoutObservation/v1` | Agency clock lineage; later the upgraded autoclock-in path | mutating checkout identity joined to mission and admission evidence ID |

#### Output ports

| Name | Type | Consumer | Description |
|---|---|---|---|
| `task-state-certificate` | `CascadeTaskStateCertificate/v1` | Cascade Live renderer and dispatch guard | derived task state, evidence boundary, violations, freshness, and residuals |
| `dispatch-decision` | `CascadeDispatchDecision/v1` | Agency dispatcher | allow/refuse with the selected task, policy, active leases, and reasons |
| `selection-observation` | `CascadeSelectionObservation/v1` | later outer-loop learning | selected policy, selected task, circumstances, enactment, and observed result |
| `admission-surface-validation` | `CascadeAdmissionSurfaceValidation/v1` | Cascade Live renderer and dispatch correspondence gate | typed absent ports or invariant violations against the pinned published authority |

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

The live motivating case is stronger than an abstract stale label. Cascade
Live's earlier War Machine rooms and the newer aligned WM Hazel layer evolved
as separate authorities. The former could visually read as done while the
latter still had open specification-to-implementation correspondence work.
That is a registry failure: two objects claimed to describe one hall, with no
maintained relation saying which was current or what evidence would reconcile
them.

Joe's account identifies five connected gaps at the mission-lifecycle
`IDENTIFY` level:

1. **Cross-layer desynchronisation.** Formal projections, Hazel
   specifications, implementations, and current work can disagree without a
   registry exposing the disagreement. The War Machine is the first case;
   the risk applies across FUTON.
2. **Mission invisibility.** Many missions exist, but there is no simple
   inspectable view of which are live, what they depend on, or how they relate
   to the map.
3. **Room/mission ambiguity.** A room is not identical to a mission or a
   hole. It is a context containing zero or more holes and zero or more
   missions that may be taken on there; those relations are not presently
   bookkept.
4. **Benefit invisibility.** Existing mission review has found that most
   missions state some benefit, and a formal account of benefits exists, but
   the map does not expose who may benefit, by what mechanism, with what
   evidence, or at what risk.
5. **No work-admission warrant.** Checking work in or out is not presently
   guarded by a compact record connecting the proposed work to its room,
   mission, evidence need, and benefit hypothesis. The test warrant registry
   supplies an architectural analogy, not yet an implementation specification.

The corresponding asset is that the pieces are mostly present: mission
documents, reviewed benefit statements, formal benefit concepts, Hazel
specifications, work and test receipts, and an existing warrant-registry
pattern. The primary problem is their missing correspondence layer, not a
need to invent all of them again.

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
- A versioned registry of FUTON halls, their rooms, authority bindings, and
  current evidence-derived standing.
- Room proposals (the wizard operation) with provenance and a completion
  contract; permissions management is deferred.
- A benefit-admission field that names intended beneficiary, mechanism,
  possible harm, evidence standing, and residual unknowns before ordinary
  planned work is treated as justified.
- A minimal work-admission warrant connecting a proposed checkout to a hall,
  room, mission, benefit hypothesis, and evidence need.

### Scope out

- Re-proving the War Machine model or its Clojure port.
- Treating Cascade Live prose or colour as authority.
- Predicting completion dates.
- Assigning semantic confidence from an agent's identity alone.
- Solving retrieval quality or pattern mining inside this mission.
- Requiring every read-only inspection to acquire a mutating lease.
- Defining a general permissions or identity-management system for wizards.

## 2. MAP — what is being formalised

MAP here is not a second list of assets and not yet a choice of architecture.
It asks what process the existing assets already formalise, where their
subjects overlap, and what further iteration would make visible that is not
visible now.

### Object of the formalisation

Cascade Live formalises the **publicly inspectable state of possible and
ongoing work**. Its object is not “all development” but a finite set of
relations:

```text
hall contains room
room exposes hole
room offers mission
mission addresses hole
person-or-agent checks out mission/work item
work event changes evidenced mission standing
mission proposes benefit through a named mechanism
evidence changes the standing of that benefit claim
campaign coordinates missions around one shared standard
```

The system must answer four questions without reading a narrative colour as a
fact:

1. What work is available here, and why is it considered a real problem?
2. What work has been taken on, by whom or what process, and against which
   revision?
3. What work is complete under its declared contract, and what remains merely
   proposed, locally clear, or unknown?
4. What benefit is expected from availability, uptake, or completion; for
   whom; by what causal mechanism; and with what evidence or counterevidence?

This makes visibility itself a formal relation. A mission document may state
a gap and benefit; Cascade Live records how that mission is situated, whether
work on it is available or checked out, and which evidence supports each
displayed standing.

### Existing formalisations and their boundary

The survey found three relevant, non-interchangeable formalisations:

| Existing object | What it already formalises | Boundary exposed by this mission |
|---|---|---|
| Futonic mission lifecycle | `HEAD` preserves the operator's live problem-shape; `IDENTIFY` tests whether the discrepancy is real; `MAP` surveys facts; later phases move through design, argument, verification, action, and durable learning | It is primarily one mission's procedural spine; it does not by itself provide a live cross-mission view of rooms, checkouts, correspondence, or benefit standing |
| Campaign lifecycle | A temporary institution coordinating several missions around a shared standard no one mission can own; it explicitly records membership, cross-mission dependencies, and dissolution | It coordinates a selected cluster but is not the persistent registry of every hall, room, mission, and current work relation |
| War Machine alignment | Three nested loops: selection across missions, lifecycle progression at mission grain, and an inner flight for one work item; it already reads mission phase for doability | The alignment document records that mission-document ingestion and a genuine MAP/epistemic action are not yet live; selection and execution therefore cannot supply the whole visibility model |

These are ready conceptual and partially implemented substrates. The missing
work is a correspondence layer that keeps their identifiers, revisions,
states, and evidential meanings aligned and projects the result for inspection.

### Problem formation, not backlog decoration

`HEAD` and `IDENTIFY` already resist treating every desire as inevitable
work: operator experience is preserved, the actual/ideal discrepancy is named,
and a human agrees that the gap and scope are real. In the Bergsonian register
Joe proposes, this is a practice of problem creation or invention: constructing
the problem faithfully enough that a solution becomes constrained by it,
rather than selecting a ready-made answer from an arbitrary backlog.

For this MAP, that is a hypothesis to examine rather than a settled historical
or philosophical claim. The operational question is testable: does exposing
the gap, alternatives, benefit mechanism, and counterevidence before checkout
produce different work choices from exposing a bare mission title and status?
The demo should retain both traces so that any claimed improvement can be
inspected rather than presumed.

### Two alignments and the “try harder” failure

The mission lifecycle and Cascade Live address related but distinct alignment
problems:

1. **Agent–operator alignment:** the mission makes the operator's problem,
   scope, criteria, and evidence expectations inspectable to agents. This can
   prevent undirected persistence and coordinate work toward the operator's
   stated end.
2. **Work–world alignment:** Cascade Live must expose whether that stated end
   corresponds to an evidenced real-world problem and a plausible benefit for
   affected people. Agreement with the operator does not establish this.

Without the first, the default policy becomes Joe's **try-harder heuristic**:
failure prompts more attempts, more effort, or more agents without revisiting
the problem formulation. Missions interrupt this by preserving the gap,
criteria, alternatives, and evidence across attempts. Without the second, a
perfectly coordinated mission can still pursue a misconceived problem, serve
only the operator's interest, externalise harm, or enact a bad actor's goal.

Accordingly, Cascade Live must never derive `beneficial` from `operator-aligned`,
`checked-out`, `complete`, or `successful`. These predicates may coexist with
`:unassessed`, `:contested`, `:refuted`, or a recorded harm. Completion answers
whether the declared work contract was met; benefit standing answers a
different, revisable question about consequences and affected parties.

The first falsifier for this boundary is a mission whose agent follows the
operator's instructions exactly and satisfies every completion check, while
the benefit record lacks evidence for the problem, names a materially affected
party who is not the operator, and carries an unresolved harm. Task completion
must remain true and benefit standing must remain unwarranted or contested.

### Measured baseline: activity and harness alignment

The public [Hyperreal Enterprises log
study](https://hyperreal.enterprises/xiaoxiang-report-example.html) is useful
MAP evidence for the present state of practice. Its example run reports 266
operator turns across 253 log files and seven gaps of at least six hours that
contained agent activity: approximately 2.36 billion of 10.14 billion logged
tokens, or 23 percent. The chart deliberately says that a typing gap is not
proof the operator was absent. The accompanying 小象 page also reports that
its word-based intent classifier is weak (28.8 percent accuracy, macro-F1
0.12) and labels its own readings as often wrong.

Those measurements can expose cost, unattended activity, credential exposure,
request mix, and candidate harness-level misalignment. Joe's interpretation
adds the important qualitative classes: requested work delivered, requested
work omitted, and agent-invented work that consumed effort without being
asked for. Their immediate losses can be expressed in tokens, elapsed time,
rework, or operator frustration.

They do **not** establish that the operator specified the right work, that a
completed request addresses a real problem, or that its consequences are
beneficial. Token use is therefore an activity/cost observation, never a
benefit proxy. Low waste can accompany trivial or harmful work; high token use
can accompany valuable investigation. Intent agreement can improve harness
alignment while leaving work–world alignment untouched.

The demo should keep four evidential levels distinct:

| Level | Question | Example evidence | Invalid strengthening |
|---|---|---|---|
| Activity/cost | What resources and exposure occurred? | tokens, elapsed time, unattended gaps, credentials | “many/few tokens” ⇒ valuable |
| Harness alignment | Did execution correspond to the operator's request? | request/delivery correspondence, omissions, unsolicited artifacts, rework | requested ⇒ worthwhile |
| Problem alignment | Does the work address an evidenced real-world problem? | gap evidence, affected-party accounts, counterexamples, alternatives | operator says so ⇒ problem exists |
| Benefit alignment | What outcomes may follow, for whom, with what probability and harm? | causal mechanism, outcome evidence, uncertainty, counterevidence, distribution across affected parties | intended or completed ⇒ beneficial |

“Greatest benefit” is not introduced as a single unquestioned score. Before
optimisation, the model must preserve plural affected parties, benefit and harm
dimensions, uncertainty, and contestation. A later probability-of-bloom model
may compare policies over that typed outcome space; Cascade Live's first duty
is to stop the lower levels silently impersonating the higher ones.

### Ready versus missing

| Ready — reuse and bind | Missing — actual work of this mission |
|---|---|
| Mission files with `HEAD`, phase sections, gaps, criteria, sources, and often benefits | A canonical parser/registry relation from halls and rooms to their holes and zero-or-more missions |
| Campaign membership and escrow vocabulary for cross-mission standards | A persistent view spanning ordinary missions and campaign membership without conflating them |
| War Machine phase-doability, selection concepts, work flights, receipts, and mission-registry code | Mission-grain ingestion plus available/checked-out/completed relations derived from exact events and revisions |
| Hazel specifications and the WM lifecycle alignment | Checked correspondence among specification, implementation, work state, and Cascade Live projection |
| Reviewed mission-benefit material and formal benefit concepts | A selected canonical benefit holder plus bindings from mission claims to beneficiary, mechanism, evidence, harm, and standing |
| Existing test-warrant discipline | A tested work-admission warrant and a comparison showing whether it improves selection or merely adds paperwork |
| Hyperreal's local log reader and gap/token plot | Typed separation of activity cost, request correspondence, problem evidence, and benefit evidence; no inference from token economy to value |

The further iteration is beneficial only if it changes at least one inspectable
failure: it detects a real desynchronisation, prevents or exposes conflicting
work, makes a missing benefit mechanism visible, or changes a work-selection
decision for a stated reason. A prettier map alone does not pass.

### MAP survey questions

1. Which mission, campaign, registry, and receipt identifiers already share a
   stable join key, and where would correspondence currently be heuristic?
2. Which reviewed benefit corpus and formal benefit model can serve as the
   first canonical holder without translating away their distinctions?
3. Does the live War Machine expose mission availability and checkout as
   durable events, or only infer them inside a run?
4. What is the smallest real case in which a work-admission warrant changes a
   decision, and what is its no-warrant counterfactual?
5. Does the current Cascade Live source have enough provenance to reproduce
   the War Machine false-done case exactly, or must the first fixture bind an
   archived projection?
6. Which evidence can challenge an operator's problem formulation or benefit
   claim, and how are affected parties represented without pretending that
   the software registry speaks for them?
7. Can the Hyperreal log corpus supply a real paired case—similar resource use
   but different request correspondence, or similar request correspondence but
   different benefit standing—without retrofitting outcome labels?

### MAP exit record — 2026-12-16

The survey answers are sufficient to enter DERIVE, including answers that
identify a bounded unknown rather than inventing a fact:

1. Mission IDs are the strongest existing join key, but there is no universal
   stable key spanning rooms, holes, campaigns, benefit claims, receipts, and
   projections. Joins outside a mission's own records are presently partial or
   heuristic; the correspondence registry must mint or bind them explicitly.
2. Reviewed mission-benefit material and formal benefit concepts both exist,
   but no canonical holder has yet been selected for this demo. DERIVE must
   define a holder interface without silently choosing or flattening one.
3. FUTON has mission-registry, phase-doability, selection, job, and receipt
   machinery, but availability and checkout are not yet one durable relation
   projected consistently into Cascade Live. The active lease/event ledger is
   therefore a required bridge, not a replacement for those systems.
4. No real work-admission counterfactual has yet been measured. The first
   experiment will use a recorded case and compare advisory warrant versus no
   warrant; refusal is not justified by MAP evidence.
5. The current projection and the newer WM Hazel sources establish the class
   of desynchronisation, but an exact archived false-done projection still
   needs to be pinned before it can serve as the reproducible fixture.
6. Problem evidence, affected-party accounts, counterevidence, harms, and
   contestation are the required challenge channels. The registry records and
   attributes them; it does not claim to represent or speak for affected
   parties merely by naming them.
7. The Hyperreal corpus is a candidate source for a paired case, but no such
   pair is yet labelled. It remains a measurement task with a no-retrofitting
   constraint, not evidence already obtained.

**MAP exit finding:** the ready-versus-missing table is complete enough to
constrain a solution. The design must add correspondence, derivation, and
projection over existing systems. It must not build another mission lifecycle,
replace the War Machine, infer benefit from cost, or make an unevidenced
work-refusal policy. External probability-of-bloom literature belongs in the
Mozilla proposal research, not on this mission's critical path.

### Event and state vocabulary

### FUTON halls registry

The minimal registry row is:

```clojure
{:hall/id              :war-machine
 :hall/purpose         "one sentence"
 :hall/spec-holder     {:kind :hazel :revision "..."}
 :hall/implementation  {:kind :git :revision "..."}
 :hall/projection      {:kind :cascade-live :revision "..."}
 :hall/rooms           [:wm/aligned-build ...]
 :hall/benefits        [:benefit/inspectable-development ...]
 :hall/state           :derived
 :hall/evidence-boundary "digest-or-revision"}
```

Every holder is independently versioned. Equality of names is not
correspondence. A hall is `unknown` or `desynchronised` when its registered
specification, implementation, and projection do not have a current checked
relation. In particular, a stale projection cannot outvote an open Hazel
room.

The initial hall registry is finite and explicit. At minimum it contains the
War Machine, FUTON/Cascade Live itself, and Triangle Cubed when a consented or
public institutional object exists. Adding a hall or proposing a room is an
append-only `hall/declared` or `room/proposed` event; updating a holder appends
a new binding and supersedes the earlier one without erasing it.

### Benefit admission

The benefits field is not a score pasted onto a mission. Each proposed
ordinary work room records:

```clojure
{:benefit/id          :benefit/...
 :problem-evidence    [...]
 :beneficiary         :stakeholder/...
 :affected-parties    [...]
 :mechanism           :capability/...
 :standing            :unassessed | :hypothesised | :warranted | :observed | :unwarranted | :contested | :refuted
 :possible-harms      [...]
 :counterevidence     [...]
 :evidence            [...]
 :unknowns            [...]}
```

The first policy to test is: planned feature work is not admitted silently
when its benefit standing is `:unassessed`. It must at least state a
beneficiary and causal mechanism. This is a hypothesis-registration guard,
not proof that the benefit will occur. Incident response, maintenance,
operator-directed exploration, and work needed to measure an unknown remain
possible, but their exception kind is explicit and reviewable. Whether the
guard becomes stricter is an empirical design question for the Triangle
Cubed/working-collective demo.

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
- `hall/declared` and `hall/holder-bound` — create a hall and bind a versioned
  specification, implementation, projection, or evidence authority;
- `room/proposed` — the wizard operation with completion and benefit
  contracts, without deciding its permissions regime; and
- `benefit/assessed` — change a benefit's standing while retaining the
  assessment source and prior standing.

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

### Derivation from IDENTIFY and MAP

The solution follows from the conjunction of the gap and the survey:

```text
IDENTIFY: related holders drift and their work/benefit relations are invisible
+ MAP: the lifecycle, campaign, selection, receipts, Hazel, and telemetry exist
--------------------------------------------------------------------------
DERIVE: bind those holders in one typed registry, derive scoped standings from
        append-only evidence, and project the derivation for inspection
```

This yields four components rather than a new end-to-end system:

1. **Correspondence registry.** Authored declarations for halls, rooms, holes,
   missions, campaigns, source holders, and benefit claims, each with stable
   identity, revision, provenance, and explicit relations.
2. **Evidence ledger.** Append-only work, lease, artifact, check, review,
   runtime, problem, benefit, harm, and contestation observations. Existing
   producers are adapted; the ledger does not reinterpret their payloads.
3. **Deterministic projector.** A pure snapshot function derives scoped work
   and benefit standings at a named evidence boundary, emitting reasons,
   unknowns, conflicts, and source digests as a certificate.
4. **Cascade Live view and advisory admission comparison.** The view renders
   the certificate and its provenance. A first warrant experiment compares
   work selection with and without visible problem/benefit fields; it records
   the difference but does not yet refuse ordinary work globally.

### Entity and relation design

The minimum entities are `Hall`, `Room`, `Hole`, `Mission`, `Campaign`,
`SourceHolder`, `StructuralComponent`, `Consumer`, `WorkItem`, `Lease`,
`Evidence`, `UseReceipt`, `ConformanceReceipt`, `DesignUseReceipt`,
`Explanation`, `CapabilityClaim`, `LearningReceipt`, `BenefitClaim`, and
`DerivedSnapshot`. Authored entities state claims; ingested entities preserve
external records; derived entities state only what the projector can establish
at its evidence boundary.

Common binary relations remain binary: `hall/contains-room`,
`room/exposes-hole`, `room/offers-mission`, `mission/addresses-hole`, and
`mission/member-of-campaign`. Components additionally distinguish
`component/offered-to-consumer`, `consumer/used-component`, and
`use/conforms-to-specification`. The explanation bridge adds
`artifact/implements-design`, `design/used-in-work`,
`explanation/explains-artifact`, and `learning/evidences-capability`. Genuinely
n-ary claims use records rather than
being decomposed misleadingly: a source correspondence binds subject,
predicate, holder kinds, revisions, checker, and receipt; a benefit assessment
binds mission, affected party, outcome, mechanism, evidence, assessor, time,
and standing.

### Derived standings and non-implications

The projector derives four separate families:

- activity/cost observations;
- harness correspondence (`requested`, `delivered`, `omitted`, `unsolicited`);
- problem standing (`unassessed`, `evidenced`, `contested`, `refuted`); and
- benefit standing (`unassessed`, `hypothesised`, `warranted`, `observed`,
  `unwarranted`, `contested`, `refuted`).

No family silently strengthens another. In particular:

```text
low-cost       != aligned
requested      != problem-evidenced
complete       != beneficial
operator-aligned != work-world-aligned
room-proposed  != room-complete
local-clear    != operational
```

### The inhabitation ladder: beyond implemented

The same structural failure recurs across Cascade Live, inbox zero, the test
registry, and other hygiene mechanisms. A feature can be carefully designed,
implemented, documented, and tested while no live consumer uses it. Its
patterns then describe good intentions rather than governing behaviour.

The repository survey supplies concrete instances rather than an analogy
alone:

- inbox-zero has live machinery and a scheduled sweeper path, but the bootstrap
  makes it configuration-gated with `FUTON3C_INBOX_ZERO_ENABLED` defaulting to
  false;
- `inbox-zero/promote-at-turn-end` records that the agent-chat hook does not
  cover Codex or Claude Code sessions, so those harnesses must not inherit a
  claim of coverage;
- the test registry has a running service and extensive tests, while the shared
  hygiene record preserves the earlier operational failure in which WM reviews
  received base SHAs but no warrant IDs and reran the author's tests; and
- the earlier Cascade Live projection could appear done while the current WM
  specification/implementation relation remained open.

Cascade Live therefore derives an **inhabitation ladder** independently for
every registered structural component:

```text
defined     source/specification exists at a pinned revision
available   a named live consumer can reach it
used        a fresh attributable use receipt exists
conformant  the observed use satisfies the pinned specification/check
effective   the intended local outcome is observed against a baseline
beneficial  the distinct work-world benefit claim has warranted/observed standing
```

Each rung requires its own evidence and implies none above it. In particular,
`defined != used`, `automated != observed`, `used != conformant`, and
`conformant != beneficial`. Absence of a receipt derives `unknown` or
`not-observed`, never “unused” unless the observation boundary is complete
enough to support that negative.

Automation helps only under an explicit closed-world boundary: if a machine's
action vocabulary names the available components and every action emits typed
receipts, then its use of those components is inspectable and constrainable.
Automation alone does not prove that every registered component is on the live
path. The War Machine's Lean specification, implementation correspondence,
and checks make this stronger than ordinary FUTON convention, but ongoing
alignment evidence is still required.

### Structural analogy: host above frame

The Teletype Adapter adds a `host` above Emacs's familiar
`frame -> window -> buffer` hierarchy. The host does not erase the lower-level
objects; it gives them a higher identity and projection boundary. Its documented
frame identity is a pair such as `(host-id, remote-frame-id)`, while ordinary
Emacs structure continues below it.

The useful design analogy is `hall -> room -> mission/work item`: a hall gives
rooms a stable higher context without pretending a room and mission are the
same object. The deeper lesson is evidential. A host-frame declaration proves
the projection is defined; live frame snapshots and input/output receipts show
that it is inhabited. Cascade Live must demand the analogous distinction for
its own rooms and for the hygiene components it displays.

### Hygiene-component observation contract

Every component registered for an automated or recurring role declares:

```clojure
{:component/id          :inbox-zero/turn-promotion
 :spec-holder           {:revision "..." :digest "..."}
 :consumers             [:agent-chat :codex-repl :claude-code]
 :cadence               {:kind :turn-end}
 :use-receipt-schema    :hygiene/use-v1
 :conformance-check     {:checker "..." :revision "..."}
 :freshness-window      "..."
 :intended-local-effect :repository-settled}
```

The evidence ledger ingests typed cadence, health, use, refusal, and outcome
receipts without converting their proxy metrics into benefit claims. Cascade
Live shows last observation, expected cadence, covered and uncovered consumers,
specification revision, conformance result, and intended-effect standing. A
missed cadence or uncovered consumer is a first-class observation for the War
Machine, not a footnote in the component's documentation.

### From pinned evidence to an owned surface

The test-warrant system supplies the relevant mechanism, but not because it
stores immutable records. Its useful loop is:

```text
register run
  -> bind warrant to a named subject
  -> consult currentness at the point of decision
  -> open revalidation when an incident or drift invalidates the claim
  -> close only with a newly bound warrant minted after the incident
```

The append-only binding preserves predecessors; `check-record!` asks whether
the bound successful run is still a warrant; the distinct currency check can
say that a failed run is unchanged without calling it a warrant; and the
revalidation queue prevents an old green record from closing a new incident.
Those distinctions are what make the registry operational rather than a box
of pinned specimens.

Cascade Live adopts the same shape for external holder observations:

```text
versioned holder observation
  -> bind to hall/component/claim subject
  -> projector checks currency at a named evidence cut
  -> projection or dispatch decision cites that exact observation
  -> drift opens revalidation; a later observation supersedes but does not erase
  -> local effect and benefit are assessed separately
```

A stored observation is therefore not yet a used surface. The projector emits
a `projection-use` receipt naming the observation, subject, evidence cut,
derived predicates, and which predicates changed or were explicitly confirmed.
A dispatch guard emits a corresponding `decision-use` receipt when the
observation permits, refuses, or redirects work. No receipt means “use not
observed”, not “used because the data was available”.

Surface standing follows the same ladder as other components:

```text
stored -> consulted -> decision-relevant -> effective -> beneficial
```

These are separate claims. A consultation that changes nothing may still be a
valid currency check; it is not evidence of local effect. A refusal may be an
effective safety outcome without establishing wider benefit. Conversely, a
versioning mandate earns continued maintenance only while a named consumer,
decision, or reviewable benefit hypothesis justifies it.

The ownership rule is consequently conditional. Every maintained ingestion
surface declares its consumer, decision point, review window, intended local
effect, and benefit/harm claim. At the review boundary, a surface stuck at
`stored`, or repeatedly `consulted` without a decision-relevant effect, must be
renewed by an explicit warrant or reduced/retired. Historical observations
remain readable; the stack disengages from maintaining an unused live seam.

### Minimum operating contract

Joe's 2026-12-16 formulation is captured as a structured observation in
[`M-formal-cascade-live/minimum-operating-contract-v1.edn`](M-formal-cascade-live/minimum-operating-contract-v1.edn).
It gives Cascade Live five independent obligations:

1. every governed work subject has a checked-in, versioned specification
   holder;
2. the bound specification has a currentness result at the decision's evidence
   cut;
3. ordinary mutating work cannot open without that current binding;
4. Cascade Live is the canonical place to resolve the specification, standing,
   evidence, residuals, and history; and
5. a supported source change produces and serves a fresh observation without a
   person running a rebuild command.

“No work without a specification” is therefore an admission invariant, not a
page-writing convention. Discovery, incident response, and specification
repair need typed exceptional modes because they may legitimately precede or
repair the ordinary specification. An untyped bypass would make the invariant
decorative.

The five obligations do not imply one another. A specification may be checked
in but stale; the JVM may be healthy while its cached projection is stale; a
current specification may be visible but never consulted by dispatch; and a
page may display a status that no admission boundary enforces.

The current liveness claim is consequently scoped as
`attempted-partial-current-unknown`. The recorded E1 checkpoint in
`M-cascade-live-causal` found a JVM watcher but had not yet demonstrated a real
source change producing and serving the required record union without manual
rebuilding. That is historical evidence, not a claim about today's process.
The next proof is one attributable supported-source change, automatic derived
record, canonical retrieval, and pinned cache/freshness identities.

### First four-component hygiene projection

The first executable registry is
[`M-formal-cascade-live/hygiene-pilot-registry-v1.json`](M-formal-cascade-live/hygiene-pilot-registry-v1.json).
It treats the test-warrant registry, inbox zero, Cascade Live liveness, and the
War Machine Hazel alignment as four instances of the same component contract.
The pure finite projector is
[`project_hygiene_pilot.py`](M-formal-cascade-live/project_hygiene_pilot.py).

At the pinned 2026-12-16 evidence cut it derives:

| component | defined | available | used | conformant | visible debt |
|---|---:|---:|---:|---:|---:|
| test-warrant registry | yes | yes | unknown/not observed | unknown | yes |
| inbox zero | yes | no (default-off gate) | not observed | unknown | yes |
| Cascade Live liveness | yes | current availability unknown | not observed | unknown | yes |
| WM Hazel alignment | yes | yes | yes, by this pilot | no | yes |

The projector does not infer operation from source presence. It verifies source
digests, keeps absent use/effect/benefit receipts unknown, and exposes every
declared issue as technical debt. The WM Hazel row is the first concrete use:
the pilot consumes its holder snapshot and visibly derives a failed conformance
standing rather than inheriting “done”.

Priority ranking is deliberately deferred. Giraffe can rank visible work
reasonably, but ranking before this inventory is current would optimise over a
field that omits its own hygiene debt. The pilot reports
`priority_ranking_ready = false` until visibility, currentness, local effect,
and benefit evidence are strong enough for a ranking claim.

### First append-only holder registry

The first inhabitable registry seam is
[`M-formal-cascade-live/cascade_registry.py`](M-formal-cascade-live/cascade_registry.py)
with seed ledger
[`registry-ledger-v1.jsonl`](M-formal-cascade-live/registry-ledger-v1.jsonl).
It deliberately retains only the warrant-registry mechanisms needed for this
slice:

- immutable holder revisions with content digests;
- append-only subject-to-revision bindings;
- observations that state conformance without changing the holder;
- use receipts naming the consumer and decision;
- currentness recomputed from the registered bytes;
- open revalidation incidents; and
- closure only with an observation later than the incident.

The War Machine hall is bound to the pinned 2026-12-16 Hazel alignment
snapshot as `known-nonconformant`. The associated observation is
`nonconformant`, and the hygiene pilot records a real use decision:
`refuse-complete-and-expose-conformance-debt`. Thus the defective revision is
neither discarded nor mistaken for authority. A repaired revision can later
register with `supersedes` and take a new binding; the old observation remains
available to explain the transition.

This settles the immediate disposal question narrowly: do not delete the
specific revision that already bears on a decision. No claim is made that the
entire historical Hazel directory deserves indefinite maintenance. Artefacts
that acquire neither a subject binding nor a use receipt remain candidates for
archival or removal under the surface-disengagement rule.

### Room evolution graph and archaeological standing

The registry now also carries an append-only typed graph. Nodes are halls,
rooms, holders, or other governed objects. A standing observation assigns
three independent axes:

```text
work:     open | closed | unknown
hygiene:  clean | dirty | unknown
forward:  current | frontier | archaeological | dropped
```

Thus “closed” no longer means “clean”, and neither means “bring this forward”.
A closed dirty room may remain archaeological because it explains a successor;
an unfinished room may be dropped because the programme no longer cares about
its terminal. Every retained archaeological node states a `retention_basis`.
Age alone is not a reason to preserve it.

Edges distinguish containment from evolution:

```text
contains
supersedes
refactors-to
merges-into      two or more sources, one target
enables          the room's “secret passage” to a next room
archives
abandons
```

The first real graph has three nodes. The War Machine hall contains the dirty,
open Hazel-alignment room. Its pinned nonconformance `enables` the frontier
realignment room: the defect is evidence that opens and supplies the next
work, rather than a file to erase. A future conformant holder can supersede the
defective revision while preserving this causal edge.

Archival and abandonment remain distinct. `archives` says the node is not on
the forward frontier but is retained for a named explanatory, evidential, or
reproducibility benefit. `abandons` says its terminal is no longer sought.
Either may permit removal of bulky derived artefacts; the registry retains the
small event and rationale needed to explain what happened.

### Atomic holder transitions

The upstream update boundary is specified by
[`holder-transition-v1.schema.json`](M-formal-cascade-live/holder-transition-v1.schema.json).
A Hazel change reaches the registry as one `holder-transition` event containing
the exact predecessor revision, new receipt path and digest, every checker
result (including failures), derived conformance standing, subject rebinding,
and the predecessor/successor graph edge.

`cascade_registry.py --apply-transaction FILE` takes an exclusive ledger lock,
replays and validates the predecessor while holding that lock, appends the
single event, calls `fsync`, and releases the lock. It refuses a stale
predecessor, reused revision, changed receipt digest, absent checker results,
unknown graph node, or invalid standing. Thus two workers cannot both advance
the same subject from the revision they happened to read earlier.

The registry self-test exercises this boundary through the real append path
against a temporary ledger: one transition advances the binding, and replaying
the same transition is refused with `transition-predecessor-mismatch`. The
test reports `atomic-appends=1 stale-refusals=1`; this checks the transaction
mechanism without manufacturing a second live Hazel revision.

Atomic does not mean “green only”. A checker failure is committed as
`nonconformant` or `check-failed`, so a live attempt remains evidence and can
open the next repair room. A digest or predecessor mismatch aborts because the
event would describe different bytes or history from those actually present.

Codex-23 received work job `invoke-1797389953544-58428-889cf374` to extend the
upstream producer and route one intentional Hazel update through this gate.
The packet confines edits to the futon2/Hazel producer lane plus one registry
transaction append, requires the exact predecessor
`2026-12-16/afe550a0`, preserves failed checks as live evidence, and requires a
stale-predecessor replay to refuse. Its result is live test data needing review,
not automatic acceptance of the Hazel layer.

### Authority roots and federation

The physically privileged Hazel home proposed by Codex-23 is useful, but its
scope is one FUTON installation rather than the whole federation. Each
installation has one canonical authority root and is the sole writer of
current bindings for objects whose home it is. Cascade Live remains the
currentness registry inside that installation. A canonical leaf is read-only
outside its release transaction; other local `.hz` files must be typed as
candidate, fixture, generated projection, historical evidence, or derived
cache and cannot establish currentness.

Federation does not merge authority roots. A peer FUTON may author its own
missions and specifications at its home installation. Another FUTON imports a
claim only as an immutable, digest-bound observation naming both the home
observation and the local import observation. Whether the local FUTON trusts,
displays, or uses it is a separate local decision. The peer cannot write the
local current binding, and copying its bytes locally does not make them local
authority. This lifts Agency's existing home-site routing principle from agent
execution to specification custody.

[`federated-authority-roots-v1.json`](M-formal-cascade-live/federated-authority-roots-v1.json)
records the contract, with `futon/ams-zone` as the observed local installation
and an explicitly hypothetical peer. Its WM canonical leaf remains
`proposed-not-created`: this design does not move Hazel files or pretend the
root already exists. [`verify_federated_authority_roots.py`](M-formal-cascade-live/verify_federated_authority_roots.py)
checks installation and root uniqueness, writer jurisdiction, pinned imports,
and the futon0 installation, futon3c federation, and futon4 registry bridges.
It rejects identity collision, shared roots, a peer claiming local writer
status, shadow authority, and an unbound import.

The installation can nevertheless be natively federated internally. Futon1b,
futon3c, and futon4 are typed producers rather than rival installation roots:
an installation manifest delegates a bounded namespace and authority type to
each component, while withholding the power to set installation currentness.
Every emitted claim carries its home installation, producer component, schema,
revision, digest, and home observation. Consequently a service may move to a
different process or host without changing who owns its claims. Cascade Live
alone selects the current local binding; importing a remote claim adds a local
import observation and an explicit local trust decision.

[`native-futon-federation-v1.json`](M-formal-cascade-live/native-futon-federation-v1.json)
instantiates this division for graph memory, Agency events, and mission
documents. Its example is illustrative rather than a claim about live routing.
[`verify_native_futon_federation.py`](M-formal-cascade-live/verify_native_futon_federation.py)
checks typed delegation and the claim envelope, and rejects duplicate component
identity, delegated currentness, missing provenance, missing local trust, and a
runtime component attempting to decide currentness.

### First room–mission–benefit alignment

[`wm-room-mission-benefit-v1.json`](M-formal-cascade-live/wm-room-mission-benefit-v1.json)
joins the live `room/wm-hazel-realignment` revision to this mission and to the
specific hypothesis `benefit/inspectable-current-wm-development`. The benefit
names its population, functioning, mechanism, counterfactual, and possible
harms. It also binds the existing `missions-reach-benefits` producer and Hazel
adapter manifest without enlarging their claim: that general holder checks
reachability to population capabilities; it does not show that this local
benefit has occurred.

[`verify_room_mission_benefit.py`](M-formal-cascade-live/verify_room_mission_benefit.py)
checks exact supplier bytes and the ordered dependency chain
`room/offers-mission -> mission/proposes-benefit -> benefit/uses-holder`.
Because the room is nonconformant and the benefit remains `hypothesised`, its
effect is `reviewable-not-admitted`. Plants prove that a missing mission edge,
incomplete benefit, false promotion, premature admission, or changed mission
is refused. This is the first concrete alignment, not yet a census of every
Hazel room or mission.

The spatial projection keeps two visual channels independent. A room with one
or more typed `room/offers-mission` relations is a diamond; a room without one
is a square. Colour continues to express holder standing: conformant green,
nonconformant red-hatched, check-failed amber, and unknown grey. Thus the live
WM realignment room is a red-hatched diamond: it offers a mission and remains
nonconformant. [`room-spatial-projection-v1.json`](M-formal-cascade-live/room-spatial-projection-v1.json)
records the rules and drill-down fields; its verifier checks that changing
standing changes colour but not shape, while removing the mission edge changes
shape but not colour.

### Interpersonal and exchange benefits

The TC layer already contains the ingredients for a reciprocal claim: `T02`
describes cubes acting as one another's design partners, while `B11` and `B12`
describe traceable handoffs and checkable co-authorship. The existing
mission-benefit invariant is intentionally weaker: it proves that an item
reaches a population capability, not that two parties exchanged anything or
that both gained.

[`tc-exchange-benefit-v1.json`](M-formal-cascade-live/tc-exchange-benefit-v1.json)
therefore treats a team-up as an act involving distinct holders. It requires a
typed outbound and return event, before/after standing capability for each
party, attribution and custody, participant confirmation, and a separate harm
assessment. This follows the pinned Lean definitions `BenefitShape.Benefits`
and `BenefitShape.Harms`: interaction is evidence of contact, not by itself a
benefit; “mutual” requires a separately evidenced strict gain for every named
party.

The first TC certificate is deliberately `remote`. It has two unfilled party
roles and a proposed reciprocal mechanism, but no real pair, exchange id,
event, capability comparison, or harm assessment. Cascade Live may display it
as a dashed reciprocal edge with a remote badge; it may not admit it or colour
it as realised. [`verify_exchange_benefit.py`](M-formal-cascade-live/verify_exchange_benefit.py)
checks that boundary and rejects one-party exchange, contact counted as
benefit, fabricated observation, observation without evidence, and admission
of a remote claim.

### From machine execution to human capability

Joe's earlier question—if machines can do mathematics, what is mathematics for
people?—becomes a technical requirement here. Faster solution is one possible
functioning, but it does not by itself show that a person or collective can
understand, explain, adapt, criticise, or extend the result. Cascade Live must
therefore preserve an evidential route from machine work to human capability:

```text
executed
  -> preserved      artifact and evidence survive at pinned identities
  -> validated      independent checks establish the claimed technical property
  -> correspondent  implementation is checked against a recorded design/spec
  -> traceable       decisions and design uses lead to exact implementation parts
  -> explainable     an account can answer how, why, and where the mechanism is used
  -> transferred     a named holder demonstrates a new outcome without replaying the aid
  -> lasting         the capability persists or supports further capability growth
```

This is not one monotone status bar. Each arrow is a claim with its own holder,
evidence, and possible refusal. A technically correct proof can be unexplained;
an explanation can be read without transferring capability; a learner can
exercise temporary access without gaining a lasting ability; a capability gain
for one holder can create danger or harm for another.

The existing Lean `BenefitShape` is the canonical formal starting point, not a
metaphor to rewrite. It distinguishes access from functioning, benefit from
mere exercise, present gain from lasting benefit, individual witnesses from
population-held capability, and a holder's capability gain from dangerous acts
enabled against others. The registry binds to those propositions and their
revisions; it does not replace them with a scalar “learning” or “good” score.

Likewise, the existing `M-cascade-live-causal` and DiagramProver work already
specify small open causal theories joining deliverables, mechanisms, evidence,
benefit ladders, and R1 beliefs. This mission supplies their missing structural
home and visibility contract. It must reuse their model/receipt discipline and
three-valued unknown rather than inventing a second causal formalism.

### Explanation and transfer receipts

An explanation is not established by the presence of prose. Its record binds:

```clojure
{:explanation/id       :...
 :artifact             {:revision "..." :region "..."}
 :design-source        {:revision "..." :claim "..."}
 :design-use-receipt   :...
 :mechanism-claims     [...]
 :audience             :holder/...
 :questions-answered   [...]
 :limits-and-unknowns  [...]
 :challenge-receipts   [...]}
```

A capability-transfer claim separately binds the holder's baseline, the
explanation or interaction, a later unaided demonstration, the outcome newly
available, the observation horizon, and counterevidence. Reading, copying, or
solving once with the machine remains `exercise-observed`; it becomes a
capability claim only when the holder can subsequently bring about something
that the baseline did not support. Population capability requires the stronger
population holder condition from `BenefitShape`, not one successful learner.

### Capability growth as a bootstrap path

A beneficial tipping point is representable without promising that it will
occur. A demonstrated capability may enable a later mission, explanation, or
capability-transfer experiment; the registry records that as an `enables`
edge, never as automatic propagation. Cascade Live can then show a finite
bootstrap chain such as:

```text
traceable implementation
  -> teachable explanation
  -> one witnessed capability transfer
  -> new holder can inspect or improve another component
  -> second independently evidenced transfer
```

Probability-of-bloom belongs later, when repeated transitions provide a basis
for probabilities. The present demo shows the typed states, causal hypotheses,
and observed transitions without fabricating rates from aspiration.

### Design decisions

- **IF** the existing systems already produce useful records, **HOWEVER** their
  identities and meanings drift across projections, **THEN** add a thin typed
  correspondence registry rather than another workflow engine, **BECAUSE** the
  failure is missing joins and derivations, not missing activity.
- **IF** work and benefit claims change over time, **HOWEVER** writable status
  labels erase why they changed, **THEN** retain append-only evidence and derive
  snapshots at explicit boundaries, **BECAUSE** the before/after causal account
  must remain reproducible.
- **IF** benefit visibility may improve selection, **HOWEVER** MAP has not shown
  that a warrant should block work, **THEN** make the first warrant advisory and
  run a recorded counterfactual, **BECAUSE** imposing a refusal before evidence
  would repeat the problem this mission criticises.
- **IF** affected parties may challenge an operator's framing, **HOWEVER** a
  registry cannot manufacture their voice, **THEN** represent attributable
  accounts, absences, contestation, and counterevidence explicitly, **BECAUSE**
  naming a stakeholder is not consent or representation.
- **IF** hygiene components emit structured state independently of operator
  attention, **HOWEVER** implementation and documentation do not establish live
  use, **THEN** ingest their cadence, health, use, refusal, and outcome receipts
  as first-class observations, **BECAUSE** only an observed consumer path can
  distinguish an inhabited mechanism from a decorative one.
- **IF** machines can execute technical work faster than people, **HOWEVER**
  execution alone may leave people less able to understand or redirect it,
  **THEN** preserve checked design-use, explanation, and capability-transfer
  relations above execution, **BECAUSE** beneficial automation must be able to
  enlarge human or collective capability rather than merely substitute for it.

### View contract

The first inspectable view is a hall page with rooms. A room expands to its
holes, offered missions, active work, holder correspondences, and benefit
claims. Every displayed predicate links bidirectionally to the exact registry
row and evidence boundary that produced it. The view offers four independent
facets—cost, harness, problem, and benefit—so a green completion state cannot
visually colour an unwarranted benefit green. A before/after panel shows which
predicates a newly admitted evidence item changed and which it did not.

A component panel separately shows the inhabitation ladder, named consumers,
last use, expected cadence, freshness, conformance receipt, and local effect.
Uncovered consumers are visible by name. A component with no fresh use receipt
may be shown as defined or available, but never silently as used.

An explanation/capability panel traces implementation regions back to recorded
design uses and forward to explanation and transfer receipts. It distinguishes
exercise, individual witness, assembly capability, population-held capability,
and lasting benefit using the `BenefitShape` holder named by each claim.

### Generative-model reading

- **Hidden state:** actual maturity, obstruction, and dependency condition of
  each task.
- **Observations:** leases, commits, checks, reviews, dependency changes,
  runtime, design-use, explanation, challenge, and learning receipts.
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

## 4. ARGUE — a checked cascade of applied patterns

The six design decisions above are also recorded as an applied double-square
cascade in
[`M-formal-cascade-live/argument-cascade-v1.json`](M-formal-cascade-live/argument-cascade-v1.json).
Its executable witness is
[`argument-cascade-v1.lean`](M-formal-cascade-live/argument-cascade-v1.lean),
an instance of `DarkTower.AIF.Construction.IsCascade`.

This is stronger than listing congenial patterns after the derivation. Each
pattern occurrence is fitted to named particulars in the mission: its `IF`,
`HOWEVER`, and `BECAUSE` corners state what it requires, and its `THEN` yields
one particular that may supply a later corner. The construction has this
shape:

```text
graph-memory contract
  correspondence-registry
             |
             v
deterministic substrate
  evidence-boundary
       /          |             \
      v           v              v
discover first  attributable   first-class observations
  advisory      accounts                |
  comparison                            v
                              constrained capability route
```

The patterns and their fitted contribution are:

1. `storage/graph-memory-contract` yields the typed correspondence registry
   because useful records already exist but their identities drift and their
   joins are missing.
2. `storage/deterministic-substrate` makes the registry's claims reproducible
   at an evidence boundary because mutable labels erase change history.
3. `task-selection/find-out-before-building` yields an advisory
   with/without-benefit comparison because no evidence yet warrants a global
   refusal gate.
4. `vsatelier/annotation-as-commitment` yields attributable accounts rather
   than an invented stakeholder voice; contestation can become accountable
   follow-through without being mistaken for representation.
5. `war-room/wr-16-operationalised-exploit-loops-are-first-class-observation-channels`
   turns independent cadence and health state into component observations,
   because documentation alone does not establish a live consumer path.
6. `capability/capability-vocabulary-v0` constrains the last claim: machine
   execution yields a route for evidencing explanation and capability change,
   not an unconstrained assertion that capability or benefit has occurred.

The Lean witness checks the construction-level argument: the six squares are
connected and acyclic; each yielded particular has one maker; and every
required corner is supplied either by the stated situation or by another
square's `THEN`. This makes the dependencies inspectable and prevents the
argument from being a disconnected bag of agreeable patterns.

It does **not** prove logical inevitability or empirical effectiveness. The
cascade formalism permits multiple enabled squares and does not determine a
rhetorical or implementation sequence. The JSON therefore records application
order as no claim, and the witness uses `inEffect = 1` only as a structural
placeholder. Empirical probabilities, observed benefit, and comparison with a
counterfactual remain VERIFY evidence rather than consequences of the cascade.

### ARGUE exit

- [x] Each DERIVE decision is represented by a fitted double square.
- [x] Pattern references resolve to existing library entries.
- [x] Joins name the yielded particular and receiving corner.
- [x] The formal witness satisfies `IsCascade`.
- [x] Construction, application order, and empirical effect are kept distinct.

## 5. VERIFY — bounded fixtures and falsifiers

### Model-level closure before implementation

The ARGUE cascade now has a second, architectural reading in
[`M-formal-cascade-live/design-language-v1.json`](M-formal-cascade-live/design-language-v1.json).
The argument and the design are not collapsed:

- in the **argument reading**, each `THEN` is the conclusion warranted by one
  fitted pattern occurrence;
- in the **design reading**, that conclusion names a contract Cascade Live
  must expose and eventually inhabit with live data; and
- `argument_design_closure` in the Lean witness proves a bijection between the
  six argument squares and six design contracts, so there is no unused
  conclusion and no unargued component in this bounded model.

The six contracts are correspondence registry, evidence projector, advisory
admission, contestation channel, inhabitation observation, and capability
trace. Their required live fields are declared in the JSON, but declaration is
not inhabitation. This is the VERIFY model, not an INSTANTIATE claim.

The construction check and the closure check answer different questions:

```text
IsCascade              Are the fitted pattern occurrences coherent?
argument-design closure Does every argued yield name one design contract,
                        and does every design contract have one argument?
live fixture             Can real records inhabit those contracts?
```

The first two now have formal witnesses. The third is not silently included in
that result: it is the first live adequacy fixture for INSTANTIATE. Its
falsifiers must also distinguish malformed construction
(cycle, duplicate maker, unsupplied corner, disconnected bag) from malformed
closure (unused argument yield, unargued contract, unnamed dependency) and
from absent live evidence.

The offline mutation runner
[`verify_design_language.py`](M-formal-cascade-live/verify_design_language.py)
checks that the conforming finite model has no violations and then plants ten
malformations: duplicate maker, unsupplied corner, cycle, disconnected bag,
unnamed join, unused argument yield, misbound yield, and empty live-data
schema, plus a stored-but-never-consumed surface and a surface with no
disengagement rule. Each must produce its named violation. This runner is a finite fixture
oracle around the canonical Lean construction, not a second runtime authority.

### What this verification establishes

The idea-bearing conclusion is deliberately narrower than “the derivation is
proved”:

```text
ESTABLISHED
  There exists a coherent fitted cascade with the proposed design shape.
  Every argued yield maps to exactly one bounded design contract and conversely.
  The finite model rejects the named construction and closure defects.

NOT ESTABLISHED
  That these are the only possible patterns or contracts.
  That the fitted particulars exhaust the real problem.
  That live records inhabit the contracts without changing the model.
  That an implementation conforms, or that its effects are beneficial.
```

Lean checks the inhabitant against the selected type; it does not prove that
the selected type completely captures Cascade Live. Accordingly, the model
verifies **constructive coherence and bounded closure**, while the claim that
it represents the real system is a reviewable modelling hypothesis tested by
the first live case.

### VERIFY exit — 2026-12-16

The mission may enter INSTANTIATE because its proposed design is formally
realisable, internally connected, adversarially checked, and closed against
its six stated argument yields. This is a model-readiness gate, not acceptance
of Cascade Live. Any real case that cannot be represented without distortion
reopens DERIVE and changes the type; it must not be coerced into the fixture.

### First live adequacy fixture

For `M-wm-wiring`, construct a trace with declared dependencies, one author
lease, committed artifacts, a closed lease, successful checks on the same
SHA, review on that SHA, and the required runtime receipt. The derived states
must progress in order and finish at `complete`.

### First recorded case: the War Machine hall

The first fixture is not invented for the verifier. It records the observed
split between (a) the older Cascade Live War Machine projection, which could
be read as finished, and (b) the newer aligned-build Hazel layer, whose open
rooms and missing accepted implementation witnesses show that the claimed
correspondence is unfinished.

Run the registry on both holders. The baseline, in which Cascade Live reads
only its older projection, may derive a misleading visible completion. The
counterfactual adds the independently versioned Hazel specification and asks
for a checked relation among projection, specification, and implementation.
It must derive `desynchronised` or `unknown`, name the missing relation, and
retain both sources as evidence. The measured difference is the set of
predicates whose standing changes, not a hand-assigned confidence score.

#### Consume the live holder; do not fork it

The first input snapshot is
[`M-formal-cascade-live/wm-hot-wire-input-v1.edn`](M-formal-cascade-live/wm-hot-wire-input-v1.edn).
It references the current Hazel room, Hazel-to-Lean crosswalk, aligned-build
manifest, and runtime-alignment decision by absolute holder path and SHA-256.
It copies none of their clauses. Cascade Live is a consumer of those holders,
not a second specification authority for the War Machine.

At this evidence cut, the machine-readable Hazel room reports 63 obligations,
54 discharged, nine residual, two runtime-witnessed, one runtime-missing, and
`greenlight = false`. The crosswalk reports pinned Hazel bytes, presence of the
named Lean declarations, and declared reductions. As its own scope says, that
does not prove logical equivalence between the Hazel predicates and Lean
propositions.

Joe's 2026-12-16 observation that the Hazel specification is not conformant to
Lean is retained as an attributable operator observation. It is not silently
promoted into a formal conformance proof. Until a named check supplies that
proof or refusal, the derived standing is
`nonconformant-reported-check-pending`; completion remains false independently
because the pinned Hazel holder itself has `greenlight = false`.

The holder is a **live hot wire**. A byte change or new conformance receipt
invalidates this snapshot's claim to currency and triggers re-ingestion. The
old snapshot remains as historical evidence so Cascade Live can show exactly
which predicates changed, while the Hazel source continues to evolve in its
own workflow.

#### Upstream coordination record

On 2026-12-16 Codex-25 sent Codex-23, the active Hazel worker, Agency brief
`invoke-1797388312943-58366-a53978ab`. The brief explicitly preserves Hazel as
the upstream authority and requests the smallest natural producer seam for a
versioned update receipt: stable holder identity, revision/content digest,
claimed Lean revision/declarations or reductions, checker/result/residual
identities, observation time, and predecessor identity. It requests no
interrupt, implementation, or competing specification. The reply should name
an existing canonical receipt if one already exists, or the producer boundary
where it belongs. This coordination edge is evidence that the consumer
contract was presented upstream; it is not evidence that the seam exists or
has been accepted.

Codex-23 replied on the same job that no canonical joined observation receipt
exists yet. The manifest, witness map, crosswalk, and generated Hazel rooms are
versioned separately. The smallest natural producer seam is the existing
`futon2/holes/labs/wm-contract/check_aligned_build_state.sh`, because it already
joins manifest validation, witness validation, generated-room freshness, and
Hazel analysis/execution. The proposed extension is for that producer to run
the crosswalk check and atomically emit every result, including failures, as
`:wm/hazel-holder-observation-v1` for stable holder
`:wm/hazel-alignment`. This is a discovered interface, not an implementation
made by Cascade Live.

A read-only rerun independently confirmed the immediate machine-observable
failure: `check_hazel_lean_alignment.clj` exits 1; revision pins and four of
five entries pass, while `:build-witnesses` fails its Hazel byte pin. Codex-23
also reports that the authority denominator omits the concrete three-layer WM
specialisation. Therefore refreshing the room hash alone must not produce a
conformant standing: the first joined receipt must remain `:nonconformant`
until both the byte drift and the missing denominator obligations are resolved.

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
11. **Aligned but harmful:** the agent follows the operator's mission and
    completes its work contract, but the benefit record lacks problem evidence
    and carries an unresolved affected-party harm; task completion remains true
    while benefit standing remains `unwarranted` or `contested`.
12. **Efficient but unsolicited:** an agent produces an unrequested artifact
    with low token and elapsed-time cost; activity/cost may be favourable, but
    harness alignment fails and neither problem nor benefit standing improves.
13. **Defined but uninhabited:** a component has source, documentation, and
    passing tests but no fresh receipt from a named live consumer; it may derive
    `defined` or `available`, never `used` or `conformant`.
14. **Used outside the specification:** a fresh use receipt exists against a
    different or missing specification revision; `used` may be true while
    `conformant` remains false or unknown.
15. **Cadence without effect:** a recurring loop emits fresh healthy heartbeats
    but its intended local outcome does not change; cadence is observed while
    `effective` remains unsupported.
16. **Explanation without transfer:** accurate prose is attached to a validated
    artifact, but no named holder demonstrates a new outcome unaided;
    `explainable` may be true while capability transfer remains unobserved.
17. **Exercise mistaken for gain:** a holder completes a task once with machine
    assistance and later cannot do it without that assistance; exercise is
    observed but no lasting capability is derived.
18. **Witness mistaken for population capability:** one learner demonstrates a
    transfer while another named member cannot; the individual witness remains
    true and the population-held claim is false.
19. **Design ancestry by citation only:** an implementation cites a design or
    pattern but no receipt binds any claim to an implementation region or
    observed use; provenance is declared, not traceable.

The conforming trace must yield zero violations. Each falsifier must be
caught by the intended invariant rather than accidentally by an unrelated
one.

## 6. INSTANTIATE — completion order

1. Register the War Machine holders and reproduce the recorded
   projection/Hazel desynchronisation as the first fixture.
2. Use that result to freeze the hall, room, benefit, capability, explanation,
   event, and evidence schemas with worked EDN examples; if the case does not
   fit, reopen DERIVE rather than weakening the evidence.
3. Build the deterministic snapshot function.
4. Encode completion, lease, revision, freshness, benefit-admission, and
   dependency invariants
   in Hazel or the established logic substrate.
5. Run the positive fixture and one falsifier per invariant.
6. Emit a versioned task-state certificate.
7. Make dispatch consult the certificate before opening a mutating lease.
8. Make Cascade Live render the certificate and expose its provenance.
9. Add a wizard operation that can propose rooms but cannot declare their
   completion; leave its permissions policy open.
10. Trace one real technical artifact from recorded design use through
    implementation, validation, explanation, and a bounded transfer fixture.
11. Keep ingesting the evolving WM Hazel holder by revision now; add an
    accepted port certificate as a new pinned observation when it exists.
    Never replace the holder with a Cascade Live-owned WM specification.

The earlier implementation is a breadcrumb for behaviour and sequencing, not
an authority. Existing job receipts, checklists, rooms, maps, and selection
history should be adapted rather than discarded.

## 7. DOCUMENT — visible contract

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
- Benefit-before-work is a proposed admission policy with explicit exceptions,
  not an enacted global prohibition or a claim that stated benefits are true.
- Wizard authority and room-governance membership remain an explicit design
  question. The fixed constraint is that a room proposal has provenance and
  cannot itself supply completion evidence.

## Working-model milestone criteria

The bootstrap working-model milestone is complete when an inspectable
executable demo shows all of the following. Passing this milestone establishes
the bounded model; it does not by itself close this mission, complete the
fellowship programme, or complete every registered hall:

1. A versioned registry enumerates every hall and room admitted to the demo.
2. Every room names a completion contract and evidence holder.
3. The War Machine fixture derives `desynchronised` or `unknown` from the old
   projection and current Hazel holder, rather than inheriting visible “done”.
4. Adding a checked correspondence changes only the predicates witnessed by
   that correspondence, with the before/after difference displayed.
5. An unassessed benefit remains visible, and the admission guard names a
   missing beneficiary or causal mechanism rather than silently accepting it.
6. One room proposal is recorded with provenance; completion-by-say-so fails.
7. Cascade Live renders the derived result with bidirectional provenance to
   the registry rows, source holders, and certificate.
8. A completed, operator-aligned mission with an unresolved affected-party harm
   renders completion and benefit standing separately; it never inherits a
   beneficial label from successful execution.
9. The display keeps activity/cost, harness alignment, problem alignment, and
   benefit alignment separately inspectable; changing token cost alone cannot
   change the latter three standings.
10. Inbox-zero and test-registry fixtures display the inhabitation ladder from
    real or pinned receipts, including at least one uncovered consumer and one
    component that is defined but not proven used.
11. A cadence/health stream enters the evidence ledger and changes only its
    warranted component predicates; a heartbeat alone cannot derive effective
    or beneficial.
12. One real technical artifact is traced from recorded design through exact
    implementation regions, validation, and an audience-specific explanation;
    every missing arrow remains visible rather than being inferred from prose.
13. One transfer fixture distinguishes assisted exercise from a later unaided
    capability demonstration and names whether its holder is an individual,
    assembly, or population.
14. One finite bootstrap chain shows an evidenced capability enabling a second
    inspection or improvement act without assigning a probability or claiming
    a general tipping point.

## Mission closure criteria

The mission closed with the working-model milestone passing and:

1. [x] Its authoritative source, fixtures, ledger, verifiers, and receipts are
   committed and reproduce from a clean checkout at a named revision.
2. [x] The served projection consumes that authority packet and a publication
   smoke test checks the declared public walkthrough and provenance links.
3. [x] Earlier specification states can be browsed as typed transformations, not
   merely as a flat event chronology; the UI exposes preserved, changed, and
   invalidated claims across each transition.
4. [x] One supported holder change demonstrates automatic ingestion, currentness,
   projection, and canonical retrieval without a manual rebuild.
5. [x] The live admission/dispatch boundary consults the current certificate and
   its tests reject a second incompatible mutating lease.
6. [x] Remaining empirical benefit, probability, affected-party, WM-conformance,
   and governance unknowns are retained with their actual evidence standings;
   mission closure does not require resolving them by assertion.

## Spatial-address interface (2026-12-16)

The append-only registry now assigns room coordinates with
`spatial-address-assigned` events.  An assignment is accepted only for a room
already contained in its named hall; its `F <hall>.<room>` coordinate is
immutable and unique.  `registry_substrate_bridge.py` projects those witnessed
assignments into substrate-2, and the Agency clock resolver consumes only
bindings whose address source is `cascade-live-registry`.  Cascade Live renders
the same address from the same ledger event.

- DISCHARGED (2026-12-16): `E-pattern-monkey` is admitted to
  `F 2.4 · Pattern feedback and maintenance`. Its implemented feedback slice,
  operator benefit, explicit safety gate, and enumerable open Hazel obligations
  are the admission basis. The room remains `open · unknown · current`;
  admission does not claim that its eight Hazel obligations are closed.
- WANT: show the registry room for `M-autoclock-in`. HAVE: a completed mission,
  a second-reading `HOLDS` association to capability K5, and an argued B01
  benefit relation. K5 is not presently a room in the authoritative registry.
  DISCHARGE: decide whether capability K5 is itself a room or name an existing
  registered room that offers this mission; append that reviewed relation and
  let the bridge publish its address.

### Interface Signature: mission-room admission compiler

```mermaid
graph LR
  I[reviewed HOLDS classification] --> C[mission_room_admission.py]
  L[append-only Cascade registry] --> C
  C --> E[typed room, address, and offers-mission events]
  E --> B[registry_substrate_bridge.py]
  B --> S[substrate-2 work-item→room binding]
  S --> R[Agency clock resolver]
  E --> P[Cascade Live room and mission cards]
```

| Input port | Type | Source | Description |
|---|---|---|---|
| `classification` | reviewed mission/card/verdict record | mission-list second reading | A grounded `HOLDS` association to one canonical capability card. |
| `registry-state` | `cascade-live-registry-event/v1` stream | registry ledger | Existing nodes, containment, immutable addresses, and offers. |
| `session-clock` | Agency agent-clock response keyed by agent and session | substrate-2 clock resolver | The invoking session's actual clocked mission and registry-derived F-number. |
| `benefit-certificate` | `missions-reach-benefits` invariant certificate | Cascade Live invariant endpoint | Benefit paths independently established for missions and excursions. |

| Output port | Type | Consumer | Description |
|---|---|---|---|
| `admission-events` | validated registry events | Cascade registry replay | Capability rooms, mission nodes, containment, addresses, and offers. |
| `admission-refusals` | `mission-room-admission-report-v1` refusal rows | operator/reviewer | Missing, non-`HOLDS`, non-capability, and ambiguous classifications. |
| `work-item-room` | `cascade-live/v1/work-item→room` | substrate-2 and Agency clocks | The unique registry-authorized F-number for an admitted work item. |
| `session-benefit-view` | Emacs side-window projection (`※ s b`) | operator | Joins session, clocked mission, room, and certified benefit paths without treating room admission as benefit evidence. |
| `benefit-correction-packet` | typed `WANT/HAVE/DISCHARGE` review view (`※ s b`, then `c`) | operator/reviewer and Cascade loader | Names the population-source and Arxana `cascade/builds` writes required to project a registry-admitted mission into the certificate. It performs neither write itself. |

Composition constraint: the compiler is specified here, implemented by
`mission_room_admission.py`, tested by `test_mission_room_admission.py`, and
consumed by the already-tested substrate bridge and clock resolver. The
fidelity baseline is the reviewed classification corpus: `HOLDS` capability
associations are preserved; other verdicts and non-capability cards are
explicitly refused; no classification may silently become a room assignment.
The session view is implemented by `dev/mojira-session-benefits.el`, tested by
`test/mojira-session-benefits-test.el`, and consumes the live clock and benefit
certificate as separate typed inputs.
When a registry-bound mission is absent from the certificate, the correction
packet is implemented by `mojira-session-benefits-correction` and tested against
the live clock-binding shape. Its composition constraint is deliberate: the UI
may prepare the exact two-source review packet, but only a reviewed Cascade
loader input may mutate the certificate population and Arxana graph.

#### First correction intake and honest certificate scope

[`benefit-link-intake-v1.edn`](M-formal-cascade-live/benefit-link-intake-v1.edn)
projects the reviewed registry relation for this mission into the existing
Cascade capability loader. The matching population-source edge is recorded in
`relation.json`; the immutable `cascade/builds` record and its provenance
attestation were accepted by Arxana. The resulting runtime certificate is
pinned in
[`benefit-link-intake-receipt-v1.json`](M-formal-cascade-live/benefit-link-intake-receipt-v1.json).

The certificate's scope is deliberately narrower than realised benefit. It
proves that this run's finite graph contains a path from
`M-formal-cascade-live` through K7 to B12 and R-K7. It does **not** claim that
the mission has produced either benefit for a population, nor that every
future registry admission will be exported faithfully. Each later intake must
carry its own reviewed loader input and generated certificate observation.

## Questions carried forward

1. Who may propose, revise, admit, archive, or reopen a room, and is that best
   expressed as permissions, roles, capabilities, review, or some combination?
2. At what point should a work-admission warrant be advisory, refusing, or
   overridable, and which urgent or exploratory work classes need exceptions?
3. Which existing benefit formalisation is the canonical holder for the first
   demo, and what correspondence must connect its concepts to mission prose?
