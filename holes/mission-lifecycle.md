# Futonic Mission Lifecycle

A futonic mission is a scoped unit of work that moves the stack from a
known state to a better one. Missions may begin with a `HEAD`
bootstrap, then follow a 7-phase derivation path that progresses from
naming a gap to demonstrating a working result and documenting it in
the living system.

This document is a reusable reference — not specific to any mission.

## Phases

### HEAD (optional bootstrap before IDENTIFY)

Use `HEAD` when a mission exists first as a live operator-shape rather
than as a scoped proposal. `HEAD` is not yet design, research, or
formal scoping. Its job is to preserve the operator's voice, surface
the mission's live pressure, and carry forward named tensions before
IDENTIFY hardens the mission into a tractable gap statement.

- [ ] **Operator-voice anchor:** A first-person statement of what this
  mission is for, ideally preserving the operator's own wording rather
  than an after-the-fact paraphrase.
- [ ] **What's already felt to be true:** What seems promising,
  effective, or morphogenetically real about the practice / system this
  mission is trying to formalize or extend?
- [ ] **Anti-glibness discipline:** What would make this mission
  superficial, rhetorical, or under-evidenced? Name the discipline that
  prevents that.
- [ ] **Working-economy position:** What does this mission underwrite,
  and what underwrites it? Why does it matter in the stack's actual
  working life?
- [ ] **Clarity-gap / carried-forward tensions:** What is still unclear,
  not yet articulated, or intentionally deferred? Name these as live
  tensions to be picked up by later phases rather than silently buried.
- [ ] **Provenance:** How was this `HEAD` generated? Interview, flash,
  note sequence, operator memo, or another intake process. Record the
  date and source.

`HEAD` does not replace IDENTIFY. It is a pre-IDENTIFY intake layer for
missions whose real starting point is an operator's live sense of the
problem. If a mission already has a crisp gap statement, skip `HEAD`
and begin at IDENTIFY.

**Exit criterion:** The operator recognises the `HEAD` as faithful to
the mission's live shape, and the carried-forward tensions are named
well enough that IDENTIFY can proceed without pretending the unknowns
have already been settled.

### 1. IDENTIFY

Name the gap. Why does this mission exist?

- [ ] **Motivation:** What discrepancy between ideal and actual prompted this?
- [ ] **Theoretical anchoring:** What patterns, principles, or prior work
  inform the approach? (AIF+, self-discrepancy, pattern theory, etc.)
- [ ] **Scope in/out:** What's included, what's explicitly deferred?
- [ ] **Completion criteria:** Testable conditions — how will we know it's done?
- [ ] **Relationship to other missions:** What does this depend on, what does
  it enable?
- [ ] **Source material:** Files, APIs, prior work that feed into this mission.
- [ ] **Owner and dependencies:** Which repos are involved, who drives?

The mission file (`M-<name>.md`) begins no later than `HEAD`; if `HEAD`
is skipped, IDENTIFY is the first required authored section. Everything
else accretes onto that file.

**Exit criterion:** The gap is stated so that it can be checked (what exists
and what is missing, each with a cited location), the scope is stated, and
the mission has a benefit reading: who benefits from completing it, or from
attempting it. Writing the gap down does not exit the phase. The exit is a separate
act: whoever takes the mission on into MAP records it, and by taking it on
agrees that the gap exists. It does not return to the operator (operator,
2026-12-21 and 2026-12-29).

#### Born-ready mission creation

A mission is live as soon as its gap is specified well enough to begin
IDENTIFY.  `draft` is not a lifecycle state, and a newly written mission does
not need a separate admission or acceptance step before the War Machine may
work on it.  The IDENTIFY checklist and exit criterion above are work that the
mission can perform; they are not prerequisites for the mission to exist or
to be selected.

The minimum machine-facing creation receipt is deliberately small:

- a live phase in the status line (normally `IDENTIFY`);
- a concrete statement of the present discrepancy and the evidence or source
  locations from which it can be investigated;
- at least one unchecked checkbox naming an observable next delta or
  completion condition; and
- enough scope and repository context to tell where that delta can be made
  and checked.

Unchecked checkboxes are the current mechanical carrier for open wants.  They
should describe testable changes, not merely headings or questions.  They may
be revised as MAP and DERIVE expose better facts; born-ready does not mean
fully planned in advance.

Pattern selection is likewise work, not mission-admission paperwork.  An
author may cite useful patterns, but must not freeze an initial cascade as
canonical.  The machine constructs an interpretation from the current HEAD,
mission body, pattern library, and retained run evidence, and may extend or
replace that interpretation when execution reveals a blocker.  If the library
cannot support the work, the resulting typed construction failure is a
learning signal for repairing or extending the library, not grounds for
reclassifying the mission as a draft.

Unknowns belong in the worklist.  Use an operator gate only when progress
actually requires a specific operator act or decision; ordinary uncertainty,
incomplete planning, or the fact that the mission was just created is not a
gate.

#### Optional: shape-first IDENTIFY

When the mission's gap is an *invariant* (or a candidate one), IDENTIFY
can have a more formal character. Before progressing to MAP, ask:
**"what shape is this one instance of?"** If the candidate invariant is
naturally one of several siblings under a single protocol-shape, name
the shape, enumerate at least 2-3 plausible instances, and adopt
namespace IDs (`<shape>/<instance>`) in the inventory. If only one
instance ever surfaces, that absence of generalisation is itself a
finding — record it explicitly as `:special-case true`.

This is a methodological move that produces sibling-namespaces of
invariants rather than narrow one-offs, and dogfoods the futon stack's
existing `family → invariants` shape without inventing new structural
elements. Worked example: `M-archaeology-control` IDENTIFY surfaces
the subsumption-witness shape (artifact A obsolete relative to record
P) with siblings `obsolescence-recognition/{autostash, deferred-stub,
pipeline-tracer, branch-merged, ...}`.

Reference patterns:
- `futon3/library/invariant-coherence/shape-first-identify.flexiarg`
- `futon3/library/invariant-coherence/subsumption-witness.flexiarg`
- `futon3/library/invariant-coherence/protocol-family-naming.flexiarg`

### 2. MAP

Survey what exists. Don't design yet — just look.

- [ ] **Inventory existing infrastructure:** What APIs, data stores, browser
  views, logic relations already exist that this mission will use?
- [ ] **Inventory existing data:** What entities, evidence, hyperedges are
  already in the system?
- [ ] **Identify ready vs missing:** Produce a two-column table: "ready (no
  new code needed)" vs "missing (the actual work)."
- [ ] **Answer survey questions:** Each mission defines Q1–Qn questions in its
  MAP section. Answer them with concrete findings, not speculation.
- [ ] **Document surprises:** Anything discovered that changes the scope or
  approach — record it now, before DERIVE locks in the design.

The MAP phase is research. It produces facts, not decisions. Read code, call
APIs, count things, check shapes.

**Exit criterion:** Every MAP question has a concrete answer. The "ready vs
missing" table is complete.

### 3. DERIVE

Design the solution. This is the core intellectual work.

- [ ] **Entity types:** What things will exist in the system? Identity patterns,
  source, ingested/derived/authored.
- [ ] **Relation types:** How do things connect? Binary relations for common
  cases, hyperedges for genuinely n-ary connections.
- [ ] **Invariant rules:** What must be true across the system? Express as
  checkable propositions (core.logic relations, queries, or assertions).
- [ ] **Data flow:** Which systems produce which entities, how they reach
  storage, how they're queried.
- [ ] **IF/HOWEVER/THEN/BECAUSE:** Every non-obvious design decision gets an
  inline justification. "IF X is true, HOWEVER Y complicates it, THEN we
  choose Z, BECAUSE of reason R." This prevents revisiting settled decisions
  and documents the trade-offs for future readers.
- [ ] **View/UI specifications:** What browser views, commands, or interfaces
  will the user interact with?
- [ ] **Wiring diagram (if applicable):** If a futon5 AIF+ exotype diagram
  exists or would be useful, sketch it now. Diagrams settle ports, timescales,
  exogeneity, and closure before code hardens. Not every mission needs one,
  but missions that define components, loops, or multi-repo interfaces benefit
  from having the diagram during DERIVE rather than discovering its absence
  during VERIFY.
- [ ] **Fidelity contract (GF, if applicable):** For port/rebuild missions,
  inventory donor capabilities and produce a Capability Preservation Matrix
  (preserve/adapt/drop) with tripwire tests. For greenfield missions,
  inventory declared spec commitments. See `futon3c/docs/futonic-missions.md`
  §GF for the full template. Not required for pure research or exploration
  missions, but required for any mission that replaces or extends existing
  behavior.
- [ ] **PSR (optional, per non-obvious design choice):** When the design
  selects a pattern from `futon3/library/`, write a Pattern Selection Record
  *before* committing to it. Format and storage in §PSR/PUR Discipline below.
  Optional but strongly encouraged when the choice is non-obvious or the
  pattern is being used in a new way.

**Exit criterion:** Someone could implement the mission from the DERIVE
section alone, without needing to ask clarifying questions.

### 4. ARGUE

Synthesize. Why is this design *right*, not just *workable*?

- [ ] **Pattern cross-reference:** Search `futon3/library/` for patterns
  relevant to the DERIVE design. For each pattern that applies, record:
  which pattern, where it applies in the design, and how. This is a
  structured survey, not a post-hoc decoration — patterns you discover
  here may revise the DERIVE design. PSRs collected during DERIVE feed
  directly into this cross-reference; if PSRs were skipped, this is the
  catch-up moment to write them.
- [ ] **Theoretical coherence:** Does the design serve the theoretical
  anchoring from IDENTIFY? Or has the theory shifted?
- [ ] **Rationale citation:** Name the war-room ruling this design rests on, as
  `@why war-room/wr-N-…`, or state that none applies. *(Added 2026-08-27, Joe:
  exposure is not use. Measured 2026-08-23 and re-tested 2026-08-27: across all
  missions, **zero** cite any of the 28 numbered rulings — including the seven
  available for six weeks, over a window carrying 333 mission-file touches. The
  rulings were never asked for, so this is a missing instruction rather than an
  unharvestable register. `README-flexiarg` §5a's "authored, never harvested"
  describes the state before this line existed.)*
- [ ] **Trade-off summary:** What did we give up and why?
- [ ] **Generalization notes:** Does this design work beyond the immediate
  context? What would need to change to apply it elsewhere?
- [ ] **Plain-language argument:** After the technical synthesis, write
  a short (3–5 sentence) version of the argument that uses no jargon.
  If you can't explain it simply, the design may be more complex than
  it needs to be. This also serves as the "elevator pitch" for the
  mission's contribution.

The ARGUE phase produces two things: the technical synthesis (pattern
references, coherence checks, trade-offs) and the plain-language argument.
Both are necessary. The technical synthesis makes the design defensible;
the plain-language version makes it communicable.

**Exit criterion:** The design feels *inevitable* given the constraints,
not merely *possible*. And someone outside the project can understand
what it does and why from the plain-language argument alone.

### 5. VERIFY

Check the architecture against constraints before committing to full
implementation. This phase is primarily about structural and empirical
validation — confirming the design is sound before code hardens.

- [ ] **Specification bill of materials:** Fill the BOM — one row per
  aspect of the deliverable, each naming its formalism and level or
  recording a priced decline. See §Specification Bill of Materials
  below. A row that fails its check is a reason to cycle back to
  DERIVE; that loop is cheap. An aspect silently unspecified is not.
- [ ] **Structural verification (if wiring diagram exists):** Check the
  architecture against exotype diagrams (`.edn`). Verify: completeness,
  coverage, no orphan inputs, type safety, spec coverage, timescale
  ordering, exogeneity, and compositional closure. If no diagram exists,
  apply the "when is a wiring diagram required" test (see §Specification
  Bill of Materials); four "no" answers are the recorded skip reason.
- [ ] **Prototype / spike (if needed):** For missions where structural
  verification alone is insufficient, build a minimal spike to validate
  the riskiest DERIVE commitments. This is not full implementation — it's
  targeted risk reduction.
- [ ] **Completion criteria pre-check:** Review each criterion from IDENTIFY
  and confirm the DERIVE design addresses it. Flag any that the design
  doesn't cover — these need either a DERIVE revision or an explicit
  deferral.
- [ ] **Fidelity check (if GF was produced):** Confirm tripwire tests exist
  for all `preserve` capabilities and compatibility assertions for all
  `adapt` capabilities.
- [ ] **Decision log:** Record any verification-time discoveries that revise
  the DERIVE design, with rationale.
- [ ] **PUR (optional, per pattern application during a spike):** If
  VERIFY-time spikes apply patterns from `futon3/library/`, record a
  Pattern Use Record per application — outcome, prediction error,
  surprises. PURs are how patterns get validated or revised; even
  short ones are valuable.

**Exit criterion:** The design has been checked against available structural
constraints. Any risks that can't be verified statically have been spiked.
DERIVE revisions (if any) are recorded.

### 6. INSTANTIATE

Build the code. By this point, the architecture is fully specified, the
patterns are selected, the argument is written, and the constraints are
checked. Implementation should be the *least creative* phase — if it
requires novel design decisions, the earlier phases were incomplete.

- [ ] **Implement:** Write the code, create the endpoints, wire the views.
- [ ] **Round-trip test:** For each new entity/relation type, confirm that
  write + read-back produces the same data.
- [ ] **Integration test:** Confirm that the new structure works with existing
  infrastructure (browsers, APIs, logic relations).
- [ ] **Completion criteria check:** Go through each criterion from IDENTIFY
  and confirm it's met with evidence (not assertion).
- [ ] **End-to-end demo:** Walk through a realistic scenario that exercises
  the new capability from start to finish.
- [ ] **Loop closure:** If the mission involves a feedback loop (invariant →
  tension → action → resolution), demonstrate the full cycle.
- [ ] **Deferred items:** Explicitly list anything that was discovered during
  VERIFY/INSTANTIATE but belongs to a follow-on mission.
- [ ] **Checkpoint:** Write the final checkpoint in the mission doc with
  commits, what was built, and what remains.
- [ ] **PUR (optional but expected for pattern-driven implementation):**
  This is where the bulk of PURs land. For each pattern selected via
  PSR (or applied without a prior PSR), write a Pattern Use Record after
  the pattern is in place: outcome (success / partial / failure),
  prediction errors, surprises, and any revisions to the pattern itself
  this exercise suggests. Skip only when the implementation is purely
  mechanical (no pattern was actually applied — e.g. a one-line typo
  fix or a rote dependency bump).

**Exit criterion:** Every completion criterion has a concrete demonstration.
A new person (human or agent) could reproduce the demo from the mission doc
without help.

### 7. DOCUMENT

Make the mission's contribution navigable in the living documentation.

- [ ] **Docbook entries:** Create or update docbook entries (futon3x or
  appropriate book) that explain what was built, how to use it, and how it
  connects to prior work. Entries should be self-contained — readable without
  the mission doc.
- [ ] **Cross-references:** Link new entries to existing docbook entries, trace
  browser views, and other navigable surfaces. Use `docbook://` URIs for
  intra-book links.
- [ ] **Browser integration:** If the mission produced new browser views or
  data, verify they appear in `M-x arxana-browse` and are reachable from
  existing navigation paths (menu items, trace paths, etc.).
- [ ] **Deferred-item tickets:** Any deferred items from INSTANTIATE that
  warrant future missions should be noted in the documentation with enough
  context for a new agent to pick them up.

The DOCUMENT phase produces durable, navigable artifacts — not the mission doc
itself (which is the working record), but the documentation that lives in the
system's self-representing surface. The mission doc says what was done and why;
the docbook entries say what exists and how to use it.

**Exit criterion:** Someone browsing the docbook can discover what this mission
built without knowing the mission exists. The documentation is findable via
navigation, not just via grep.

## Mission Lifecycle States

```
[HEAD] → IDENTIFY → MAP → DERIVE → ARGUE → VERIFY → INSTANTIATE → DOCUMENT → COMPLETE
                                                                                 ↓
                                                                             RE-OPENED
                                                                             (if gaps found)
```

`HEAD` is optional. When present, it precedes IDENTIFY; when absent, the
mission starts at IDENTIFY.

A mission may also be:
- **BLOCKED:** Waiting on another mission or external dependency.
- **DEFERRED:** Scope was right but timing is wrong.
- **NONSTARTER:** The gap turned out not to be real, or the approach is wrong.

## Conventions

- Mission files live in `<repo>/holes/missions/M-<name>.md`.
- Status line at the top records the mission's current phase-state. For
  straightforward missions this can be `**Status:** <PHASE> (date)`;
  for `HEAD`-bootstrapped missions it may be composite, e.g.
  `**Status:** HEAD complete; IDENTIFY pending`. `draft` is not a phase-state:
  once specified, a new mission normally starts at `IDENTIFY`. Status records
  where the work is, not whether the mission has permission to run.
- An operator gate is recorded directly below the status as
  `**Gate:** <kind> — <free text>`, where `<kind>` is kebab-case and begins
  `operator-` (for example `operator-acceptance`, `operator-decision`, or
  `operator-input`). Multiple Gate lines are allowed. A gate means that the
  remaining work needs the operator; it is not a defect or a stall. The War
  Machine treats the mission as infeasible for author dispatch and surfaces
  the gate to the operator as an action. This explicit `**Gate:**` form is the
  sole lifecycle declaration of an operator gate; incidental prose such as
  "awaiting review" must not silently create one.
- The operator sets and clears gates by editing the mission document (removing
  the Gate line clears it; git history is the record). Agents may propose a
  gate during review, but may not clear one.
- A phase's exit verdict is recorded in the mission document, in that
  phase's section, as one line that names the phase:
  `**<PHASE> exit: Met.**`, `**<PHASE> exit: Not met.**` or
  `**<PHASE> exit: Not started.**`, with `<PHASE>` one of HEAD, IDENTIFY,
  MAP, DERIVE, ARGUE, VERIFY, INSTANTIATE, DOCUMENT (for example
  `**MAP exit: Met.**`). The verdict starts at the beginning of a line; any
  explanation follows the closing `**`, after a space on the same line or
  on the lines below (`**HEAD exit: Met.** The operator's anchor turn …`);
  nothing is written between `Met.` and the closing `**`. The exit criteria themselves are the ones
  in this document and apply to every mission without being repeated in it;
  a mission that states an exit of its own in its own words (a paragraph
  beginning `**Exit criterion:**`) puts the verdict in that paragraph, as
  before. The verdict is written by whoever made the judgment. The War
  Machine observes that the line is there; it does not make the judgment
  (operator, 2026-09-27).
- Checkpoints are appended (never overwrite prior phases).
- Evidence is emitted to futon1a during VERIFY/INSTANTIATE.
- Completed missions become source material for future missions.
- Each phase accretes — the mission doc grows as phases complete.

## Specification Bill of Materials (VERIFY)

VERIFY checks the design against structural constraints; the BOM is the
record of *which* constraints the mission is answerable to, and at what
level of formality. These artifacts are strictly VERIFY-level: fill the
table at VERIFY entry, and treat a failing row as a cheap cycle back to
DERIVE rather than a reason to have specified everything up front.

One row per aspect of the deliverable:

| aspect | characteristic defect | native formalism |
|---|---|---|
| claim | confounding, non-transport, bad denominator | causal/Pearl (cf. `capability-proof-apm`) |
| data / artifact | malformed or unfalsifiable record | Lean shape + Clojure validator (the V.12 "first RHS" style) |
| process | dangling wire, unowned field, unreachable state | futon5 wiring diagram (exotype `.edn`) — current enforceable ceiling; see tool-status note |
| loop | act succeeded, measurement inadmissible | flight organs (witness, settled read, admissibility) — `anatomy-of-a-wm-flight.md` |
| decision | wrong thing for unexamined reasons | flexiarg / IF-HOWEVER-THEN-BECAUSE |

Each row names its formalism and level, **or records a priced decline**:
a named hole with a revisit trigger (e.g. "re-open after two
written-but-not-wired findings"). "Not blocking" is not a permitted
status for a BOM row — an unpriced deferral is how a check gets carried
across five checkpoints while the defect it catches accumulates.

The selection principle behind the table: choose, per aspect, the
formalism whose native objects make that aspect's characteristic defect
visible or unconstructible — and prefer the level at which the check
can consume the live artifact (a projection check over the actual
config/EDN, not a document standing beside it). Where you specify, you
don't bleed; where you don't, you do.

**Tool status (2026-08-15) — a BOM row may only name a level at which a
verifier actually exists.** Naming an unverifiable level makes the BOM
itself written-but-not-wired: agents inherit a compliance target with no
compliant checker, and either fake it or stall. Current status for the
process row:

- **futon5 exotype `.edn` checks — exist** (hand-rolled, mechanical; the
  VERIFY structural list above). This is the enforceable ceiling today.
- **Hypergraph wiring verifier — EXISTS: `futon3c.diagramprover.wiring`
  (WS-E, acceptance met 2026-08-15).** The hole recorded here on
  2026-08-15 discharged the same day: five checks over declared
  ownership maps under contract (c) — `written-never-read`,
  `read-never-written`, `multiply-written`, `phase-chain-findings`,
  and site `conformance` (declaration↔source drift, both directions).
  Acceptance evidence: sensitivity on all four M-apm-demonstration
  recorded defect classes (three on live artifacts); specificity on
  post-fix states; generality on the proof peripheral (where it found
  three real latent defects, including a duplicated-and-drifted
  contract) and the futon2 War Machine belief path (cross-repo,
  non-cycle-engine). Worked examples:
  `futon3c/holes/labs/M-apm-demonstration/problem-wiring.edn` and
  `futon3c/holes/labs/M-diagramprover/{proof,wm}-wiring.edn`, each with
  a dated findings snapshot. Honest grade: detect-level checks over
  authored, conformance-kept declarations — **by-construction
  unconstructibility remains the Lean/engine layer's territory** (the
  V.12 F1 lesson), so a mission wanting that grade still records it as
  a hole against M-diagramprover's WS-D line.
- `DarkTower/Coverage.lean` proves no-orphan-by-construction for the
  typed-hole datatype — a precedent that the level is reachable, not a
  verifier a mission can point at.

### When is a wiring diagram required (not optional)?

Required if **any** of the following holds; each is checkable at VERIFY
entry:

1. the deliverable is a **machine** — phases, states, loops, or
   long-lived processes — rather than an analysis, corpus, or document;
2. **more than one party writes fields another party reads**
   (engine/caller, multi-agent, cross-review seams);
3. any field, event, or record **crosses a language, process, or repo
   boundary** (Lean↔Clojure, driver↔peripheral, EDN registration↔engine);
4. the mission's **claims rest on evidence produced by the thing being
   built**.

If none hold, freeform is fine — the four "no" answers *are* the
recorded skip reason. If any holds and no diagram exists, draw it now,
cycling back to DERIVE if the drawing changes the design. If it is
declined anyway, the decline is an operator Gate or a priced hole,
never a checklist line.

*Evidence: M-apm-demonstration (2026-08) scored 4-for-4 on the trigger
list, carried "futon5 wiring diagram — not yet drawn / not blocking"
across five checkpoints, and accumulated sixteen instances of the
defect class the no-orphan check catches. See
`futon3c/docs/retrieval-whitepaper-v3.md` §7a and
`futon3c/TN-problem-peripheral-RC-fable-review.md`.*

## PSR/PUR Discipline

PSR (Pattern Selection Record) and PUR (Pattern Use Record) are the
mechanism by which the pattern library evolves alongside the missions
that consume it. They are **optional per phase** — the per-phase
checklists call out where they typically land — but they are **strongly
encouraged whenever a non-trivial design choice references a pattern**.

### When to write them

| Phase | PSR? | PUR? | Note |
|---|---|---|---|
| IDENTIFY | – | – | Patterns named here are theoretical anchoring, not selection |
| MAP | – | – | MAP is research; no design decisions yet |
| DERIVE | **yes (optional)** | – | Per non-obvious pattern selection |
| ARGUE | catch-up | – | Cross-reference step is the safety net |
| VERIFY | – | **yes** if a spike applied a pattern | |
| INSTANTIATE | – | **yes (expected)** | The bulk of PURs land here |
| DOCUMENT | – | – | PURs become source material for docbook entries |

Skip both only when the work is purely mechanical (typo fix, rote
dependency bump, generated-code regeneration). For everything else, at
least one PUR is the floor.

### Where they live

**Canonical (2026-05-23):** PSR / PUR records live as sections *inside
the mission .md file*, so the mission watcher picks them up
automatically and surfaces them on the mission's substrate-2 hyperedge
(`:mission/psrs` and `:mission/purs` props served by
`/api/alpha/missions`). No separate `<repo>/holes/labs/<mission>/psr/`
directory tree is needed; the mission file is the canonical record of
its own pattern selections and applications.

Legacy `<repo>/holes/labs/<mission-name>/psr|pur/<date>__<phase>__<topic>.md`
files from earlier sessions are still readable but new PSRs should land
in the mission file directly.

### Format

PSR (write *before* committing to a pattern): a `## PSR` (or `### PSR`,
or `#### PSR-N: <title>`) section in the mission file, followed by
`- Key: value` bullets. Multi-line values are supported via indented
continuation lines under the bullet.

```markdown
## PSR

- Pattern chosen: code-coherence/dead-code-hygiene
- Candidates: dead-code-hygiene, test-before-commit
- Rationale: Removed orphan helpers in mission_control_backend.clj after
  Task 8 consolidated three parsers into one — leftover functions for
  the deleted code paths.
- Confidence: high — pattern is well-established and the orphan check
  was straightforward.
```

Or numbered, for missions with multiple PSRs:

```markdown
### PSR — Pattern Selection Records

#### PSR-1: `code-coherence/dead-code-hygiene` applied to futon3a parser

- Pattern chosen: code-coherence/dead-code-hygiene
- Candidates: dead-code-hygiene, keep-deprecated-with-comment
- Rationale: ...
- Confidence: high

#### PSR-2: `regex-tightening` for code-paths capture

- Pattern chosen: combining-methods-as-diagnostic
- ...
```

PUR (write *after* applying a pattern): a `## PUR` (or `### PUR`, or
`#### PUR-N: <title>`) section with the same bullet shape.

```markdown
## PUR

- Pattern: code-coherence/dead-code-hygiene
- Actions taken: Removed 21 unused defns + def patterns (mission_control_backend.clj
  reduced from 892 → 682 lines). Updated parse-roots and -main to
  drop the filesystem-walk fallback.
- Outcome: success
- Prediction error: low — clean removal, all callers re-checked
- Notes: futon.missions namespace now compiles cleanly with no orphans
```

**Field keys are case-insensitive and whitespace becomes hyphen-separated
when parsed** (e.g. `Pattern chosen` → `pattern-chosen`, `Actions taken`
→ `actions-taken`). Keep them roughly canonical for cross-mission
queries.

**Avoid the legacy "code-block-with-template" format** seen in some
2026-05 mission files (M-vsatarcs-writer, M-or-training,
M-self-documenting-stack): a `**PSR-X — title**` bold-key line followed
by a triple-backtick fenced code block with `key: value` lines inside.
The mission watcher's V1 parser captures the section heading but not
the code-block contents. Convert those to bullet format when the
mission is next touched, or live with the section being heading-only
in the substrate.

### Why optional, not mandatory

PSR/PUR adds friction. For substrate-spanning work, novel pattern
applications, or any decision that future agents would otherwise have
to re-derive ("why was this built this way?"), the friction is bought
back many times over. For trivial work, it's bureaucracy. Mission
authors decide per phase; the lifecycle gives them visible hooks rather
than mandating compliance.

### Exemplar

`futon3/holes/labs/M-live-geometric-stack/{psr,pur}/2026-04-27__phase-1__edge-taxonomy-lift.md`
is the inaugural full-discipline pair after this revision (substrate-2
phase 1, 2026-04-27). Earlier exemplars from the futon1a rebuild are at
`futon3/holes/labs/futon1a/{psr,pur}/`.

## Relationship to Other Processes

- **Portfolio inference** (M-portfolio-inference) decides *which* mission to
  work on next. The mission lifecycle says *how* to work on it.
- **Patterns** (futon3/library) inform DERIVE decisions. Pattern selection
  and use are recorded via PSR/PUR per the discipline above; PURs feed
  back into the library as evidence for pattern revision.
- **Evidence landscape** (futon1a) stores the trail. Mission artifacts become
  queryable evidence.
- **Mission Control** (futon3c) tracks mission status, computes coverage,
  and generates tensions. Tensions can prompt new missions.
