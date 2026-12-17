# Cascade Live semantics v0 — admission through holes and benefits

**Standing:** proved abstract kernel; runtime correspondence open.  
**Lean authority:** `mathlib4/DarkTower/CascadeLive/Admission.lean`

## Vocabulary

The first semantic slice has three entity types and two typed relations:

| Entity/relation | Meaning |
|---|---|
| `Mission` | a governed unit of work that may be admitted |
| `Hole` | a named access point expressing missing or requested work |
| `Benefit` | a named state or capability the mission is proposed to serve |
| `throughHole : Hole → Mission → Prop` | this hole is an access path to this mission |
| `servesBenefit : Mission → Benefit → Prop` | this mission is linked to this benefit |

`AdmissionEvidence graph mission` is constructible only with witnesses for
both relations.  `Admission graph` retains that evidence rather than reducing
the decision to a Boolean label.

## Proved laws

1. `admitted_through_hole`: every admitted mission has a named access hole.
2. `admitted_serves_benefit`: every admitted mission has a named benefit.
3. `no_admission_without_hole`: if no hole reaches a mission, no admission
   evidence for it can exist.
4. `no_admission_without_benefit`: if a mission serves no benefit, no
   admission evidence for it can exist.

The Lean file includes one admissible finite example and an orphan mission
rejected independently by each missing relation.  These are falsifiers for
accidentally weakening either requirement.

## Deliberate scope

The laws quantify over **admitted missions**, not every mission document in
the repositories.  Discovery, incident response, and specification repair can
exist before ordinary admission, as already stated by
`minimum-operating-contract-v1.edn`; they require typed modes rather than a
fictional benefit link.

This kernel proves a property of the formal constructor.  It does not yet
prove that every mutating Agency checkout or Cascade Live admission passes
through that constructor.  Closing that correspondence requires:

1. a canonical mapping from live hole, mission, and benefit identifiers into
   the formal graph;
2. a dispatch receipt that retains the hole and benefit witnesses;
3. a checker showing every admitted mutating lease has such a receipt; and
4. a planted checkout that bypasses either witness and is refused by the real
   dispatch boundary.

## Co-tool for constructing the witnesses

`co_admission.py` complements the refusal law.  An agent supplies a mission,
a named access hole, and a benefit statement containing its beneficiary,
gain, mechanism, epistemic standing, and byte-pinned sources.  The tool checks
the pins and constructs the two relation proposals plus a stable evidence ID.
It returns `ready-for-independent-review`, never `admitted`: a second act must
review and install the relations in the authoritative graph.

Missing mechanism, missing fields, changed source bytes, and unknown standing
are typed refusals.  The output explicitly withholds claims of realised
benefit, established magnitude, completed harm review, and approved admission.

Nor does `servesBenefit` say that a benefit occurred.  It is an admission
alignment relation; empirical standing, magnitude, affected parties, harms,
and causal attribution remain separate evidence.

## Offline surface and checkout model

`futon3c.logic.cascade-live-admission-invariants` verifies the next design
slice over an abstract pldb trace before the live harness is changed.  Its
conforming trace constructs and reviews an admission, projects the same
admission onto the Cascade Live surface, and then opens a matching mutating
checkout.  Six isolated plants remove or corrupt, respectively: the hole
witness, benefit witness, source pins, independent review, surface projection,
and checkout/admission correspondence.

The model is not a claim that the live surface or dispatcher already conforms.
It specifies the facts the surface validator and dispatch boundary must later
read and refuse.

The first production read is recorded in
`admission-surface-validation-2026-12-17.json`.  Against the byte-pinned public
authority, the validator reports `not-projecting-admission-semantics`: neither
the `admission_evidence` nor `checkout_observations` port exists yet.  This is
not treated as an empty conforming trace.

## Deferred autoclock-in correspondence

`futon3c/holes/missions/M-autoclock-in.md` already governs exact target
resolution, single-active clocking, provenance, and override behavior.  A
later upgrade should make its promotion witness coherent with this admission
model: an auto-clocked mutating mission should carry the admitted evidence ID,
and Cascade Live should be able to trace that ID back to its hole, benefit,
source pins, and independent review.  This is deferred; the present slice does
not alter autoclock-in or claim that ordinary mission mention constitutes
admission.
