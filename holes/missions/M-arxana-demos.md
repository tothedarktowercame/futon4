# M-arxana-demos — from walkthroughs to live Arxana documents

**Status:** OPEN — IDENTIFY (opened 2026-12-11 from Joe’s review of the public walkthrough)

**Owner:** Joe (operator); technical driver to be assigned

**Repos:** `futon4` (mission and requirements), `futon3c` (public walkthrough and JVM Arxana). The durable store and client surfaces for a live demo are to be mapped, not assumed.

## IDENTIFY

### Gap

[A Claim Under Revision](https://zone.hyperreal.enterprises/arxana-review-demo/)
makes some of Arxana’s ideas tangible, but its
[twenty-requirement index](https://zone.hyperreal.enterprises/arxana-review-demo/#xanadu-index)
is still more a guide to the work than a set of working demonstrations. At
opening (walkthrough commit `38d812714b3e1fcc5ab304dcdeb3a1cb9169f42c`):

| Public standing | Requirements | What it means |
| --- | --- | --- |
| Try a slice | N2, N5–N9, N12, N17 | Real browser behavior, with limits. An edit in one tab is not a saved link across documents. Two readings of the released source are not a historical archive. |
| Illustrated | N16 | The scripted rewrite illustrates change; it does not compare independently saved versions by address. |
| Not shown | N1, N3–N4, N10–N11, N13–N15, N18–N20 | Eleven requirements lack a working public example. |

The current page does two different kinds of real work: Together edits a local
copy with character-ID anchors, and **Ask for a document** queries two typed
links over a source snapshot at click time. The source snapshot is generated
from the JavaScript the build ships, so new builds can change both behavior and
the reading. Neither interaction reads live JVM data. A demo on a live service
must show something a fresh static build cannot: a reader sees an authoritative
change by asking again, without redeploying the page, and can still ask for the
older revision.

### Why demos, plural

- **Walkthrough:** Keep the public, low-friction route. Extend it where a small
  local interaction can honestly teach a requirement. Do not retire it when
  a JVM-backed example exists.
- **JVM-backed demo:** Give the reader a real document task on a deliberately
  public working set. A candidate is to ask for code and its supporting prose,
  follow a typed link to context, then repeat the same question after a new
  revision enters Arxana. Show which passages and relationships changed and
  which are missing or ambiguous. A seeded dataset can still be live if the
  JVM answers from its changing state; a prerecorded answer cannot.
- **💡 Computational documents (candidate, not a third deployment commitment):**
  The [EmacsConf 2020 talk](https://emacsconf.org/2020/talks/13/) and
  [`ob-servant`](https://github.com/exp2exp/ob-servant) explore Org blocks talking
  to long-running processes, including Maxima, and motivate handing results
  across tools. Arxana adds a question: what if a result in a document depends
  on particular revisions of other computational objects? One candidate joins
  a small public wait-time table → a tally → a reading that cites the tally.
  Revise a row, ask again, and show which result was recomputed, which inputs
  it used, and whether an older reading still resolves. Distinguish a pinned
  result from a stale result and from a failed computation. This is an idea to
  assess, not a claim that `ob-servant` already supplies those semantics.

### Anchoring and scope

Use [the Nelson requirements and acceptance tests](../labs/E-arxana-variant-documents/DERIVE-1-nelson-requirements.md)
as the coverage contract. The common test is traceability: a reader can tell
what was included, where it came from, and what changed. Keep source identity,
typed relations, and the choice of readings separate; equal text is not in
itself shared identity. A document that includes a computed result should
preserve its origin as visibly as one that includes a quotation.

This mission covers reader-facing interactions, public fixtures or reviewed
public records, and the bridge needed to exercise the JVM authority. It does
not publish the private Together hub, proxy unrestricted graph queries, offer
arbitrary code execution, rewrite the core Arxana graph model, or require one
site to host every example. The live mutation witness can come from a reviewed
writer or controlled fixture import; public visitors need not have write access.

### Working handoff to map

| Upstream | Bridge | Consumer |
| --- | --- | --- |
| `story.js` shipped with the public walkthrough | `reading-source.js`: source snapshot, SHA-256, code-point spans and declared links | The browser’s two bounded readings |
| Approved public revisions and typed links in JVM Arxana | **Missing for this demo:** a bounded public read contract that returns revision/span IDs, link records and typed resolution status | A live reader that can re-query and inspect prior revisions |
| Versioned inputs and operation (computational candidate) | **To assess:** a revisioned result with typed dependencies and a recorded run | A reading that includes the result and can explain where it came from |

### Completion criteria

- [ ] The public index links each of N1–N20 to an observable working example
  across the demos, with a reproducible visitor action and expected result.
  Verify against the Nelson acceptance tests; disclose the scope where a demo
  uses one graph, one dataset or one rights policy. Scripted illustrations
  may stay but do not count as working examples.
- [ ] At least one reader task runs against the JVM authority. Record a
  before/after check: a new authorized source revision changes the answer
  without rebuilding the client; the prior address still returns the prior
  passage; and an unresolved, ambiguous or unavailable link is not silently
  treated as valid. Confirm that the public reader cannot retrieve non-public
  records or perform a write.
- [ ] Record a decision on the computational-document candidate against the
  existing Arxana capabilities. If adopted here, demonstrate a two-step
  dependency, trace a refreshed result back to exact input and operation
  revisions, and show the reader what happens when an input is stale or a run
  fails. If deferred, record which prerequisite is missing and where it belongs.

### Sources and first MAP packet

- The current bridge and build: `futon3c/README-together.md` and
  `futon3c/scripts/build-arxana-review-story.sh`; the character-ID editing
  example uses the browser model from [M-arxana-together](M-arxana-together.md).
- [M-jvm-arxana](M-jvm-arxana.md) documents the prior authority work. Its
  [CodeDocs instantiation](../labs/M-jvm-arxana/CODEDOCS-INSTANTIATE.md) is a
  candidate donor: `:codedocs/view` uses `revision/get`, `entity/get` and bounded
  `graph/query`; check which revision and correspondence operations can be
  used on a public working set, including historical gaps.
- [M-formal-arxana](M-formal-arxana.md) supplies the F4/F5 work on recursive
  composition and graph-derived projections. Compare the variant-document
  [work packages](../labs/E-arxana-variant-documents/WORKPACKAGES.md) and
  [M-mojira](M-mojira.md) before duplicating work on compositions and linked
  reading panes.
- [ ] Produce the N1–N20 ready/missing matrix and nominate the first JVM task.
  Name its public source records, check the actual read operations against an
  isolated working set, and specify how to introduce a second revision and
  observe the changed answer. Identify which existing interface can cross
  that boundary or what bridge is missing. Separately, inventory how the
  computational candidate would represent exact inputs, results and runs
  before proposing a scheduler or execution service.
