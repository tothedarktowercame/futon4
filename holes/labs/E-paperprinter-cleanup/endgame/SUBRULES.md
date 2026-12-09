# Sub-rules (approved by Joe 2026-11-28; counts at head fa24ff83)

The table is subrules.tsv; subrules.py assigns every flag and gap marker to one sub-rule and writes HEAD_DIR/subrule-ledger.tsv. Counts come from
subrules.py (rule-flags.jsonl and the `\grammargap` markers of the head pages).

## How to read an item

Each sub-rule is one property of a page, judged against the typed term it prints.

- **unit**: what one occurrence is (a sentence, a calculation row, a Define, a name use). One
  occurrence belongs to exactly one sub-rule; the precedence rules below settle the overlaps.
- **violation**: the typed condition. Text is used only to find where something printed.
- **not this**: the neighbouring sub-rule an occurrence might be mistaken for.
- **form**: what the generator prints when the form's typed precondition holds.
- **gap**: what it prints when no form holds, `\grammargap{<id>}{<reason>}`.
- **measure**: V = the check's flags (the page printed something wrong, or printed nothing
  where it should have printed a reason or a gap); G = gap markers (the generator knows it has no form).
- **ready**: `one` = one site and one fix known, one dispatch; `split(axis)` = a named typed
  axis first, then one dispatch per part; `closed` = 0 at this head with a case pinning it;
  `unchecked` = no measure.

Level 4 for a sub-rule: V = 0 on the census, with a validation case that fails without the fix.
G is the completeness count and is reported beside the ledger, not inside it.
Ids are never renumbered; a retired id stays in the table, marked retired. Gap markers carry the sub-rule id from cand48; older heads print the parent id, and subrules.py maps those by their reason text.

## Precedence (how an occurrence is assigned)

1. **Absent, wrong, or incomplete reason.** A step that gives no reason is R2.1. A step whose
   reason is given but does not justify it is R2.2. A step whose reason is given but does not cite a
   fact or lemma its term uses is R1. (Previously the gaps were "R2" and the absent-reason checks
   were split across R1 and D4.)
2. **Calculation rows.** A row with no reason is R2.1.2, whichever check sees it. D4 keeps order,
   once-only and joining. D4.5 ("row without a reason") and R1.3 ("row with an empty reason")
   become the V measure of R2.1.2; their ids are retired.
3. **A fact printed twice** is B2.6 (stated, not used again), not D4: D4 is about calculations.
   A closing sentence printed twice stays D2.6; a Define restated stays B2.5.
4. **Missing closers.** If the walk has no closing step, the occurrence is D2.3. If the walk
   has one and the page does not print it, the occurrence is D2.4.
5. **Definitions.** The Define of a literal or an existing object is B4.1. Later printings of its
   value where the name should stand are B3.4.
6. **Gaps carry the sub-rule id** (`\grammargap{R2.1.4}{...}`), so G is counted by id, not by
   reason text.

Rule wording (approved 2026-11-28, now in grammar.tsv): R2 reads "Every step gives its
reason, and the reason given is what justifies it and points to a fact on the page"; D4 reads
"A calculation shows each step once and in order".

## Items

### B1 A name is introduced before it is used
- **B1.1** Every local a line uses has an introduction in scope. unit: a (line, local) use.
  violation: the term's binder for a displayed local has no Let/Suppose/Define/Obtain/Take line
  open at that point. not this: B3.1 (introduced, but two binders share the display).
  form: the introduction the binder's origin calls for. V 4,688 in 1,762 records.
  Split by `origin:` × `walk:` (check_B1 from SPLIT-B1, claude-23, with the statement origin
  limited to the type's leading binders; totals unchanged, 4,688):
  **lambda** 2,996 (no step 2,351, step 645): an intro'd binder the page never Lets;
  **match** 703 (590 / 113); **obtain** 745 (365 / 380); **let** 118 (5 / 113);
  **other** 110 (103 / 7: a binder of a quantifier nested in the statement or the term);
  **statement** 16 (all with a step; check_B1 puts the statement's binders in scope from the
  first line, so these are likely shadowing errors, see b94J01 below). "step" means the walk has a Step naming the local, so the
  printer dropped its introduction; "no step" means the walk never collected the binder.
  The statement cell was 2,074 before the fix: 1,457 of those locals are lambda-bound in the
  proof and share a name with a quantifier in the statement. Known false flag: b94J01
  `invariantFactors_append` flags n although its opening Let introduces n: the claim heading
  `\forall n' \in ...` seems to hide n (check precision).
  Level 1 (W10-VAL1, claude-28, 2026-11-30): 12/13 cases with 4 new bad rows read real (used after
  its scope closes b00J04, quantifier stripped by a reduction m02J06, used before its obtain t00A04,
  never introduced a02J07); b1-t96j04-unnamed-w still fails. Precision 4/15 real (seed 20261204, 1,252
  flags): 10 of the 11 false flags are names bound by notation the text parser does not know
  (D[…]_{f = x}, 'as n → ∞', 'for infinitely many x', dμ(t), ∂_y, \widetilde{f}, t_{TR}, reading
  letters), 1 the imaginary unit. Next: take uses from the printer's typed readings, not from text
  (own packet). t96J04's `w` is a hygienic binder (w._@…_hyg); counting erased hygienic names catches
  it but adds ≥ 47 flags on 21 records, those read false, so not adopted.
- **B1.2** The statement shows every hypothesis the proof uses. ready: unchecked.

### B2 Nothing is stated that the proof does not use
- **B2.1** A Define is used on the page after it. V 326 / 254.
- **B2.2** A let the term never uses is not printed. V 13 / 13.
- **B2.3** A fact the term never uses is not printed. V 385 / 288.
- **B2.4** A Define does not rename a local already named. V 27 / 23. Also the GEN-CARD alias
  card gap (paper_lemmas.py `_ALIAS_GAP`), which moves to this id.
- **B2.5** A Define is not restated while it is in scope. V 34 / 20.
- **B2.6** (from D4.6) A fact is printed once: no restatement of a fact already printed, either
  as stated (shape A) or as its transport re-reads it (shape B). V 973 / 752 (A 613, B 356, other 4).
  ready: split(shape), two dispatches.
- **B2.7** (from D4.7) Consecutive facts that each restate one fact print as one step. V 9 / 9.
  ready: one.
- B2.1–B2.5 ready: one each (the check names the binder); B2.1 and B2.3 are the larger ones.

### B3 One name, one object
- **B3.1** Two binders do not share one display (check_B3 a). V 247 / 203. ready: one (the
  display-disambiguation site).
- **B3.2** One binder keeps one display (b). V 9 / 5. ready: one.
- **B3.3** A formula does not show two objects with one letter (c). V 6 / 6. ready: one.
- **B3.4** A defined name, not its value, is printed where it stands (d). V 640 / 482.
  ready: split(where the value is printed: calc row, sentence formula, closer).
- **B3.5** One tag names one fact (e). V 0. ready: closed.
- **B3.6** An anchorless Take/Let does not bind a letter already carried by an anchored
  introduction in scope (f). kimi-2 2026-12-09 (C1 pilot): b94J02 "Take n = m".
- **B3.7** A cited fact's printed statement does not rebind a page letter (g). kimi-2
  2026-12-09 (C1 pilot): a94A01 "(∀μ, ∀s, …)" rebinding the page's s.

### B4 A definition introduces a new object
- **B4.1** Define names something new. unit: a Define. violation: the let value is a literal,
  a cast or anonymous constructor of one, or a variable in scope (GEN-EXT's
  `_introduces_no_new_object`). forms (not built): substitute the value and drop the Define
  (needs every place the name prints), or keep it as an abbreviation when the value is long.
  G 169 / 128; V 2 / 2 at ci-da8add3ff (check_B4, W10-B4 claude-29, 2026-11-30: m93J02 p0 = x0 and
  t01A04 a = e, both inside an \item block; both real). The check suppresses B4-variable where
  check_B2's alias test fires: a Define that renames a local already named stays B2.4 (27 at
  da8add3ff), so each occurrence has one flag (claude-16's decision). V is counted through the
  retired row B4.2 (one row holds one measure). The check's cast list repeats the nine casts in
  paper_walk.py: a cast added there must be added to check_B4.
  ready: a two-page printer packet for the two flags; the drop-and-substitute form is a discovery packet.

### R1 Every fact or lemma a step uses is cited
- **R1.1** A tagged local fact the step's term uses is cited in its zone. V 8,191 / 2,341
  (local steps 5,805, the main step 2,386). Split by `walk:` (check_R1 from SPLIT-R1, 30e10eb):
  **R1.1 premise** 2,466 (the walk listed the fact, so the printer dropped it; wave 3 W3-R1P);
  **R1.1 not-premise** 5,687 (the walk never collected it; a walk packet, after W3-R1P shows which
  premises a sentence can carry without reading worse); unknown 38.
- **R1.2** A module lemma the step's term uses is named. V 5,292 / 2,757 (main step 3,049,
  local 2,243). Split by `position:` and `walk:`: **R1.2 head** 117 (premise 33, not-premise 84;
  the form is "by Lemma k"); **R1.2 inner** 5,175 (5,117 not-premise; the walk does not record
  lemmas used inside a term). The head part includes compiler auxiliaries the check should exclude
  (b94J01 `…_unary`, t00J07 `attachRel.casesOn`): a precision fix to check_R1 comes before a build.
  Decided (Joe, 2026-11-29, via claude-27): every inner use is named, R1.2 as written: "we can always
  hide or compress such references later as a stylistic measure ... however only if we gather the
  info can we do this judiciously." Two packets: (a) the walk records on each Step every module
  lemma its term uses, with its path (direct argument / automation argument / inside a rewrite /
  under a binder); (b) the printer names them. If one pass over the term can also collect the local
  facts of R1.1 not-premise (same cause), (a) serves both.
- **R1.3** retired into R2.1.2 (V measure).
- **R1.4** No placeholder "a library lemma". V 0. ready: closed.
- **R1.5** retired into R2.1.1 (V measure: a fact with no reason whose proof is a named library
  theorem; 47 / 39 at this head).

### R2 Every step gives its reason, and the reason justifies it
R2.1 absent reasons (gaps, plus the checks' measure of bare sentences):
- **R2.1.1** A step's sentence gives its reason. unit: a Hence / We have / part sentence.
  forms (GEN-HENCE, GEN-IMM): cite the numbered premises; the head's data reading; the
  witness; a trivial head's reading under its precondition. G 5,972 / 3,184 (We have 3,579,
  Hence 1,619, First/Second 446, Hence the claim 215). V 47 (from R1.5).
  ready: split(the step's typed head has a reading: no / head unknown), then one data packet per
  head family (readings are data, not code).
- **R2.1.2** A calculation row gives its reason. forms (GEN-ALG): ring normalisation and numeral
  evaluation from data. G 2,613 / 1,372. V: D4.5's and R1.3's checks (0 now). ready: split(the
  row records a lemma: no (84% in GEN-ALG's sample) / lemma with only the "algebra" reading).
  The "no lemma" part is a discovery packet: where the row's justification is lost.
- **R2.1.3** An extensionality step names its pointwise reason. form (GEN-EXT): "since the two
  sides agree at every point (by (n))" / "since they have the same elements (by (n))".
  G 722 / 600. ready: one (pointwise proofs that are not a bare local fact).
- **R2.1.4** A closing step gives its reason. form (GEN-CLOSER): the procedure read from the
  closing term's head (closer-procedures.json). G 722 / 697. ready: split(head family:
  continuity, positivity, function-property automation, withheld theorem), one data packet each.
- **R2.1.5** A computation is a typed evaluation. form (GEN-IMM): "by evaluating both sides"
  when the goal has no variable. G 416 / 327. ready: one (computations with variables: say what is
  computed or cite).
R2.1 by proof class (second axis, Joe 2026-11-29 "yes to the dispatch"; SPLIT-R21, cand49). Every
R2.1 marker ends in " (<family>)", the class of the step's proof term (gap_class.py, data
gap-proof-classes.json); subrules.py assigns it one class row (measure gapclass) beside its site row
R2.1.1-.5. A packet fixes one class at every site. Projected G at q312 from the 320-page sample:
- **R2.1.a** lemma ~3,960: "by Lemma k" / the lemma's reading; precondition: the head has a citation
  reading or number and its instantiated statement is the claim. Split by namespace first.
  Joe 2026-11-29: a library lemma with no reading is cited by its Lean name for now
  (`\leanref{\texttt{N}}{N}`, counted per census by that mark); readings of Mathlib are deferred
  until everything else is done, since they would mean reading Mathlib recursively.
- **R2.1.b** trans ~1,520, "A rewrite chain names the lemmas it rewrites with": "rewriting with L₁
  and L₂". W4-TRANS found 0 of 100 sample trans gaps combine two numbered facts: they are simp/rw
  proof terms (30 one lemma + eq_self, now classed lemma by c0efef163; 26 several lemmas + eq_self;
  9 lemma chains). GRAMMAR.md rejects "by simplification", so the form waits on R2.1.a's readings.
- **R2.1.c** local ~1,130: "this is (n)"; the head is a bound fact Step in scope.
- **R2.1.d** rfl ~1,020: "by definition", or not printed when both sides print the same.
- **R2.1.e** constructor ~780: "since A and B" (And.intro) / "witnessed by w" (Exists.intro).
- **R2.1.f** ring ~600: "by expanding and collecting terms".
- **R2.1.g** linarith ~380: "by linear arithmetic from (i), (j)".
- **R2.1.h** match ~210: "by cases on x" (casesOn head).
- **R2.1.i** field ~120: "since x ∈ S" (Subtype.property).
- **R2.1.j** filter ~110: "eventually …, by (i)".
- **R2.1.k** unrecorded / other:* ~330: instrumentation, not a form (record the row's term).
- **R2.1.m** congr ~29/100 of trans, "A congruence step says what it applies the equation to".
- **R2.1.n** local_rewrite ~6/100 of trans, "from (i), rewriting with L"; waits on R2.1.a readings.
  m and n count under trans until gap_class emits those families (wordings recorded 2026-11-29).
- **R2.1.l** the remaining classes (each under ~100). Each becomes its own sub-rule when it is
  fixed. A remainder of fewer than ~10 flags is easy to fix and may need its own rule, but it is
  never a raw "exception" to some other rule (Joe 2026-11-29).
R2.2 wrong reasons (check_R2):
- **R2.2.1** "this is (n)" cites a fact the value uses. V 49 / 37.
- **R2.2.2** "by definition of x" covers what the value uses. V 21 / 18.
- **R2.2.3** A cited (n) is used by the value. V 32 / 13.
- **R2.2.4** A cited Lemma is mentioned by the value. V 0. closed.
- R2.2.1–R2.2.3 ready: one each.

### D1 A goal is stated before it is reduced or proved
- **D1.1** A part printed "Second" has a First. V 3 / 3. ready: one.
- **D1.2** A sufficiency target is a proposition. V 0. closed.
- **D1.3** A calculation's goal is stated before the chain. V 121 / 90. ready: one.

### D2 Every announced goal is proved under it and closed once
- **D2.1** A claim announced has something under it. V 1 / 1. ready: one.
- **D2.2** No empty sentence. V 2 / 2. ready: one.
- **D2.3** A block ends on its closer (the walk has none). V 999 / 662 (the block ends on an
  intro 314, witness 294, assume 217, obtain 129, define 40). ready: split(the last Step's kind),
  about four dispatches.
- **D2.4** The walk's closer is printed. V 53 / 46. ready: one.
- **D2.5** A reduction at the end of a proof or block is closed. V 968 / 771 (proof end 503,
  block end 431, reason in the walk not printed 34). ready: split(proof / block / unprinted reason).
  Proof-end split (W10-D25, codex-7, 2026-11-30; 303 non-slow proof-end flags at ci-da8add3ff,
  classified from the final reduction Step's proof term beneath its transports; flags / sole pages):
  - **D2.5a** The proof ends in a constructor (And.intro 26, Exists.intro 16, Or.inl/inr 2) whose
    argument proves the reduced goal: the walk stops at the constructor head and never prints that
    argument's proof. 44 / 17; exactly one argument matches the reduced goal in 20 (the fix), several
    in 7, none in 18.
  - **D2.5b** The terminal theorem is already printed as a closer, but at a middle row of the reduction
    chain, not after its last goal. 16 / 12. W8's adjacent-last-goal reorder leaves it on purpose.
  - **D2.5c** The terminal theorem's proposition agrees with the reduced goal only after normalisation.
    75 / 40. Form: a marked gap until the typed equality is represented.
  - **D2.5d** Other terminals, by typed family: named theorem, heterogeneous (44 / 11; the commonest
    terminal occurs twice), transitivity (34 / 4), eliminator or transport (23 / 11), calculus combinator
    (23 / 14), reflexivity (18 / 12), local fact (10 / 4), projection (8 / 5), inferred instance (5 / 1),
    other constructors (3 / 2). Each family is its own packet when ranked; under 10 they are fixed with
    a neighbour or get their own id.
  - **D2.5e** The reduced goal's proof is printed, but above its reduction: a calc display comes before
    the "It suffices to show" it proves, so the page ends on the reduction (W10-VAL1, claude-28: t96J05,
    m93J06, t99A02 rp2Proj_factor_aux_continuous_edge_neg). W8's reorder pairs only a closer Step with its
    reduction, not a display. Typed test: the reduction's after_expr matches an earlier display in the
    same block. Not counted; these pages may sit in D2.5d's transitivity family, so count it from the
    classification before ranking.
  The check emits one reason for all five ("sufficiency end"), so they are counted from the
  classification, not from flags, until check_D2 emits the class (then a subrules.tsv row each).
- **D2.5g** A block's final closer proves the goal the block worked toward (kimi-1,
  E-paperprinter-cleanup pilot step 2, 2026-12-09): the owner's typed proposition peeled under its
  block's leading intro/assume Steps (b94J02 part (c): after "suppose D² = D" the goal is
  tr D = rank D, the closer proves tr D = dim_K im f, the closing `rw` never printed), or the
  typed pointwise goal an ext announcement states (b94J02 part (b): after `ext i j` the goal is
  the entry C(i, j) = 0, the closer proves C = 0). Not owed: a Step of the block before the
  closer already states that goal. Typed comparison via render's `_typed_equal`; no census run
  yet (pilot: three aligned pages; test_check_D2_stops_short.py).
- **D2.6** A goal is closed once. V 371 / 228. ready: one.
- **D2.7** A closer comes after its proof. V 156 / 101. ready: one.
- **D2.8** A block opens on its own goal, not a stale one. V 437 / 335 (intro 277, assume 158).
  ready: split(intro / assume).
- **D2.9** A walk cut by its budget does not read as complete. V 0. closed.

### D3 A proof form reads as what it is
- **D3.1** A case split names its alternatives once. V 1. **D3.2** A proof by contradiction states its
  supposition. V 8. **D3.3** A decision procedure's refutation is not an argument. V 2.
  **D3.4** No numeral compared strictly with itself. V 0, closed. D3.1–D3.3 ready: one each, or one
  dispatch together (11 records).

### D4 A calculation shows each step once and in order
- **D4.1** No row repeated. V 6. **D4.2** Rows in the term's order. V 0, closed.
  **D4.3** Each row follows from the one before. V 13 / 12. **D4.4** No term step lost between rows.
  V 3 / 2. ready: one each.
- **D4.5** retired into R2.1.2. **D4.6**, **D4.7** moved to B2.6, B2.7.

### L1 A sentence appears with its step, under its assumptions
- **L1.1** A step is recorded under the hypotheses it depends on (check_L1 a; off by default:
  36 of 47 flags false on t01A03 + a96A07). ready: unchecked until its precision is fixed.
- **L1.2** A fact's sub-claim sits where the walk put it (b). V 3 / 3. ready: one.
- **L1.3** A rewrite piece belongs to its sentence's goal (c). V 54 / 41. ready: one.
  W10-VAL1 (claude-28, 2026-11-30): an argument's rewrite is flagged only when it is printed as a
  sufficiency reduction of the step (the piece has a goal-run row); a display in its own place is clean.
  L1 29 -> 14 flags at ci-da8add3ff; read of all 14: 11 real, so L1 stays at level 1. Open: a reduction
  that continues the one before it in the same step (t97J04 raw_mem) needs a typed continuity test.

### V1 Mathematical words only
- **V1.1** No Lean name cut into words. V 402 / 211. ready: one data packet (readings for the
  names: 35 names in all (W10-V11, codex-12: 39 was a miscount; all 35 have a reading at 150153900); three give 328 of the 514 V1 flags: apm_t00a05_IsC2 154,
  apm_m98a06_InH10Pi 100, APMM02A03Plane 74).
- **V1.2** No raw Lean name. V 112 / 60. ready: same packet.

### T1 A formula denotes what the term denotes
- **T1.1** Grouping read by ordinary precedence is the term's. V 10 / 8. **T1.2** No minus sign
  directly before a negation. V 4 / 4. **T1.3** A pointwise power applied to an argument prints as the
  power of the value. V 1. **T1.4** (new, W10-T1COV) The body of a sum, product or subscripted
  sup/inf/lim/max/min ends where the term's body ends; convention (claude-16): an integral's body ends at
  its \mathrm{d}x, a sum's body is the following multiplicative term, up to the next top-level +, -,
  relation or comma. V 4 / 2 (a96J08). At ci-da8add3ff with the W10-T1COV patch (claude-10, 2026-11-30):
  T1 decides 8,094 of 8,778 records (92.2%, was 78.6%); 35 flag rows, 20 of them new and all read real
  (13 a sum times a factor printed as a sum over the product, T1.1; 4 T1.4; 3 an unparenthesised sum
  inside a product, T1.1). Not judged: a sum that is a whole side of a relation (not an arithmetic node).
  Second patch (same day): 8,662 of 8,778 records decided (98.7%); 41 flag rows on 27 records, the
  6 new ones real (a function x \mapsto ... as an unparenthesised operand of a product or composition,
  T1.1). Left undecided: 116 records (53 "leaf prints differently alone", 63 spread over constructs
  of at most 5 records each). Before the second patch: 777 rows that did not parse (application after a braced exponent 161, set-builder 143,
  cases 126, square brackets 93, \arg 69, ...), 559 printed groups the parser cannot read. The bad
  validation rows are pages as printed: re-point them when the printer fixes those pages.

### T2 No fact holds only by a Lean convention
- **T2.1** in the statement. V 7 / 7. **T2.2** in a proof fact. V 52 / 39. ready: one each
  (form: the mathematical side condition, e.g. the sum over n ≥ 1).
  Level 2 (W10-VAL1, claude-28, 2026-11-30): 10/10 cases (one bad case per reason the check emits,
  two good cases where a hypothesis rules out the point); precision 13/15 real (seed 20261203, 59 flags
  at ci-da8add3ff). The 2 not real are one check defect, both m00A06 `hsign_bound`: an a.e. fact whose
  convention point (x = 0) is a null set for the fact's measure, so it holds on paper without 0⁻¹ = 0.
  Open, check side: a typed test that the convention point is null for the measure; until then those
  2 flags are known false, not a printer remainder.

## Dispatch plan
- Two check changes first, so the large items split by cause: check_B1 emits the binder origin;
  check_R1 emits premise-or-not and head-or-inner. One packet.
- Rough count of build dispatches to bring every V to 0: about 45. Most small items are one
  dispatch each, and several can share one (D3, T1, V1).
- The large items, after their splits: B1.1 ≈ 5, R1.1 2, R1.2 2, B2.6 2, B3.4 3, D2.3 4,
  D2.5 3, D2.8 2.
- Reducing G is data work on R2.1.1, R2.1.2 and R2.1.4: readings per head family. It is
  reported apart from the push gate.
- FORM-TAGS (gen3) records which site printed each sentence; with it, every split above
  becomes a count instead of a check change.
