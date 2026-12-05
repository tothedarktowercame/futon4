"""walk_once (claude-23, GEN-STALL): one paper walk per census record, shared by the checks that
re-walk (check_D1, check_D2).  Before: each check ran its own `proof_body`, with the walk's
per-proof memo tables off (they are opened by `ApmPaperPrinter.proof_walk`, which the census goes
through and the checks did not), so a record cost two uncached walks.

walk(row, constants) -> (layouts, sentences): every Step list `_layout` laid out (the last is the
proof's final list) of the render's LAST pass, and the sentence `_sentence` made for each Step, by id(step).  The result, or
the exception the walk raised (a timeout included), is kept for the record last walked, so the
second check reuses it instead of walking again."""
RULE = None
_MOD = {}
_last = {"key": None, "value": None, "error": None, "dropped": []}


def _module(module, constants):
    hit = _MOD.get(module)
    if hit is None:
        import paper_walk_test as T
        from mfuton.lean.blueprint_render.library_statements import LibraryStatements
        from mfuton.lean.blueprint_render.project_display_layer import project_display_layer, with_module_namespaces
        table = constants(module)
        layer = with_module_namespaces(project_display_layer("apm-proofs", home=T.REPO), list(table.values()))
        if "__lib__" not in _MOD:
            _MOD["__lib__"] = LibraryStatements(__import__("pathlib").Path(__import__("os").environ["MFUTON_TYPED_TEST_LIBRARY"]))
        for k in [k for k in _MOD if k != "__lib__"]:  # one module at a time: shards are module-sorted
            del _MOD[k]
        hit = _MOD[module] = (table, layer, T.SOURCE / module.split(".")[1] / "lean/Main.lean")
    return hit


_RANGES = {}


def _ranges(module):
    """The module's declaration ranges as statement_dump reads them (None when the corpus has none)."""
    if module not in _RANGES:
        import paper_walk_test as T
        provider = T.EmitPythonEntitySurfaceProvider("", corpus_root=str(T.CORPUS))
        _RANGES.clear()  # one module at a time
        _RANGES[module] = getattr(provider, "declaration_ranges_for_module", lambda _m: None)(module)
    return _RANGES[module]


def walk(row, constants):
    key = (row["module"], row["declaration"])
    if _last["key"] == key:
        if _last["error"] is not None:
            raise _last["error"]
        return _last["value"]
    _last.update(key=key, value=None, error=None, dropped=[])
    try:
        _last["value"] = _walk(row, constants)
    except BaseException as ex:
        _last["error"] = ex
        raise
    return _last["value"]


def dropped_rows(row):
    """The reduction rows the reorder took off the page in the last pass of this record's walk."""
    return list(_last["dropped"]) if _last["key"] == (row["module"], row["declaration"]) else []


def rows_dropped(steps_in, steps_out, typed_equal):
    """D2.5f: the reduction rows of `steps_in` that `steps_out` (the reorder's result) no longer carries
    and that the page still owes.

    A row is a step of the proof when its typed before and after are different propositions.  It is
    carried when a row with typed-equal before and typed-equal after is on a rewrite chain or a merged
    conclusion of `steps_out` (typed equality, not object identity: a pass that rebuilds a row it
    still prints must not read as a drop).  A row that is not carried is still not owed when the closer (the Step just before
    the row's own reduction in `steps_in`) proves a proposition typed-equal to that row's before, or
    to the before/after of an earlier row of the same chain: the page has then already reduced to the
    proposition the closer proves, and the row only runs on from it to the walk's last goal
    (W10-D25b's middle-row cut; claude-16's ruling 2026-12-01).  Only the row's own chain and its own
    closer are consulted, so a row of another chain that happens to start at this closer's
    proposition exempts nothing.  Typed data only.
    """
    def pair(r):
        b, a = getattr(r, "before_expr", None), getattr(r, "after_expr", None)
        return (b, a) if b is not None and a is not None else None

    carried = []
    for st in steps_out:
        if st is None:
            continue
        for r in (list(getattr(st, "rewrite_chain", None) or ())
                  + list(getattr(st, "apm_merged_conclusion_rows", None) or ())):
            if pair(r):
                carried.append(pair(r))
    owed = []
    for i, st in enumerate(steps_in):
        chain = list(getattr(st, "rewrite_chain", None) or ()) if st is not None else []
        closer = getattr(steps_in[i - 1], "expr", None) if i > 0 and steps_in[i - 1] is not None else None
        reached = False  # an endpoint at or before this row's before equals the closer's proposition
        for r in chain:
            p = pair(r)
            if p is None:
                continue
            if closer is not None and not reached and typed_equal(closer, p[0]):
                reached = True
            if (not typed_equal(p[0], p[1]) and not reached
                    and not any(typed_equal(b, p[0]) and typed_equal(a, p[1]) for b, a in carried)):
                owed.append(r)
            if closer is not None and not reached and typed_equal(closer, p[1]):
                reached = True
    return owed


def _walk(row, constants):
    from mfuton.lean.blueprint_render.paper_proof_walk import render as R
    from mfuton.lean.blueprint_render.paper_walk import ApmPaperPrinter
    table, layer, source = _module(row["module"], constants)
    ci = table.get(row["declaration"])
    if ci is None:
        return None
    cap, sentences = [], {}
    orig_gp, orig_s = R._gather_prelude, R._sentence
    # claude-25, 12-05: the G1 base-wins check (mfuton `_BASE_PROBE_RENDER`) renders a dry probe
    # pass after the page's own pass, through `_proof_body_pass_impl`, so `one_pass` below never
    # clears it and its Steps became the "last pass": R1 then read numbering the page does not
    # have (a03J06 heq, "uses (17)=heq, not cited").  The probe's Steps and sentences are skipped.
    probe = getattr(R, "_BASE_PROBE_RENDER", None)

    def gp(steps):
        if probe is not None and probe.get():
            return orig_gp(steps)  # the G1 base-wins probe is a dry pass, not the page
        cap.append(list(steps))
        return orig_gp(steps)

    def sentence(step, has_block=False, *, apm_policy=False):
        out = orig_s(step, has_block, apm_policy=apm_policy)
        if probe is not None and probe.get():
            return out
        sentences[id(step)] = out
        return out

    orig_pass = R._proof_body_pass
    # W11 keep-rows (claude-29): rows the reduction reorder takes off the page.  A chain row whose
    # typed before and after are different propositions is a step of the proof; when it is on a
    # rewrite chain going into the reorder and on no chain (and no merged conclusion) coming out,
    # the page skips that step.  Recorded for check_D2 (D2.5f); read with `dropped_rows()`.
    dropped = _last["dropped"] = []
    orig_reorder = R._reorder_post_conclusion_reduction_chains

    def reorder(steps):
        steps = list(steps)
        out = orig_reorder(steps)
        dropped.extend(rows_dropped(steps, out, R._typed_equal))
        return out

    def one_pass(*a, **k):
        # R1Z-OFF (claude-26, 2026-11-29): since W4-LOCAL the render may run a second pass (a fact
        # numbered but cited by no printed line is excluded and the body re-rendered).  The page is
        # the last pass; an earlier pass's Steps carry stale numbers, so keep only the last.
        cap.clear()
        sentences.clear()
        dropped.clear()
        return orig_pass(*a, **k)

    R._gather_prelude, R._sentence, R._proof_body_pass = gp, sentence, one_pass
    R._reorder_post_conclusion_reduction_chains = reorder
    # The census page is rendered by statement_dump inside the declaration-range scope and the
    # page-numbering scope.  Outside them a local theorem is not numbered ("by Lemma 16" reads
    # "by \\texttt{name}") and a row that carries such a citation is a reasonless row, so the
    # passes after the walk treat it differently: the re-walk then was not the page's walk
    # (m03J05 forcing_differentiable: the reorder dropped a row the page merges into its
    # conclusion).  Walk as the census does (claude-29, 2026-12-01).
    from contextlib import nullcontext
    from mfuton.lean.blueprint_render.paper_lemmas import declaration_ranges_scope, page_numbering_scope
    ranges = _ranges(row["module"])
    try:
        with (declaration_ranges_scope(ranges) if ranges is not None else nullcontext()), \
                page_numbering_scope(row["declaration"], table, source):
            ApmPaperPrinter.proof_walk(ci, layer, source, const_table=table, dep_table=_MOD["__lib__"])
    finally:
        R._gather_prelude, R._sentence, R._proof_body_pass = orig_gp, orig_s, orig_pass
        R._reorder_post_conclusion_reduction_chains = orig_reorder
    return (cap, sentences) if cap else None
