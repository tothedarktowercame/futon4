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
_last = {"key": None, "value": None, "error": None}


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
    _last.update(key=key, value=None, error=None)
    try:
        _last["value"] = _walk(row, constants)
    except BaseException as ex:
        _last["error"] = ex
        raise
    return _last["value"]


def _walk(row, constants):
    from mfuton.lean.blueprint_render.paper_proof_walk import render as R
    from mfuton.lean.blueprint_render.paper_walk import ApmPaperPrinter
    table, layer, source = _module(row["module"], constants)
    ci = table.get(row["declaration"])
    if ci is None:
        return None
    cap, sentences = [], {}
    orig_gp, orig_s = R._gather_prelude, R._sentence

    def gp(steps):
        cap.append(list(steps))
        return orig_gp(steps)

    def sentence(step, has_block=False, *, apm_policy=False):
        out = orig_s(step, has_block, apm_policy=apm_policy)
        sentences[id(step)] = out
        return out

    orig_pass = R._proof_body_pass

    def one_pass(*a, **k):
        # R1Z-OFF (claude-26, 2026-11-29): since W4-LOCAL the render may run a second pass (a fact
        # numbered but cited by no printed line is excluded and the body re-rendered).  The page is
        # the last pass; an earlier pass's Steps carry stale numbers, so keep only the last.
        cap.clear()
        sentences.clear()
        return orig_pass(*a, **k)

    R._gather_prelude, R._sentence, R._proof_body_pass = gp, sentence, one_pass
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
    return (cap, sentences) if cap else None
