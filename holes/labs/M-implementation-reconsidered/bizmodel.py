"""bizmodel: business models as data that compose (claude-10 with Joe,
2026-12-09). A first kernel, for M-implementation-reconsidered.

Joe, 2026-12-09: "it would be better if we could continue to adapt the IG 2.0
and ValueFlow material so that we could reason about business models
computationally ... business models would compose, effectively, business
models would just be 'a form of software'."

It reworks two pilots: claude-9's island (futon7 E-island-cybersyn: ADICO
statements on the edges of a Leontief matrix) and claude-5's chain-and-rules
sketch (~/notes/claude-5/incubator-defproject.clj, end).

A MODEL is a plain dict, so it can be written as EDN or JSON:

  agents      names. Two models that name the same agent mean the same agent;
              that is how composition joins them.
  recipes     ValueFlows RecipeProcess: {name, by, hasRecipeInput,
              hasRecipeOutput}, each flow a RecipeFlow {action,
              resourceConformsTo, resourceQuantity}, per unit of the first output.
  intents     ValueFlows Intent. With a provider it is an offer
              (availableQuantity, optional price); with a receiver it is a
              request (resourceQuantity). These are the model's interface:
              what it exports and what it imports.
  agreements  ValueFlows Agreement: {name, stipulates, stipulatesReciprocal}
              (lists of Commitment), plus the IG statements that are its terms.
  statements  Institutional Grammar 2.0. Regulative: A attributes, D deontic
              (must / must not / may), I aim, Bdir and Bind objects, Cac
              activation condition, Cex execution constraint, O or else (a
              nested statement). Constitutive: E constituted entity, M modal,
              F constitutive function, P constituting properties.
  costs       {resource: months of fee to rebuild it}, used for lock-in.

Class and property names are ValueFlows' (valueflo.ws/specification/all_vf.html,
read 2026-12-09). Component symbols are IG 2.0's (Frantz and Siddiki's
codebook, arXiv:2008.08937, as tabulated in the IG Parser paper,
arXiv:2505.13393). The action names (use, consume, work, transfer,
deliver-service, cite) are from memory of the ValueFlows action list, which
that page does not give. The split below into actions that use a resource up
and actions that leave it in place is this file's reading, not ValueFlows'.

What can be computed
  compose       join models: each request met by another model's offer becomes
                an Agreement with a Commitment, its reciprocal payment, and the
                two IG statements that hold it (deliver or else; pay or else).
                Requests nobody meets stay open: they are what the composite
                still has to buy outside or build.
  extend        a model plus a few more needs (a kitchen from a fruit stall).
  shortfall     what a provider would have to add to serve a customer.
  requirements  everything a month's demand calls for, down the recipes.
                Inputs that are used up add across customers; inputs that are
                only used (a platform capability) are needed once, at the
                highest level anyone needs.
  duality       REA's check: commitments with nothing promised in return.
  conflicts     the same agent both obliged and forbidden to do the same thing.
  unenforced    must / must not with no or-else.
  exit_cost     what an agent pays to leave an agreement, read off its terms.
  run           rules over a record of EconomicEvents: commitments kept or
                short, statements kept or broken, or-elses set off.

Run: python3 -I bizmodel.py   (prints the worked example and checks it)
"""
import copy

LEFT_IN_PLACE = {"use", "cite", "deliver-service"}     # the resource is still there afterwards
EPS = 1e-9


# --- forms ------------------------------------------------------------------
def flow(action, spec, qty=1.0):
    return {"action": action, "resourceConformsTo": spec, "resourceQuantity": qty}


def recipe(name, by, inputs, outputs):
    return {"name": name, "by": by, "hasRecipeInput": list(inputs), "hasRecipeOutput": list(outputs)}


def offer(provider, action, spec, qty, price=None):
    return {"provider": provider, "action": action, "resourceConformsTo": spec,
            "availableQuantity": qty, "price": price}


def request(receiver, action, spec, qty):
    return {"receiver": receiver, "action": action, "resourceConformsTo": spec, "resourceQuantity": qty}


def commitment(provider, receiver, action, spec, qty):
    return {"provider": provider, "receiver": receiver, "action": action,
            "resourceConformsTo": spec, "resourceQuantity": qty}


def regulative(A, D, I, Bdir=None, Bind=None, Cac=None, Cex=None, O=None, **extra):
    assert D in ("must", "must not", "may"), D
    return {"A": A, "D": D, "I": I, "Bdir": Bdir, "Bind": Bind, "Cac": Cac, "Cex": Cex, "O": O, **extra}


def constitutive(E, M, F, P=None, Cac=None, O=None):
    return {"E": E, "M": M, "F": F, "P": P, "Cac": Cac, "O": O}


def agreement(name, stipulates=(), reciprocal=(), statements=()):
    return {"name": name, "stipulates": list(stipulates), "stipulatesReciprocal": list(reciprocal),
            "statements": list(statements)}


def model(name, agents=(), recipes=(), intents=(), agreements=(), statements=(), costs=None):
    return {"name": name, "agents": list(agents), "recipes": list(recipes), "intents": list(intents),
            "agreements": list(agreements), "statements": list(statements), "costs": dict(costs or {})}


def offers(m):
    return [i for i in m["intents"] if "provider" in i]


def requests(m):
    return [i for i in m["intents"] if "receiver" in i]


def all_statements(m):
    return m["statements"] + [s for a in m["agreements"] for s in a["statements"]]


def say(s):
    """An IG statement as a sentence."""
    if "E" in s:
        return f"{s['E']} {s['M'] or ''} {s['F']} {s['P'] or ''}".replace("  ", " ").strip()
    parts = [s["A"], s["D"], s["I"], s["Bdir"], f"to {s['Bind']}" if s["Bind"] else None,
             f"when {s['Cac']}" if s["Cac"] else None, s["Cex"]]
    out = " ".join(str(p) for p in parts if p)
    return out + (f", or else {say(s['O'])}" if s["O"] else "")


# --- composition --------------------------------------------------------------
def compose(name, *models):
    """Join models. A request is met by an offer of the same action and resource from another
    agent. A resource that is left in place by the action serves every request up to the level
    offered; one that is used up is shared out until it is gone."""
    m = model(name)
    for part in models:
        part = copy.deepcopy(part)
        m["agents"] += [a for a in part["agents"] if a not in m["agents"]]
        for key in ("recipes", "intents", "agreements", "statements"):
            m[key] += part[key]
        m["costs"].update(part["costs"])
    offs, still_open = offers(m), []
    left = {id(o): o["availableQuantity"] for o in offs}
    for r in requests(m):
        need, got = r["resourceQuantity"], 0.0
        for o in offs:
            if (o["action"], o["resourceConformsTo"]) != (r["action"], r["resourceConformsTo"]) \
                    or o["provider"] == r["receiver"] or got >= need - EPS:
                continue
            if r["action"] in LEFT_IN_PLACE:
                take = max(0.0, min(need, o["availableQuantity"]) - got)
            else:
                take = min(need - got, left[id(o)]); left[id(o)] -= take
            if take <= EPS:
                continue
            got += take
            spec, prov, recv = r["resourceConformsTo"], o["provider"], r["receiver"]
            give = commitment(prov, recv, r["action"], spec, take)
            pay = [commitment(recv, prov, "transfer", "money", o["price"] * take)] if o["price"] else []
            terms = [regulative(prov, "must", "provide", f"{take:g} {spec}", recv, Cex="each month",
                                O=regulative(recv, "may", "obtain", spec, Cex="elsewhere"))]
            if pay:
                terms.append(regulative(recv, "must", "pay", f"{o['price'] * take:g} for {spec}", prov,
                                        Cex="each month", O=regulative(prov, "may", "stop providing", spec)))
            m["agreements"].append(agreement(f"{prov} -> {recv}: {spec}", [give], pay, terms))
        if got < need - EPS:
            still_open.append({**r, "resourceQuantity": need - got})
    m["intents"] = offs + still_open
    return m


def extend(base, name, agent=None, intents=(), recipes=(), statements=(), costs=None):
    """A new model: `base` plus more. `agent=(old, new)` renames an agent throughout. A request for
    something the base already asks for replaces it if larger."""
    m = copy.deepcopy(base); m["name"] = name
    if agent:
        old, new = agent

        def ren(x):
            if isinstance(x, dict):
                return {k: ren(v) for k, v in x.items()}
            if isinstance(x, list):
                return [ren(v) for v in x]
            return new if x == old else x
        m = ren(m); m["name"] = name
    for i in intents:
        same = [j for j in m["intents"] if "receiver" in i and "receiver" in j and
                (j["receiver"], j["action"], j["resourceConformsTo"]) == (i["receiver"], i["action"], i["resourceConformsTo"])]
        if same:
            same[0]["resourceQuantity"] = max(same[0]["resourceQuantity"], i["resourceQuantity"])
        else:
            m["intents"].append(copy.deepcopy(i))
    m["recipes"] += copy.deepcopy(list(recipes)); m["statements"] += copy.deepcopy(list(statements))
    m["costs"].update(costs or {})
    return m


def shortfall(customer, provider):
    """What `provider` would have to add to serve `customer`: {resource: quantity}."""
    mine = {(r["receiver"], r["resourceConformsTo"]) for r in requests(customer)}
    joined = compose("probe", customer, provider)
    return {r["resourceConformsTo"]: r["resourceQuantity"] for r in requests(joined)
            if (r["receiver"], r["resourceConformsTo"]) in mine}


# --- requirements down the recipes ----------------------------------------------
def requirements(m, demand):
    """Everything a month's `demand` ({resource: quantity}) calls for, down the recipes.
    Returns (bought, levels): `bought` are resources no recipe here makes, added up; `levels`
    are resources that are only used, needed once at the highest level any use asks for.
    Recipes must not form a cycle (the island's Leontief inverse handles cycles; this does not)."""
    made_by = {r["hasRecipeOutput"][0]["resourceConformsTo"]: r for r in m["recipes"]}
    bought, levels = {}, {}

    def need(spec, qty, seen=()):
        assert spec not in seen, f"recipes form a cycle through {spec}"
        r = made_by.get(spec)
        if r is None:
            bought[spec] = bought.get(spec, 0.0) + qty
            return
        per = r["hasRecipeOutput"][0]["resourceQuantity"]
        for f in r["hasRecipeInput"]:
            if f["action"] in LEFT_IN_PLACE:
                levels[f["resourceConformsTo"]] = max(levels.get(f["resourceConformsTo"], 0.0), f["resourceQuantity"])
            else:
                need(f["resourceConformsTo"], qty * f["resourceQuantity"] / per, seen + (spec,))

    for spec, qty in demand.items():
        need(spec, qty)
    done = {}
    while True:                                        # what it takes to keep each level up
        todo = {s: l for s, l in levels.items() if done.get(s, 0.0) < l - EPS}
        if not todo:
            return bought, levels
        for spec, lvl in todo.items():
            if spec in made_by:
                need(spec, lvl - done.get(spec, 0.0))
            done[spec] = lvl


# --- checks -----------------------------------------------------------------------
def duality(m):
    """REA duality: agreements in which something is promised and nothing is promised back."""
    return [a["name"] for a in m["agreements"] if a["stipulates"] and not a["stipulatesReciprocal"]]


def conflicts(m):
    """Pairs of regulative statements that oblige (or permit) and forbid the same agent the same
    thing, under the same activation condition or with one of them unconditional."""
    ss = [s for s in all_statements(m) if "A" in s]
    out = []
    for i, s in enumerate(ss):
        for t in ss[i + 1:]:
            if (s["A"], s["I"], s["Bdir"]) == (t["A"], t["I"], t["Bdir"]) and \
                    {s["D"], t["D"]} in ({"must", "must not"}, {"may", "must not"}) and \
                    (s["Cac"] == t["Cac"] or None in (s["Cac"], t["Cac"])):
                out.append((say(s), say(t)))
    return out


def unenforced(m):
    return [say(s) for s in all_statements(m) if "A" in s and s["D"] != "may" and not s["O"]]


def exit_cost(m, agent, counterparty):
    """What `agent` pays to leave its agreements with `counterparty`, in months of fee, read off
    the terms: or-elses of the form 'must pay N months' attached to terminating, plus the cost of
    rebuilding anything the counterparty may withhold (from m['costs'])."""
    total, why = 0.0, []
    for a in m["agreements"]:
        for s in a["statements"]:
            if "A" not in s:
                continue
            o = s["O"]
            if s["A"] == agent and s["I"] == "terminate" and o and o.get("months"):
                total += o["months"]; why.append(say(s))
            if s["A"] == counterparty and s["D"] == "may" and s["I"] == "withhold":
                total += m["costs"].get(s["Bdir"], 0.0); why.append(say(s))
    return total, why


# --- rules over a record ---------------------------------------------------------------
def _matches(event, pattern):
    return all(event.get(k) == v for k, v in pattern.items())


def run(m, events, facts=()):
    """Read a record of EconomicEvents against the model. Returns (commitments, statements):
    each commitment with the quantity that happened; each statement that names an `event`
    pattern with 'kept' or 'broken' and the or-else a breach sets off. A statement whose Cac is
    not among `facts` is 'idle'."""
    kept = []
    for a in m["agreements"]:
        for c in a["stipulates"] + a["stipulatesReciprocal"]:
            pat = {k: c[k] for k in ("provider", "receiver", "action", "resourceConformsTo")}
            done = sum(e.get("resourceQuantity", 0.0) for e in events if _matches(e, pat))
            kept.append({"agreement": a["name"], "commitment": c, "happened": done,
                         "short": max(0.0, c["resourceQuantity"] - done)})
    ruled = []
    for s in all_statements(m):
        if "A" not in s or "event" not in s:
            continue
        if s["Cac"] and s["Cac"] not in facts:
            ruled.append({"statement": say(s), "status": "idle", "or_else": None}); continue
        happened = any(_matches(e, s["event"]) for e in events)
        broken = (s["D"] == "must" and not happened) or (s["D"] == "must not" and happened)
        ruled.append({"statement": say(s), "status": "broken" if broken else "kept",
                      "or_else": say(s["O"]) if broken and s["O"] else None})
    return kept, ruled
