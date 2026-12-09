"""Max-Neef in compositional terms: a worked example of the needs ledger
(claude-9 with Joe, 2026-12-09). Illustrative numbers, chosen to show the
algebra, not measured.

Two compositions, both matrix products, both keeping each need separate:

1. Along the supply chain (Leontief): what a unit of final output carries
   from every upstream sector. Embodied = D (I - A)^-1, where D[n, j] is the
   debt (or gain) sector j adds directly on need n per unit it makes. This
   is how environmentally extended input-output analysis computes embodied
   carbon; here there are nine rows instead of one, and no row is converted
   into another.
2. Along the satisfier chain (Max-Neef: economic goods -> satisfiers ->
   needs): needs reached = S G, where G maps goods to a client's
   functionings and S maps functionings to its people's needs. A negative
   entry (an inhibiting effect, such as lock-in) propagates through the
   product like any other.

Run: python3 -I needs_ledger.py
"""
import numpy as np

NEEDS = ["Subsistence", "Protection", "Affection", "Understanding",
         "Participation", "Idleness", "Creation", "Identity", "Freedom"]
N = {n: i for i, n in enumerate(NEEDS)}

# --- 1. supply chain: model provider -> Triangle Cubed platform -> clinic ---
SECT = ["model provider", "TC platform", "clinic"]
A = np.array([[0, 0.2, 0.0],    # platform uses 0.2 of model output per unit
              [0, 0.0, 0.1],    # clinic uses 0.1 of platform per unit
              [0, 0.0, 0.0]])
L = np.linalg.inv(np.eye(3) - A)
debt = np.zeros((9, 3)); gain = np.zeros((9, 3))
debt[N["Identity"], 0] = 0.5      # contributors' work used without attribution
debt[N["Freedom"], 0] = 0.3       # lock-in to one provider
debt[N["Creation"], 1] = 0.2      # keepers' own work crowded out
gain[N["Understanding"], 1] = 0.4 # client staff can read and change the tool
gain[N["Freedom"], 1] = 0.3       # data and formats travel
gain[N["Protection"], 2] = 1.0    # care
gain[N["Subsistence"], 2] = 0.2

unit = np.array([0, 0, 1.0])      # one unit of the clinic's final output
emb_debt, emb_gain = debt @ L @ unit, gain @ L @ unit

# --- 2. satisfier chain: goods -> clinic functionings -> patients' needs ---
GOODS = ["open scheduling tool", "locked-in scheduling tool"]
FUNCS = ["appointments kept", "records the clinic controls", "staff can change workflow"]
G = np.array([[1.0, 1.0],         # both keep appointments
              [0.8, -0.5],        # locked-in: records held by the vendor
              [0.6, -0.4]])       # locked-in: workflow fixed by the vendor
S = np.zeros((9, 3))
S[N["Protection"], 0] = 1.0; S[N["Subsistence"], 0] = 0.3
S[N["Protection"], 1] = 0.4; S[N["Understanding"], 1] = 0.6; S[N["Identity"], 1] = 0.3
S[N["Participation"], 2] = 0.7; S[N["Creation"], 2] = 0.4; S[N["Freedom"], 2] = 0.3
reached = S @ G

if __name__ == "__main__":
    print("1. Embodied in one unit of clinic output (debt / gain, per need)")
    for n in NEEDS:
        d, g = emb_debt[N[n]], emb_gain[N[n]]
        if d or g:
            print(f"   {n:14s} debt {d:5.3f}  gain {g:5.3f}")
    print("\n2. Needs reached per unit of each good (S G)")
    print(f"   {'':14s} " + "  ".join(f"{g[:12]:>12s}" for g in GOODS))
    for n in NEEDS:
        r = reached[N[n]]
        if r.any():
            print(f"   {n:14s} " + "  ".join(f"{x:12.2f}" for x in r))
