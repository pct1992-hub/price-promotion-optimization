"""Check the price search against random starting prices.

Author: Peter Thompson
Run from the project folder: python tests/check_price_search.py
The search looks at a few thousand combinations, not every one, so this shows how close it gets.
"""
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parents[1] / "python"))
from plan_functions import *

p, rng = load_plan_data(), np.random.default_rng(1)
for mode in ("dollars", "percent"):
    a = default_assumptions(promo_prices=mode)
    t, cand = terms_from(p, a), candidate_prices(p.inp, a)
    profit = lambda q: evaluate_plan(q, t)["profit"].sum()
    found, tries = profit(best_plan(p.inp, t, a)), []
    while len(tries) < 15:
        start = np.array([rng.choice(c) for c in cand])
        if rules_met(start, p.inp, a)[0]:
            tries.append(profit(best_plan(p.inp, t, a, start)))
    print(f"promotion prices in {mode}: plan profit {found:.2f}, best from 15 random starts {max(tries):.2f}, worst {min(tries):.2f}")
