"""Split each promotion's extra volume, work out its category profit, and rank promotions.

Author: Peter Thompson
Run from the project folder: python python/06_promotions.py
Mirrors r/06_promotions.R, using Python's own estimates.
"""
from pathlib import Path
import numpy as np
import pandas as pd
from model_functions import *
from plan_functions import *

OUT = Path("comparison/python")
p = load_plan_data(OUT)
inp, d = p.inp, p.depths
terms = [terms_from(p, default_assumptions(supplier_share=f)) for f in (0, 0.5, 1)]


def score(item, cut, ad):
    r = [one_promotion(item, cut, ad, t) for t in terms]
    o = r[0]
    return dict(item=item, name=inp["name"][item - 1], cut=cut, advertised=ad, lift=o.lift, extra_ounces=o.own_ounces, new_ounces=o.new,
                switched_ounces=o.from_others, pulled_forward_ounces=o.from_later, break_even_lift_0=r[0].break_even_lift,
                break_even_lift_50=r[1].break_even_lift, break_even_lift_100=r[2].break_even_lift, profit_0=o.category_profit,
                profit_50=r[1].category_profit, profit_100=r[2].category_profit,
                break_even_supplier_share=-o.category_profit / (r[2].category_profit - o.category_profit))


typical_cut = by_item(d["cut"] * d["chance"], d["item"] - 1)
pd.DataFrame([score(i, typical_cut[i - 1], ad) for i in range(1, 12) for ad in (1, 0)]).to_csv(OUT / "promotion_typical.csv", index=False)
steps = 0.10 + 0.05 * np.arange(9)
pd.DataFrame([score(i, c, ad) for i in range(1, 12) for c in steps[steps <= inp["deepest_cut"][i - 1] + 1e-9] for ad in (1, 0)]).to_csv(
    OUT / "promotion_grid.csv", index=False)

# ---- Promotions that ran: weeks when at least half of the stores had the item on promotion ----
x = load_cubes()
rows = []
for i in range(1, 12):
    share = np.nanmean(x.promo[:, :, i - 1], axis=0)
    for k in np.nonzero(share >= 0.5)[0]:
        on = x.promo[:, k, i - 1] == 1
        ad = int(x.ad[on, k, i - 1].mean() >= 0.5)
        rows.append(dict(week=x.weeks[k], stores_share=share[k]) | score(i, (1 - x.price / x.regular)[on, k, i - 1].mean(), ad))
ran = pd.DataFrame(rows)
ran.to_csv(OUT / "promotions.csv", index=False)
print(len(ran), "promotion weeks | share profitable at 0/50/100%:", (ran[["profit_0", "profit_50", "profit_100"]] > 0).mean().round(3).tolist())
