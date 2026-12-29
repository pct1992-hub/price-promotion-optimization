"""Build the starting point for the promotion and price planning steps.

Author: Peter Thompson
Run from the project folder: python python/05_plan_inputs.py
Mirrors r/05_plan_inputs.R, using Python's own estimates.
"""
from pathlib import Path
import numpy as np
import pandas as pd
from model_functions import *
from plan_functions import *

OUT = Path("comparison/python")
x = load_cubes()
last52, last26, last13 = x.regular[:, -52:], np.where(x.promo == 1, np.nan, x.cost)[:, -26:], x.regular[:, -13:]
flat = lambda a: a.reshape(-1, N_ITEMS)
cut = 1 - x.price / x.regular
inp = x.items.copy()
inp["current_price"] = np.round(np.nanmedian(flat(last13), axis=0), 2)  # middle regular price, last 13 weeks
inp["cost"] = np.nanmedian(flat(last26), axis=0)  # middle cost in regular weeks, last 26 weeks
inp["range_low"], inp["range_high"] = np.nanquantile(flat(last52), 0.01, axis=0), np.nanquantile(flat(last52), 0.99, axis=0)
inp["lowest_price"], inp["highest_price"] = np.nanmin(flat(x.price), axis=0), np.nanmax(flat(x.price), axis=0)
inp["deepest_cut"] = np.nanquantile(flat(cut), 0.99, axis=0)
inp["promo_rate"] = np.nanmean(flat(x.promo[:, -52:]), axis=0)
inp["cartons_last_52"] = np.nanmean(flat(x.cartons[:, -52:]), axis=0)

# The cuts that ran in the last 52 weeks: advertised and not, each split into five equal groups from shallow to deep.
rows = []
for i in range(N_ITEMS):
    on = x.promo[:, -52:, i] == 1
    c, ad = cut[:, -52:, i][on], x.ad[:, -52:, i][on]
    for k in (0, 1):
        v = np.sort(c[ad == k])
        if len(v) == 0:
            continue
        group = 5 * np.arange(len(v)) // len(v)
        n = np.bincount(group)
        for size, mean in zip(n, np.bincount(group, v) / n):
            rows.append((i + 1, k, mean, size / len(c)))
depths = pd.DataFrame(rows, columns=["item", "ad", "cut", "chance"])

# Starting volumes: scaled so that the current plan reproduces each item's average week over the last 52 weeks.
coef = pd.read_csv(OUT / "share_estimates.csv").iloc[:, 1:].to_numpy()
ce = pd.read_csv(OUT / "category_estimates.csv").set_index("name")["value"]
target = (inp["cartons_last_52"] * inp["ounces"]).to_numpy()
base = calibrate_base(target, target, lambda b: plan_terms(inp, depths, coef, ce["growth"], ce["pull_forward"], b))
inp["base_cartons"] = base / inp["ounces"]
inp.to_csv(OUT / "plan_inputs.csv", index=False)
depths.to_csv(OUT / "promotion_depths.csv", index=False)
print(inp[["name", "current_price", "cost", "base_cartons"]].round(2).to_string())
