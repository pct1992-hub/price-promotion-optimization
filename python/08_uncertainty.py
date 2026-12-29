"""Repeat the analysis on 200 random samples to show how uncertain the results are.

Author: Peter Thompson
Run from the project folder: python python/08_uncertainty.py
Mirrors r/08_uncertainty.R and reads the same saved samples (shared/sample_stores.csv and shared/sample_weeks.csv).
"""
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path
import os

os.environ.setdefault("OMP_NUM_THREADS", "1")  # one thread per worker
os.environ.setdefault("OPENBLAS_NUM_THREADS", "1")
import numpy as np
import pandas as pd
from model_functions import *
from plan_functions import *

OUT = Path("comparison/python")
PLANS = ["rules_only", "recommended", "no_pack_rule", "same_margin", "same_percent"]


def setup():
    global x, p, a, stores, weeks, plans, everything, typical_cut, target
    x, p, a = load_cubes(), load_plan_data(OUT), default_assumptions()
    stores, weeks = pd.read_csv("shared/sample_stores.csv").to_numpy(float), pd.read_csv("shared/sample_weeks.csv").to_numpy(float)
    plans, everything = pd.read_csv(OUT / "plan_prices.csv"), ~np.isnan(x.total)
    typical_cut = by_item(p.depths["cut"] * p.depths["chance"], p.depths["item"] - 1)
    target = (p.inp["cartons_last_52"] * p.inp["ounces"]).to_numpy()


def one_draw(k):
    weight = np.outer(stores[k], weeks[k])
    s1 = fit_shares(x, everything, weight)
    s2 = fit_category(x, s1, everything, weight)
    make = lambda b: plan_terms(p.inp, p.depths, s1.coef, s2.growth, s2.pull_forward, b, a)
    base = calibrate_base(p.base, target, make)
    t, moving = make(base), make(base)
    moving.promo_prices = "percent"  # the same plans if promotion prices move with regular prices
    now = evaluate_plan(t.current, t)
    profit = lambda prices, t: evaluate_plan(prices, t)["profit"].sum()
    gain = [profit(plans[n], t) - now["profit"].sum() for n in PLANS]
    gain += [profit(plans[n], moving) - now["profit"].sum() for n in ("recommended", "promo_moves")]
    rate = []  # promoting half as often, and never
    for f in (0, 0.5, 1):
        t.supplier, t.rate = f, p.inp["promo_rate"].to_numpy()
        full = profit(t.current, t)
        for m in (0.5, 0):
            t.rate = p.inp["promo_rate"].to_numpy() * m
            rate.append(profit(t.current, t) - full)
    t.rate, promo = p.inp["promo_rate"].to_numpy(), []
    for i in range(1, 12):
        for ad in (1, 0):
            for f in (0, 0.5, 1):
                t.supplier = f
                promo.append(one_promotion(i, typical_cut[i - 1], ad, t).category_profit)
    t.supplier = 0
    draw = np.concatenate([[k + 1, s2.growth, s2.pull_forward], s1.coef[:, :3].T.ravel(), base / p.inp["ounces"]])
    return draw, gain, promo, best_plan(p.inp, t, a), rate


if __name__ == "__main__":
    n = len(pd.read_csv("shared/sample_stores.csv"))
    with ProcessPoolExecutor(os.cpu_count(), initializer=setup) as pool:
        out = list(pool.map(one_draw, range(n), chunksize=5))
    names = ["draw", "growth", "pull_forward"] + [f"{c}{i}" for c in ("regular", "cut", "ad", "base") for i in range(1, 12)]
    pd.DataFrame([o[0] for o in out], columns=names).to_csv(OUT / "draws.csv", index=False)
    g, promo = np.array([o[1] for o in out]), np.array([o[2] for o in out])
    q = np.quantile(g, [0.05, 0.5, 0.95], axis=0)
    gains = pd.DataFrame({"plan": PLANS + ["recommended_promo_moves", "promo_moves"], "low": q[0], "middle": q[1], "high": q[2],
                          "beats_current": (g > 0).mean(axis=0), "beats_rules_only": (g > g[:, [0]]).mean(axis=0)})
    gains.to_csv(OUT / "plan_uncertainty.csv", index=False)
    q = np.quantile(promo, [0.05, 0.5, 0.95], axis=0)
    pd.DataFrame({"item": np.repeat(range(1, 12), 6), "advertised": np.tile([1, 1, 1, 0, 0, 0], 11), "supplier_share": np.tile([0, 0.5, 1], 22),
                  "low": q[0], "middle": q[1], "high": q[2], "profitable": (promo > 0).mean(axis=0)}).to_csv(OUT / "promotion_uncertainty.csv", index=False)
    rate = np.array([o[4] for o in out])
    q = np.quantile(rate, [0.05, 0.5, 0.95], axis=0)
    pd.DataFrame({"supplier_share": np.repeat([0, 0.5, 1], 2), "promotion_weeks": [0.5, 0] * 3, "low": q[0], "middle": q[1], "high": q[2],
                  "better": (rate > 0).mean(axis=0)}).to_csv(OUT / "promotion_rate_uncertainty.csv", index=False)
    pd.DataFrame([o[3] for o in out], columns=[f"price{i}" for i in range(1, 12)]).to_csv(OUT / "best_prices_by_draw.csv", index=False)
    print(gains.round(3).to_string())
