"""Recommend regular prices within the limits, and compare them with simpler plans.

Author: Peter Thompson
Run from the project folder: python python/07_recommend_prices.py
Mirrors r/07_recommend_prices.R, using Python's own estimates.
"""
from pathlib import Path
import numpy as np
import pandas as pd
from plan_functions import *

OUT = Path("comparison/python")
p = load_plan_data(OUT)
inp, a = p.inp, default_assumptions()
t0, current = terms_from(p, a), inp["current_price"].to_numpy()
moving = default_assumptions(promo_prices="percent")  # promotion prices move by the same percent as regular prices
plans = dict(
    current=current, rules_only=rules_only_prices(inp, a, candidate_prices(inp, a)), recommended=best_plan(inp, t0, a),
    no_pack_rule=best_plan(inp, t0, default_assumptions(pack_rule=False)), same_margin=simple_rule(inp, t0, a, "same_margin").prices,
    same_percent=simple_rule(inp, t0, a, "same_percent").prices, promo_moves=best_plan(inp, terms_from(p, moving), moving))
pd.DataFrame({"item": range(1, 12), "name": inp["name"], **plans}).to_csv(OUT / "plan_prices.csv", index=False)


def row(label, prices, a):
    t = terms_from(p, a)
    e, n = evaluate_plan(prices, t), evaluate_plan(current, t)
    change = lambda c: 100 * (e[c].sum() / n[c].sum() - 1)
    return dict(plan=label, promo_prices=a.promo_prices, profit=e["profit"].sum(), profit_change=e["profit"].sum() - n["profit"].sum(),
                profit_change_percent=change("profit"), sales_change_percent=change("sales"), volume_change_percent=change("ounces"),
                meets_rules=bool(rules_met(prices, inp, a)[0]))


compare = pd.DataFrame([
    row("Current Prices", plans["current"], a), row("Current Prices, Adjusted to Meet the Rules", plans["rules_only"], a),
    row("Recommended Prices", plans["recommended"], a), row("Best Plan Without the Pack Size Rule", plans["no_pack_rule"], a),
    row("Same Margin on Every Item", plans["same_margin"], a), row("Same Percent Change on Every Item", plans["same_percent"], a),
    row("Recommended Prices, Promotion Prices Raised by the Same Percent", plans["recommended"], moving),
    row("Best Plan if Promotion Prices Move With Regular Prices", plans["promo_moves"], moving)])
compare.to_csv(OUT / "plan_comparison.csv", index=False)
print(compare.round(3).to_string())

# ---- The same plan under different assumptions, and what the best plan would be ----
A = default_assumptions
cases = {
    "Model's Estimates": a, "Price Response 25% Weaker": A(sensitivity=0.75), "Price Response 25% Stronger": A(sensitivity=1.25),
    "Half the Switching": A(switching=0.5), "50% More Switching": A(switching=1.5), "Costs Up 10%": A(cost_change=np.full(11, 0.1)),
    "Supplier Pays Half of Each Discount": A(supplier_share=0.5), "Supplier Pays All of Each Discount": A(supplier_share=1),
    "No Volume Pulled Forward": A(pull_share=0), "Promotion Prices Rise by the Same Percent": moving}
target, best, rows = (inp["cartons_last_52"] * inp["ounces"]).to_numpy(), plans["recommended"], []
for name, b in cases.items():
    make = lambda z: plan_terms(inp, p.depths, p.coef, p.growth, p.pull, z, b)
    t = make(calibrate_base(p.base, target, make))
    c0, f, r = evaluate_plan(current, t), evaluate_plan(best, t), best_plan(inp, t, b)
    rows.append(dict(case=name, current_profit=c0["profit"].sum(), plan_gain=f["profit"].sum() - c0["profit"].sum(),
                     plan_volume_change=100 * (f["ounces"].sum() / c0["ounces"].sum() - 1),
                     best_gain=evaluate_plan(r, t)["profit"].sum() - c0["profit"].sum()) | {f"price{i + 1}": r[i] for i in range(11)})
pd.DataFrame(rows).to_csv(OUT / "plan_assumptions.csv", index=False)

# ---- How often to promote: this year's rate, half as often, and never ----
rows = []
for f in (0, 0.5, 1):
    for m in (1, 0.5, 0):
        e = evaluate_plan(current, terms_from(p, A(supplier_share=f, promo_rate=inp["promo_rate"].to_numpy() * m)))
        rows.append(dict(supplier_share=f, promotion_weeks=m, profit=e["profit"].sum(), sales=e["sales"].sum(), ounces=e["ounces"].sum()))
pd.DataFrame(rows).to_csv(OUT / "promotion_rate_scenarios.csv", index=False)
