"""Functions behind the planner app that don't draw anything. Used by the Streamlit app and its tests.

Author: Peter Thompson
r/app_functions.R mirrors this file, and an inputs file saved from one app opens in the other.
"""
import json
import math
from pathlib import Path
from types import SimpleNamespace
import numpy as np
import pandas as pd
from plan_functions import best_plan, calibrate_base, candidate_prices, default_assumptions, evaluate_plan, rules_only_prices, terms_from

WEEKS_PER_QUARTER = 13


def default_settings(p):
    """Starting settings: the model's estimates and the agreed limits."""
    return dict(
        goal="profit", max_change=10, max_volume_loss=2, pack_rule=True, store_brand_rule=True, hold=[7],
        cost_item=0, cost_change=0, supplier_share=0,
        promo_prices="dollars", promo_weeks=[round(WEEKS_PER_QUARTER * r, 1) for r in p.inp["promo_rate"].tolist()],
        sensitivity=1, switching=1, pull_share=None,
        prices=p.inp["current_price"].tolist(), promo_item=4, promo_cut=25, promo_ad=True)


def assumptions_from(s, p):
    """Settings hold percents as whole numbers, as shown in the app. The planning functions use fractions."""
    cost = np.full(11, s["cost_change"] / 100)
    if s["cost_item"] != 0:
        cost = np.where(np.arange(1, 12) == s["cost_item"], cost, 0.0)
    weeks, start, last_year = np.array(s["promo_weeks"], float), np.array(default_settings(p)["promo_weeks"]), p.inp["promo_rate"].to_numpy()
    return default_assumptions(
        goal=s["goal"], max_change=s["max_change"] / 100, max_volume_loss=s["max_volume_loss"] / 100,
        pack_rule=s["pack_rule"], store_brand_rule=s["store_brand_rule"], hold=list(s["hold"]), cost_change=cost,
        supplier_share=s["supplier_share"] / 100, promo_prices=s["promo_prices"],
        sensitivity=s["sensitivity"], switching=s["switching"], pull_share=None if s["pull_share"] is None else s["pull_share"] / 100,
        promo_rate=np.where(np.abs(weeks - start) < 1e-9, last_year, weeks / WEEKS_PER_QUARTER))  # an unchanged item keeps its exact rate, not the rounded one


def scenario(p, a):
    """Terms for the chosen assumptions. When shopper response changes, starting volumes are rescaled so that
    today's plan still reproduces last year's average week."""
    if a.sensitivity != 1 or a.switching != 1 or a.pull_share is not None:
        last_year = SimpleNamespace(**{**vars(a), "promo_rate": None})
        base = calibrate_base(p.base, (p.inp["cartons_last_52"] * p.inp["ounces"]).to_numpy(),
                              lambda b: terms_from(SimpleNamespace(**{**vars(p), "base": b}), last_year))
        p = SimpleNamespace(**{**vars(p), "base": base})
    return terms_from(p, a)


def load_draws(folder="shared"):
    return pd.read_csv(Path(folder) / "draws.csv")


def gain_by_sample(prices, p, a, draws, progress=lambda share: None):
    """Gain of a plan over current prices in each of the 200 saved samples."""
    pick = lambda name: draws[[f"{name}{i}" for i in range(1, 12)]].to_numpy()
    regular, cut, ad, base = pick("regular"), pick("cut"), pick("ad"), pick("base") * p.inp["ounces"].to_numpy()
    growth, pull, current, out = draws["growth"].to_numpy(), draws["pull_forward"].to_numpy(), p.inp["current_price"].to_numpy(), []
    for k in range(len(draws)):
        if (k + 1) % 20 == 0:
            progress((k + 1) / len(draws))
        q = SimpleNamespace(**{**vars(p), "coef": np.column_stack([regular[k], cut[k], ad[k]]), "growth": growth[k], "pull": pull[k], "base": base[k]})
        t = scenario(q, a)
        out.append(evaluate_plan(prices, t)["profit"].sum() - evaluate_plan(current, t)["profit"].sum())
    return np.array(out)


def compare_plan(prices, p, t):
    """One row per item, comparing a plan with current prices."""
    current, prices = p.inp["current_price"].to_numpy(), np.asarray(prices, float)
    now, new = evaluate_plan(current, t), evaluate_plan(prices, t)
    d = pd.DataFrame({"item": range(1, 12), "name": p.inp["name"], "current_price": current, "price": prices, "change_percent": 100 * (prices / current - 1)})
    for n in ["cartons", "sales", "profit", "ounces"]:
        d[n + "_now"], d[n] = now[n], new[n]
    return d


def why_no_plan(p, a):
    """Why no plan was found, in words."""
    if rules_only_prices(p.inp, a, candidate_prices(p.inp, a)) is None:
        return f"No prices within {100 * a.max_change:g}% of today's meet the price rules. Allow a larger price change, hold fewer items, or turn off a rule."
    return f"No plan that meets the price rules keeps volume loss within {100 * a.max_volume_loss:g}%. Allow a larger volume loss or price change, or turn off a rule."


def range_warnings(prices, p):
    """Prices outside the range of regular prices seen in the last 52 weeks."""
    return [f"{r['name']} at ${v:.2f} is outside the regular prices seen in the last 52 weeks (${r['range_low']:.2f} to ${r['range_high']:.2f}). The model can't be trusted there."
            for v, (_, r) in zip(prices, p.inp.iterrows()) if v < r["range_low"] - 0.005 or v > r["range_high"] + 0.005]


def changed_assumptions(s, p):
    """Assumptions that differ from the model's estimates or today's costs, in words. Limits and the goal are choices, not assumptions."""
    d, name, out = default_settings(p), p.inp["name"].tolist(), []
    if s["cost_change"] != 0:
        out.append(f"Costs {s['cost_change']:+g}% for {'all items' if s['cost_item'] == 0 else name[int(s['cost_item']) - 1]}")
    if s["supplier_share"] != d["supplier_share"]:
        out.append(f"Supplier pays {s['supplier_share']:g}% of each discount (starts at 0%)")
    if s["promo_prices"] != d["promo_prices"]:
        out.append("Promotions keep the same percent off (starts at the same price in dollars)")
    weeks = [i for i in range(11) if abs(s["promo_weeks"][i] - d["promo_weeks"][i]) > 1e-9]
    if weeks:
        out.append(f"Weeks on promotion changed for {name[weeks[0]] if len(weeks) == 1 else f'{len(weeks)} items'}")
    if s["sensitivity"] != 1:
        out.append(f"Price sensitivity {s['sensitivity']:g} times the model's estimate")
    if s["switching"] != 1:
        out.append(f"Switching between items {s['switching']:g} times the model's estimate")
    if s["pull_share"] is not None:
        out.append(f"{s['pull_share']:g}% of new volume pulled forward (the model estimates {100 * p.pull / p.growth:.0f}%)")
    return out


def assumption_cases(s):
    """One change at a time from the chosen settings: what happens to the best plan?"""
    cases = {
        "Shoppers 25% Less Sensitive to Price": dict(sensitivity=s["sensitivity"] * .75), "Shoppers 25% More Sensitive to Price": dict(sensitivity=s["sensitivity"] * 1.25),
        "Half as Much Switching Between Items": dict(switching=s["switching"] * .5), "50% More Switching Between Items": dict(switching=s["switching"] * 1.5),
        "No Volume Pulled Forward": dict(pull_share=0), "All Costs Up 10%": dict(cost_item=0, cost_change=10),
        "Supplier Pays None of the Discount": dict(supplier_share=0), "Supplier Pays Half of the Discount": dict(supplier_share=50), "Supplier Pays All of the Discount": dict(supplier_share=100),
        "Promotion Prices Stay the Same in Dollars": dict(promo_prices="dollars"), "Promotions Keep the Same Percent Off": dict(promo_prices="percent")}
    same = lambda x, y: x == y or (isinstance(x, (int, float)) and isinstance(y, (int, float)) and math.isclose(x, y, rel_tol=1e-8))
    return {name: {**s, **v} for name, v in cases.items() if not all(same(s[k], v[k]) for k in v)}  # leave out changes that match the current settings


def compare_assumptions(s, p, progress=lambda share, name: None):
    current = p.inp["current_price"].to_numpy()

    def score(s):
        a = assumptions_from(s, p)
        t = scenario(p, a)
        b = best_plan(p.inp, t, a)
        return None if b is None else (b, evaluate_plan(b, t)["profit"].sum() - evaluate_plan(current, t)["profit"].sum())

    start = score(s)
    if start is None:
        return None
    rows, cases = [("Your Settings", start[1], 0)], assumption_cases(s)
    for k, (name, v) in enumerate(cases.items()):
        progress((k + 1) / len(cases), name)
        r = score(v)
        rows.append((name, np.nan, np.nan) if r is None else (name, r[1], int((np.abs(r[0] - start[0]) > 1e-9).sum())))
    out = pd.DataFrame(rows, columns=["case", "gain", "prices_changed"])
    out["difference"] = out["gain"] - start[1]
    return out.iloc[np.argsort(-out["difference"].abs().fillna(-1).to_numpy(), kind="stable")].reset_index(drop=True)


# ---- Saved inputs ----
def settings_to_json(s):
    whole = lambda v: int(v) if isinstance(v, float) and v.is_integer() else v
    tidy = {k: [whole(x) for x in v] if isinstance(v, list) else whole(v) for k, v in s.items() if k != "pull_share"}
    return json.dumps({"tool": "price-promotion-planner", "version": 1, **tidy, "pull_share": whole(s["pull_share"])}, indent=2)


def settings_from_json(text, p):
    """Read a saved file. Returns the settings and None, or None and a message that says what is wrong with the file."""
    d = default_settings(p)
    try:
        v = json.loads(text)
    except ValueError:
        v = None
    if not isinstance(v, dict) or v.get("tool") != "price-promotion-planner":
        return None, "This isn't an inputs file from the planner."
    s = {n: v[n] if v.get(n) is not None else d[n] for n in d}
    s["pull_share"], hold = v.get("pull_share"), v.get("hold")
    s["hold"] = [] if hold is None else hold if isinstance(hold, list) else [hold]  # R writes a single held item as a number, not a list
    real = lambda x: isinstance(x, (int, float)) and not isinstance(x, bool) and math.isfinite(x)
    num = lambda x, low, high: real(x) and low <= x <= high
    nums = lambda x, low, high: isinstance(x, list) and len(x) == 11 and all(num(v, low, high) for v in x)
    item = lambda x, low: num(x, low, 11) and x % 1 == 0
    flag = lambda x: isinstance(x, bool)
    ok = dict(
        goal=s["goal"] in ("profit", "sales", "volume"), promo_prices=s["promo_prices"] in ("dollars", "percent"),
        max_change=num(s["max_change"], 5, 20), max_volume_loss=num(s["max_volume_loss"], 0, 10), pack_rule=flag(s["pack_rule"]), store_brand_rule=flag(s["store_brand_rule"]),
        hold=all(item(x, 1) for x in s["hold"]), cost_item=item(s["cost_item"], 0), cost_change=num(s["cost_change"], -20, 20), supplier_share=num(s["supplier_share"], 0, 100),
        promo_weeks=nums(s["promo_weeks"], 0, 13), sensitivity=num(s["sensitivity"], .5, 1.5), switching=num(s["switching"], 0, 1.5), pull_share=s["pull_share"] is None or num(s["pull_share"], 0, 60),
        prices=nums(s["prices"], .5, 10), promo_item=item(s["promo_item"], 1), promo_cut=num(s["promo_cut"], 5, 60), promo_ad=flag(s["promo_ad"]))
    if not all(ok.values()):
        return None, f"These inputs are missing or out of range: {', '.join(k for k in ok if not ok[k])}. Nothing was changed."
    return s, None
