"""Price and promotion planning functions, used by the Python scripts and the Streamlit app.

Author: Peter Thompson
Formulas are in docs/model_spec.md. r/plan_functions.R mirrors this file.
Items are numbered 1 to 11 in every input and file, and 0 to 10 inside these functions.
"""
from pathlib import Path
from types import SimpleNamespace
import numpy as np
import pandas as pd

PACK_PAIRS = [(0, 1), (4, 5), (9, 10)]  # small pack, large pack of the same brand
STORE_BRAND = [9, 10]
NATIONALS = list(range(8))  # Florida Gold (item 9) is left out of the store brand rule

# Every combination of items on promotion in a week: 2^11 = 2,048 rows of zeros and ones.
STATES = (np.arange(2**11)[:, None] >> np.arange(11)) & 1


def default_assumptions(**changes):
    a = dict(
        sensitivity=1.0,  # multiplies every price effect
        switching=1.0,  # multiplies the share of a promotion's lift that comes from other items
        pull_share=None,  # share of new category volume borrowed from the next week; None = model's estimate
        supplier_share=0.0,  # share of each promotion discount paid by the supplier
        cost_change=np.zeros(11),  # percent change in cost by item, as a fraction
        max_change=0.10, max_volume_loss=0.02, pack_rule=True, store_brand_rule=True,
        hold=[7], goal="profit",
        promo_rate=None,  # chance that each item is on promotion in a week; None = last year's rate
        promo_prices="dollars")  # when a regular price changes, promotions keep the same price in "dollars" or the same "percent" off
    a.update(changes)
    return SimpleNamespace(**a)


def by_item(v, item):
    return np.bincount(item, v, 11)


def plan_terms(inp, depths, coef, growth, pull_forward, base_ounces, a=None):
    """Turn estimates, starting volumes, and assumptions into the numbers the plan needs."""
    a = a or default_assumptions()
    g = 1 - min(1, (1 - growth) * a.switching)
    k = g * pull_forward / growth if a.pull_share is None else g * a.pull_share
    b_reg, b_cut, b_ad = coef[:, 0] * a.sensitivity, coef[:, 1] * a.sensitivity, coef[:, 2]
    item, cut = depths["item"].to_numpy() - 1, depths["cut"].to_numpy()
    lift = depths["chance"].to_numpy() * (1 - cut) ** b_cut[item] * np.exp(b_ad[item] * depths["ad"].to_numpy())
    boost = by_item(lift, item)  # average jump in appeal on promotion
    base = np.asarray(base_ounces, float)
    return SimpleNamespace(
        growth=g, pull=k, b_reg=b_reg, b_cut=b_cut, b_ad=b_ad, boost=boost,
        cut=by_item(lift * cut, item) / boost,  # average cut per carton sold on promotion
        cost=inp["cost"].to_numpy() * (1 + np.asarray(a.cost_change)),
        rate=inp["promo_rate"].to_numpy() if a.promo_rate is None else np.asarray(a.promo_rate),
        supplier=a.supplier_share, promo_prices=a.promo_prices, base=base, total=base.sum(), share=base / base.sum(),
        current=inp["current_price"].to_numpy(), oz=inp["ounces"].to_numpy())


def state_chance(rate):
    return np.where(STATES == 1, rate, 1 - rate).prod(axis=1)


def unit_terms(price, i, t):
    """Appeal and money per carton for each item at a regular price.

    When a regular price changes, its promotions either keep the same price in dollars ("dollars"),
    which makes the cut a little deeper or shallower, or keep the same percent off ("percent").
    The supplier's payment stays at its share of today's discount, so raising a price can't raise the payment.
    """
    move = price / t.current[i]
    if t.promo_prices == "percent":
        on_sale, net = t.share[i] * move ** t.b_reg[i] * t.boost[i], price * (1 - t.cut[i])
    else:
        on_sale, net = t.share[i] * move ** (t.b_reg[i] - t.b_cut[i]) * t.boost[i], t.current[i] * (1 - t.cut[i]) * np.ones_like(price)
    return SimpleNamespace(regular=t.share[i] * move ** t.b_reg[i], on_sale=on_sale, net=net,
                           promo_margin=net + t.supplier * t.cut[i] * t.current[i] - t.cost[i])


def evaluate_plan(prices, t):
    """Expected week at a set of regular prices, averaged over every promotion combination."""
    prices = np.asarray(prices, float)
    p, u = state_chance(t.rate), unit_terms(prices, slice(None), t)
    A = np.where(STATES == 1, u.on_sale, u.regular)
    D = A.sum(axis=1)
    week = t.total * D**t.growth * (p * D ** (-t.pull)).sum()
    w = (p * week / D)[:, None] * A
    reg, pro = (w * (1 - STATES)).sum(axis=0), (w * STATES).sum(axis=0)  # ounces
    return pd.DataFrame({
        "cartons": (reg + pro) / t.oz, "promo_cartons": pro / t.oz, "ounces": reg + pro,
        "sales": (reg * prices + pro * u.net) / t.oz,
        "profit": (reg * (prices - t.cost) + pro * u.promo_margin) / t.oz})


def calibrate_base(start, target_ounces, make_terms):
    """Scale starting volumes so that the current plan reproduces last year's average week for every item."""
    b = np.asarray(start, float)
    for _ in range(200):
        t = make_terms(b)
        e = evaluate_plan(t.current, t)["ounces"].to_numpy()
        b = b * target_ounces / e
        if np.abs(target_ounces / e - 1).max() < 1e-12:
            break
    return b


# ---- Limits ----
def candidate_prices(inp, a):
    out = []
    for i in range(11):
        now = round(100 * inp["current_price"][i])
        if i + 1 in a.hold:
            out.append(np.array([now / 100]))
            continue
        cents = np.arange(1, 2001)
        cents = cents[np.isin(cents % 10, [5, 9])]
        ok = ((cents >= now * (1 - a.max_change) - 1e-6) & (cents <= now * (1 + a.max_change) + 1e-6)
              & (cents >= 100 * inp["range_low"][i] - 1e-6) & (cents <= 100 * inp["range_high"][i] + 1e-6))
        out.append(np.unique(np.append(cents[ok], now)) / 100)
    return out


def rules_met(prices, inp, a):
    """True for each row of prices that meets the pack size and store brand rules."""
    c_oz = np.atleast_2d(prices) / inp["ounces"].to_numpy()
    ok = np.ones(len(c_oz), bool)
    if a.pack_rule:
        for s, l in PACK_PAIRS:
            ok &= c_oz[:, l] <= c_oz[:, s] + 1e-9
    if a.store_brand_rule:
        for s in STORE_BRAND:
            for n in NATIONALS:
                ok &= c_oz[:, s] < c_oz[:, n] - 1e-9
    return ok


def rules_only_prices(inp, a, cand):
    """Smallest total percent change that meets the price rules, ignoring profit."""
    now, oz = inp["current_price"].to_numpy(), inp["ounces"].to_numpy()
    out = now.astype(float).copy()
    if a.pack_rule:
        for s, l in PACK_PAIRS:
            if out[l] / oz[l] <= out[s] / oz[s] + 1e-9:
                continue
            small, large = np.repeat(cand[s], len(cand[l])), np.tile(cand[l], len(cand[s]))
            ok = large / oz[l] <= small / oz[s] + 1e-9
            if not ok.any():
                return None
            small, large = small[ok], large[ok]
            move = np.round(np.abs(small / now[s] - 1) + np.abs(large / now[l] - 1), 10)
            best = np.lexsort((large, small, move))[0]
            out[s], out[l] = small[best], large[best]
    return out if rules_met(out, inp, a)[0] else None


# ---- Best plan within the limits ----
def best_plan(inp, t, a, start=None):
    """Change one or two prices at a time, keep the best move, and repeat until nothing improves.

    The search starts from two places: the smallest changes that meet the price rules, and a plan found by putting a
    value on each ounce kept (or each dollar kept, when the goal is volume) and adjusting it until the limit is just met.
    Candidates are a fixed list, so R and Python search the same prices.
    """
    cand, p, now = candidate_prices(inp, a), state_chance(t.rate)[:, None], evaluate_plan(t.current, t)
    need_oz, now_profit = now["ounces"].sum() * (1 - a.max_volume_loss), now["profit"].sum()
    start = rules_only_prices(inp, a, cand) if start is None else start
    if start is None:
        return None
    D, N, S = [], [], []  # appeal, margin, and sales by state and candidate price
    for i in range(11):
        pr, on, u = cand[i], STATES[:, i], unit_terms(cand[i], i, t)
        D.append(np.outer(1 - on, u.regular) + np.outer(on, u.on_sale))
        N.append(np.outer(1 - on, u.regular * (pr - t.cost[i]) / t.oz[i]) + np.outer(on, u.on_sale * u.promo_margin / t.oz[i]))
        S.append(np.outer(1 - on, u.regular * pr / t.oz[i]) + np.outer(on, u.on_sale * u.net / t.oz[i]))

    def result(d, n, s):  # ounces, profit, and sales; columns are candidate plans
        G, w = (p * d ** (-t.pull)).sum(axis=0) * t.total, p * d ** (t.growth - 1)
        return dict(oz=G * (w * d).sum(axis=0), profit=G * (w * n).sum(axis=0), sales=G * (w * s).sum(axis=0) if a.goal == "sales" else None)

    goal = lambda z: z[{"profit": "profit", "sales": "sales", "volume": "oz"}[a.goal]]
    slack = lambda z: z["profit"] - now_profit if a.goal == "volume" else z["oz"] - need_oz  # room left under the limit
    strict = lambda z: np.where((slack(z) >= -1e-9) & (z["oz"] >= need_oz - 1e-9), goal(z), -np.inf)

    def search(at, blocks, value):
        at = list(at)
        d, n, s = (sum(M[i][:, at[i]] for i in range(11)) for M in (D, N, S))
        z = result(d[:, None], n[:, None], s[:, None])
        best, room = value(z)[0], slack(z)[0]
        while True:
            before = best
            for i, j in blocks:
                if i == j:
                    ci = cj = np.arange(len(cand[i]))
                else:
                    ci, cj = np.tile(np.arange(len(cand[i])), len(cand[j])), np.repeat(np.arange(len(cand[j])), len(cand[i]))
                if len(ci) == 1:
                    continue
                trial = np.tile([cand[k][at[k]] for k in range(11)], (len(ci), 1))
                trial[:, i], trial[:, j] = cand[i][ci], cand[j][cj]
                ok = rules_met(trial, inp, a)
                if not ok.any():
                    continue
                ci, cj = ci[ok], cj[ok]

                def move(M, total):
                    m = (total - M[i][:, at[i]])[:, None] + M[i][:, ci]
                    return m if i == j else m - M[j][:, [at[j]]] + M[j][:, cj]

                dd, nn = move(D, d), move(N, n)
                ss = move(S, s) if a.goal == "sales" else nn
                z = result(dd, nn, ss)
                v = value(z)
                m = int(np.argmax(v))
                if v[m] > best + 1e-7:
                    best, room, at[i], at[j], d, n, s = v[m], slack(z)[m], ci[m], cj[m], dd[:, m], nn[:, m], ss[:, m]
            if not best > before + 1e-7:
                return SimpleNamespace(at=at, value=best, slack=room)

    first = [int(np.argmin(np.abs(cand[i] - start[i]))) for i in range(11)]
    few = [(i, i) for i in range(11)] + PACK_PAIRS
    pairs = [(i, j) for i in range(10) for j in range(i + 1, 11)]
    priced = lambda worth, at: search(at, few, lambda z: goal(z) + worth * slack(z))
    met, r = None, priced(0, first)  # first with no value on the limit, then raise it until the limit is met
    if r.slack >= -1e-9:
        met = r
    else:
        low, high = 0, 1 if a.goal == "volume" else 0.001
        for _ in range(20):
            r = priced(high, r.at)
            if r.slack >= -1e-9:
                met = r
                break
            low, high = high, high * 2
        if met is not None:
            for _ in range(8):
                mid = (low + high) / 2
                r = priced(mid, met.at)
                if r.slack >= -1e-9:
                    met, high = r, mid
                else:
                    low = mid
    best = None
    for at in [first] if met is None else [met.at, first]:
        r = search(at, pairs, strict)
        if np.isfinite(r.value) and (best is None or r.value > best.value + 1e-7):
            best = r
    return None if best is None else np.array([cand[i][best.at[i]] for i in range(11)])


# ---- One promotion, with every other item at its regular price ----
def one_promotion(item, cut, ad, t, prices=None):
    i = item - 1
    prices = t.current if prices is None else np.asarray(prices, float)
    other = np.arange(11) != i
    appeal = t.share * (prices / t.current) ** t.b_reg
    D0 = appeal.sum()
    up = appeal.copy()
    up[i] *= (1 - cut) ** t.b_cut[i] * np.exp(t.b_ad[i] * ad)
    D1 = up.sum()
    steady = D0 ** (-t.pull)
    before = t.total * D0**t.growth * steady * appeal / D0
    during = t.total * D1**t.growth * steady * up / D1
    after = t.total * D0**t.growth * D1 ** (-t.pull) * appeal / D0  # the week after, prices back to normal
    margin = (prices - t.cost) / t.oz
    net = (prices[i] * (1 - cut * (1 - t.supplier)) - t.cost[i]) / t.oz[i]
    own, others, later = during[i] - before[i], (before - during)[other].sum(), (before - after).sum()
    item_profit = during[i] * net - before[i] * margin[i]
    others_profit, later_profit = ((during - before) * margin)[other].sum(), ((after - before) * margin).sum()
    return SimpleNamespace(
        own_ounces=own, from_others=others, from_later=later, new=own - others - later, lift=during[i] / before[i] - 1,
        break_even_lift=margin[i] / net - 1 if net > 0 else np.inf,  # break-even lift on the item alone
        item_profit=item_profit, others_profit=others_profit, later_profit=later_profit,
        category_profit=item_profit + others_profit + later_profit)


# ---- Two simple rules to compare the plan with ----
def simple_rule(inp, t, a, kind):
    """Use the best single number that keeps volume within the limit, with prices rounded to the nearest allowed price."""
    cand, now = candidate_prices(inp, a), evaluate_plan(t.current, t)
    if kind == "same_margin":
        grid = 0.05 + 0.005 * np.arange(111)
    else:
        grid = -a.max_change + 0.01 * np.arange(round(200 * a.max_change) + 1)
    best = None
    for g in grid:
        want = t.cost / (1 - g) if kind == "same_margin" else t.current * (1 + g)
        prices = np.array([cand[i][np.argmin(np.round(np.abs(cand[i] - want[i]), 9))] for i in range(11)])
        e = evaluate_plan(prices, t)
        profit = e["profit"].sum()
        if e["ounces"].sum() >= now["ounces"].sum() * (1 - a.max_volume_loss) - 1e-9 and (best is None or profit > best.profit + 1e-9):
            best = SimpleNamespace(value=g, prices=prices, profit=profit)
    return best


# ---- Load everything the plan needs from shared/ ----
def load_plan_data(folder="shared"):
    f = Path(folder)
    inp, depths = pd.read_csv(f / "plan_inputs.csv"), pd.read_csv(f / "promotion_depths.csv")
    coef = pd.read_csv(f / "share_estimates.csv").iloc[:, 1:].to_numpy()
    ce = pd.read_csv(f / "category_estimates.csv").set_index("name")["value"]
    return SimpleNamespace(inp=inp, depths=depths, coef=coef, growth=ce["growth"], pull=ce["pull_forward"],
                           base=(inp["base_cartons"] * inp["ounces"]).to_numpy())


def terms_from(p, a=None):
    return plan_terms(p.inp, p.depths, p.coef, p.growth, p.pull, p.base, a)


def price_response(t):
    """Percent change in volume of each item (rows) for a 1% change in one item's regular price (columns), in a regular week.
    Counts both weeks: the change in this week's sales and what is borrowed from or left for the next."""
    return np.diag(t.b_reg) - (1 - (t.growth - t.pull)) * np.tile(t.share * t.b_reg, (11, 1))
