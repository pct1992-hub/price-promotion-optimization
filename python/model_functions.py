"""Demand model functions, used by the Python scripts and the Streamlit app.

Author: Peter Thompson
Every formula here is written out in docs/model_spec.md. r/model_functions.R mirrors this file.
"""
from pathlib import Path
from types import SimpleNamespace
import numpy as np
import pandas as pd

N_ITEMS = 11
FIRST_WEEK, LAST_WEEK = 40, 160
TEST_START = 135  # the last 26 weeks are held out for testing


# ---- Load the cleaned file as store x week x item blocks ----
def load_cubes(path=Path("data/clean/orange_juice_clean.csv"), items=Path("shared/items.csv")):
    d = pd.read_csv(path)
    items = pd.read_csv(items)
    stores = np.sort(d["store"].unique())
    weeks = np.arange(FIRST_WEEK, LAST_WEEK + 1)
    at = (np.searchsorted(stores, d["store"]), d["week"].to_numpy() - FIRST_WEEK, d["item"].to_numpy() - 1)

    def cube(name):
        a = np.full((len(stores), len(weeks), N_ITEMS), np.nan)
        a[at] = d[name]
        return a

    x = SimpleNamespace(items=items, stores=stores, weeks=weeks)
    for name in ["cartons", "price", "regular", "cost", "ad", "promo"]:
        setattr(x, name, cube(name))
    x.log_regular = np.log(x.regular)
    x.log_cut = np.log(x.price) - np.log(x.regular)  # zero in a regular week, negative on a cut
    x.ounces = x.cartons * items["ounces"].to_numpy()
    x.total = x.ounces.sum(axis=2)  # category ounces per store-week
    w = np.tile(weeks, (len(stores), 1))
    x.sin, x.cos = np.sin(2 * np.pi * w / (365.25 / 7)), np.cos(2 * np.pi * w / (365.25 / 7))
    return x


def as_known_then(x, last_train=TEST_START - 1, window=8):
    """Regular prices for the test. Training weeks look ahead no further than the last training week.
    Test weeks use past prices only."""
    p = np.where(np.isnan(x.price), -np.inf, x.price)
    n, end = len(x.weeks), last_train - FIRST_WEEK + 1
    regular = np.empty_like(p)
    for k in range(1, n + 1):
        back = p[:, max(1, k - window + 1) - 1 : k].max(axis=1)
        out = back
        if k <= end - window + 1:
            ahead = p[:, k - 1 : k + window - 1].max(axis=1)
            out = ahead if k < window else np.minimum(back, ahead)
        regular[:, k - 1] = np.where(np.isnan(x.price[:, k - 1]), np.nan, out)
    z = SimpleNamespace(**vars(x))
    z.regular = regular
    z.log_regular = np.log(regular)
    z.log_cut = np.log(x.price) - np.log(regular)
    z.promo = np.where(np.isnan(x.price), np.nan, (1 - x.price / regular >= 0.10 - 5e-4).astype(float))
    return z


def store_sums(v, rows, n):
    v = np.asarray(v, float)
    if v.ndim == 1:
        return np.bincount(rows, v, n)
    return np.column_stack([np.bincount(rows, v[:, j], n) for j in range(v.shape[1])])


def store_average(v, rows, w, n):
    with np.errstate(invalid="ignore", divide="ignore"):  # a store left out of a sample has no average
        bottom = np.bincount(rows, w, n)
        top = store_sums(v * (w if np.ndim(v) == 1 else w[:, None]), rows, n)
        return top / (bottom if np.ndim(v) == 1 else bottom[:, None])


def within_store(v, rows, w, n):
    """Weighted deviation from each store's average."""
    return v - store_average(v, rows, w, n)[rows]


# ---- Stage 1: which item shoppers buy ----
def share_pull(x, coef):
    """The part of each item's appeal that comes from price, ads, and season."""
    return (coef[:, 0] * x.log_regular + coef[:, 1] * x.log_cut + coef[:, 2] * x.ad
            + coef[:, 3] * x.sin[:, :, None] + coef[:, 4] * x.cos[:, :, None])


def fit_shares(x, use, weight=None):
    """log(share of ounces) = store-item level + regular price + price cut + ad + season,
    measured against the average item in the same store and week."""
    weight = np.ones_like(x.total) if weight is None else weight
    keep = use & ~np.isnan(x.total) & (weight > 0)
    rows, _ = np.nonzero(keep)
    w, n = weight[keep], len(x.stores)
    log_share = np.log(x.ounces / x.total[:, :, None])[keep]
    centered = log_share - log_share.mean(axis=1, keepdims=True)
    y = within_store(centered, rows, w, n)
    X = []
    for i in range(N_ITEMS):
        m = [x.log_regular[:, :, i][keep], x.log_cut[:, :, i][keep], x.ad[:, :, i][keep]]
        if i < N_ITEMS - 1:
            m += [x.sin[keep], x.cos[keep]]  # season is relative to item 11
        X.append(within_store(np.column_stack(m), rows, w, n))
    start = np.concatenate([[0], np.cumsum([m.shape[1] for m in X])])
    A, b = np.zeros((start[-1], start[-1])), np.zeros(start[-1])
    for i in range(N_ITEMS):
        a = slice(start[i], start[i + 1])
        b[a] = (X[i] * w[:, None]).T @ y[:, i]
        for j in range(N_ITEMS):
            A[a, start[j] : start[j + 1]] = ((i == j) - 1 / N_ITEMS) * (X[i] * w[:, None]).T @ X[j]
    est = np.linalg.solve(A, b)
    coef = np.zeros((N_ITEMS, 5))
    for i in range(N_ITEMS):
        v = est[start[i] : start[i + 1]]
        coef[i, : len(v)] = v
    pull = share_pull(x, coef)[keep]
    gap = centered - (pull - pull.mean(axis=1, keepdims=True))
    return SimpleNamespace(coef=coef, level=store_average(gap, rows, w, n))


def category_appeal(x, stage1):
    """Category appeal: the log of the summed appeal of all 11 items."""
    items = np.exp(share_pull(x, stage1.coef) + stage1.level[:, None, :])
    total = items.sum(axis=2)
    return SimpleNamespace(items=items, total=total, log_total=np.log(total))


def last_week(m):
    return np.column_stack([np.full(len(m), np.nan), m[:, :-1]])


# ---- Stage 2: how much juice the store sells in total ----
def fit_category(x, stage1, use, weight=None, se=False):
    """log(category ounces) = store level + growth x appeal this week - pull_forward x appeal last week + season"""
    weight = np.ones_like(x.total) if weight is None else weight
    a = category_appeal(x, stage1)
    before = last_week(a.log_total)
    keep = use & ~np.isnan(x.total) & ~np.isnan(a.log_total) & ~np.isnan(before) & (weight > 0)
    rows, wk = np.nonzero(keep)
    w, n = weight[keep], len(x.stores)
    X = np.column_stack([a.log_total[keep], before[keep], x.sin[keep], x.cos[keep]])
    y = np.log(x.total[keep])
    Xd, yd = within_store(X, rows, w, n), within_store(y, rows, w, n)

    def solve(cols):
        Z = Xd[:, cols]
        return np.linalg.solve((Z * w[:, None]).T @ Z, (Z * w[:, None]).T @ yd)

    est = solve([0, 1, 2, 3])
    if est[1] > 0:  # promotions can't add sales to the week after
        part = solve([0, 2, 3])
        est = np.array([part[0], 0.0, part[1], part[2]])
    gap = y - X @ est
    level = store_average(gap, rows, w, n)
    resid = gap - level[rows]
    out = SimpleNamespace(growth=est[0], pull_forward=-est[1], sin=est[2], cos=est[3], level=level,
                          smear=(w * np.exp(resid)).sum() / w.sum())
    if se:  # standard errors that allow for shared weekly shocks
        s = store_sums(Xd * (resid * w)[:, None], wk, len(x.weeks))
        inv = np.linalg.inv((Xd * w[:, None]).T @ Xd)
        out.se = np.sqrt(np.diag(inv @ (s.T @ s) @ inv))
    return out


def predict_cartons(x, stage1, stage2):
    """Predicted cartons for every store, week, and item."""
    a = category_appeal(x, stage1)
    ounces = np.exp(stage2.level[:, None] + stage2.growth * a.log_total - stage2.pull_forward * last_week(a.log_total)
                    + stage2.sin * x.sin + stage2.cos * x.cos) * stage2.smear
    return ounces[:, :, None] * a.items / a.total[:, :, None] / x.items["ounces"].to_numpy()


# ---- Starting point: a separate log-log regression for each item ----
def fit_loglog(x, use):
    """log(cartons) = store level + own regular price + own cut + own ad + prices of the other 10 items + season"""
    keep = use & ~np.isnan(x.total)
    rows, wk = np.nonzero(keep)
    w, n, fits = np.ones(len(rows)), len(x.stores), []
    for i in range(N_ITEMS):
        others = [j for j in range(N_ITEMS) if j != i]
        X = np.column_stack([x.log_regular[:, :, i][keep], x.log_cut[:, :, i][keep], x.ad[:, :, i][keep],
                             np.log(x.price[:, :, others])[keep], x.sin[keep], x.cos[keep]])
        names = ["regular", "cut", "ad"] + [f"price{j + 1}" for j in others] + ["sin", "cos"]
        y = np.log(x.cartons[:, :, i][keep])
        Xd, yd = within_store(X, rows, w, n), within_store(y, rows, w, n)
        inv = np.linalg.inv(Xd.T @ Xd)
        est = inv @ (Xd.T @ yd)
        gap = y - X @ est
        level = store_average(gap, rows, w, n)
        resid = gap - level[rows]
        s = store_sums(Xd * resid[:, None], wk, len(x.weeks))
        se = np.sqrt(np.diag(inv @ (s.T @ s) @ inv))
        fits.append(SimpleNamespace(names=names, est=est, se=se, level=level, smear=np.exp(resid).mean(), others=others))
    return fits


def predict_loglog(x, fits):
    out = np.full_like(x.cartons, np.nan)
    for i, f in enumerate(fits):
        z = (f.level[:, None] + f.est[0] * x.log_regular[:, :, i] + f.est[1] * x.log_cut[:, :, i] + f.est[2] * x.ad[:, :, i]
             + np.log(x.price[:, :, f.others]) @ f.est[3:13] + f.est[13] * x.sin + f.est[14] * x.cos)
        out[:, :, i] = np.exp(z) * f.smear
    return out
