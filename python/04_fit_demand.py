"""Fit the demand model, test it on the last 26 weeks, and save the estimates.

Author: Peter Thompson
Run from the project folder: python python/04_fit_demand.py
Mirrors r/04_fit_demand.R. Python's own results go to comparison/python/ so that they can be checked against R's.
"""
from pathlib import Path
import numpy as np
import pandas as pd
from model_functions import *

OUT = Path("comparison/python")
OUT.mkdir(parents=True, exist_ok=True)
x = load_cubes()
w = np.tile(x.weeks, (len(x.stores), 1))
train, test, oz = w < TEST_START, w >= TEST_START, x.items["ounces"].to_numpy()


def accuracy(pred, use, label):
    has = use & ~np.isnan(x.total) & ~np.isnan(pred[:, :, 0])
    a, p = x.cartons[has], pred[has]
    item = pd.DataFrame({"typical_error": np.sqrt(((np.log(a) - np.log(p)) ** 2).mean(axis=0)),
                         "error_share": np.abs(a - p).sum(axis=0) / a.sum(axis=0), "bias": p.sum(axis=0) / a.sum(axis=0) - 1})
    week = pd.DataFrame({"a": x.total[has], "p": (pred @ oz)[has]}).groupby(w[has]).mean()
    row = dict(model=label, log_error=item["typical_error"].mean(), error_share=item["error_share"].mean(),
               category_week_error=(week.p / week.a - 1).abs().mean(), category_slope=np.polyfit(week.p, week.a, 1)[0])
    return item, row


# ---- Baselines: the average of the last 13 training weeks, and the same week last year ----
recent = np.repeat(np.nanmean(x.cartons[:, 82:95], axis=1)[:, None, :], len(x.weeks), axis=1)
last = np.concatenate([np.full((len(x.stores), 52, N_ITEMS), np.nan), x.cartons[:, :69]], axis=1)
z = as_known_then(x)  # regular prices as they would have been known during the test
s1 = fit_shares(z, train)
s2 = fit_category(z, s1, train)
results = [accuracy(recent, test, "Recent 13-Week Average"), accuracy(last, test, "Same Week Last Year"),
           accuracy(predict_loglog(z, fit_loglog(z, train)), test, "Separate Regression per Item"),
           accuracy(predict_cartons(z, s1, s2), test, "Two-Stage Share Model")]
table = pd.DataFrame([r[1] for r in results])
table.to_csv(OUT / "test_accuracy.csv", index=False)
print(table.round(3).to_string())
pd.DataFrame({"item": range(1, 12), "name": x.items["name"], "baseline": results[0][0]["error_share"],
              "model": results[3][0]["error_share"], "bias": results[3][0]["bias"]}).to_csv(OUT / "test_accuracy_by_item.csv", index=False)

# ---- Final fit on all weeks ----
f1 = fit_shares(x, w > 0)
f2 = fit_category(x, f1, w > 0, se=True)
pd.DataFrame(f1.coef, columns=["regular", "cut", "ad", "sin", "cos"]).assign(item=range(1, 12))[
    ["item", "regular", "cut", "ad", "sin", "cos"]].to_csv(OUT / "share_estimates.csv", index=False)
pd.DataFrame({"name": ["growth", "pull_forward", "sin", "cos", "smear"],
              "value": [f2.growth, f2.pull_forward, f2.sin, f2.cos, f2.smear]}).to_csv(OUT / "category_estimates.csv", index=False)
g = fit_loglog(x, w > 0)
pd.concat([pd.DataFrame({"item": i + 1, "term": f.names, "estimate": f.est, "se": f.se}) for i, f in enumerate(g)]).to_csv(
    OUT / "loglog_estimates.csv", index=False)
print("growth", f2.growth, "| pull forward", f2.pull_forward, "| smear", f2.smear)
