"""Recalculate the main data-check numbers in Python and compare them with the R tables.

Author: Peter Thompson
Run from the project folder after r/01_export_data.R and r/02_check_data.R:
    python python/02_check_data.py
"""
from pathlib import Path

import numpy as np
import pandas as pd

RAW, OUT = Path("data/raw"), Path("data/processed")
OUNCES = {1: 64, 2: 96, 3: 64, 4: 64, 5: 64, 6: 96, 7: 64, 8: 64, 9: 64, 10: 64, 11: 128}
EPS = 5e-4  # tolerance so an exact 10% cut counts

yx = pd.read_csv(RAW / "yx.csv")
yx["ounces"] = yx["brand"].map(OUNCES)
per_ounce = yx[[f"price{i}" for i in range(1, 12)]].to_numpy()
yx["price"] = per_ounce[np.arange(len(yx)), yx["brand"] - 1] * yx["ounces"]
yx["cartons"] = np.exp(yx["logmove"]) / yx["ounces"]
yx["cost"] = yx["price"] * (1 - yx["profit"] / 100)
yx["ad"] = yx["feat"] >= 0.5


def regular_price(wide: pd.DataFrame, k: int = 8) -> pd.DataFrame:
    """The lower of the highest price in the last k weeks and in the next k weeks."""
    back = wide.rolling(k, min_periods=1).max()
    ahead = wide[::-1].rolling(k, min_periods=1).max()[::-1]
    out = np.minimum(back, ahead)
    out.iloc[: k - 1] = ahead.iloc[: k - 1]
    out.iloc[-(k - 1):] = back.iloc[-(k - 1):]
    return out.where(wide.notna())


wide = yx.pivot(index="week", columns=["brand", "store"], values="price").reindex(range(40, 161))
regular = regular_price(wide).stack([0, 1]).rename("regular").reset_index()
yx = yx.merge(regular, on=["store", "brand", "week"], validate="1:1")
yx["cut"] = 1 - yx["price"] / yx["regular"]
yx["promo"] = yx["cut"] >= 0.10 - EPS
yx["sales"], yx["cost_total"] = yx["price"] * yx["cartons"], yx["cost"] * yx["cartons"]
g = yx.groupby("brand")
promo = yx[yx["promo"]].groupby("brand")

checks = {
    ("check1_volume_units.csv", "median_cartons"): g["cartons"].median(),
    ("check1_volume_units.csv", "max_cartons"): g["cartons"].max(),
    ("check2_price_units.csv", "median_price"): g["price"].median(),
    ("check7_price_variation.csv", "min_price"): g["price"].min(),
    ("check7_price_variation.csv", "current_regular"): yx[yx["week"] >= 148].groupby("brand")["regular"].median(),
    ("check7_price_variation.csv", "current_cost"): yx[(yx["week"] >= 148) & ~yx["promo"]].groupby("brand")["cost"].median(),
    ("promotion_frequency.csv", "pct_weeks_promoted"): 100 * g["promo"].mean(),
    ("promotion_frequency.csv", "pct_weeks_with_ad"): 100 * (yx["promo"] & yx["ad"]).groupby(yx["brand"]).mean(),
    ("promotion_frequency.csv", "average_cut_pct"): 100 * promo["cut"].mean(),
    ("promotion_frequency.csv", "pct_volume_on_promotion"): 100 * promo["cartons"].sum() / g["cartons"].sum(),
    ("promotion_frequency.csv", "margin_on_promotion"): 100 * (1 - promo["cost_total"].sum() / promo["sales"].sum()),
}
worst = 0.0
for (file, column), mine in checks.items():
    theirs = pd.read_csv(OUT / file).set_index("item")[column]
    gap = float((mine - theirs).abs().max())
    worst = max(worst, gap)
    print(f"{column:28s} largest gap from R: {gap:.2e}")

weekly = pd.read_csv(OUT / "weekly_item_averages.csv").set_index(["item", "week"])
mine = yx.groupby(["brand", "week"])[["price", "regular", "cartons"]].mean()
gap = float((mine - weekly[["price", "regular", "cartons"]].rename_axis(["brand", "week"])).abs().max().max())
print(f"{'weekly averages':28s} largest gap from R: {gap:.2e} (saved values are rounded)")

on_promo = yx.loc[yx["promo"], "cartons"] * yx.loc[yx["promo"], "ounces"]
print("share of ounces sold on promotion:", round(on_promo.sum() / (yx["cartons"] * yx["ounces"]).sum(), 4))
print("deal marked, cut under 5%:", round((yx.loc[yx["deal"] == 1, "cut"] < 0.05 - EPS).mean(), 4))
print("cuts with no deal or ad:", round(((yx["deal"] == 0) & ~yx["ad"])[yx["promo"]].mean(), 4))
assert worst < 1e-6 and gap < 0.006, "R and Python disagree"
print("R and Python agree.")
