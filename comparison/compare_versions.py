"""Compare every result from the R version with the same result from the Python version.

Author: Peter Thompson
Run from the project folder after both versions have run: python comparison/compare_versions.py
"""
from pathlib import Path
import numpy as np
import pandas as pd

R, S, PY = Path("data/processed"), Path("shared"), Path("comparison/python")
FILES = [("Demand Estimates by Item", S / "share_estimates.csv"), ("Category Estimates", S / "category_estimates.csv"),
         ("Separate Regressions", R / "loglog_estimates.csv"), ("Accuracy on the Last 26 Weeks", R / "test_accuracy.csv"),
         ("Accuracy by Item", R / "test_accuracy_by_item.csv"), ("Prices, Costs, and Starting Volumes", S / "plan_inputs.csv"),
         ("Promotion Depths", S / "promotion_depths.csv"), ("Typical Promotions", R / "promotion_typical.csv"),
         ("Promotions by Depth", R / "promotion_grid.csv"), ("Promotions That Ran", R / "promotions.csv"),
         ("Recommended Prices", S / "plan_prices.csv"), ("Plan Comparison", R / "plan_comparison.csv"),
         ("Plan Under Other Assumptions", R / "plan_assumptions.csv"), ("Promotion Rate Scenarios", R / "promotion_rate_scenarios.csv"),
         ("Estimates From 200 Samples", S / "draws.csv"), ("Range of Plan Results", R / "plan_uncertainty.csv"),
         ("Range of Promotion Results", R / "promotion_uncertainty.csv"), ("Range of Promotion Rate Results", R / "promotion_rate_uncertainty.csv"),
         ("Best Prices From 200 Samples", R / "best_prices_by_draw.csv")]
rows = []
for label, path in FILES:
    a, b = pd.read_csv(path), pd.read_csv(PY / path.name)
    assert len(a) == len(b), label
    cols = [c for c in a.columns if c in b.columns and pd.api.types.is_numeric_dtype(a[c]) and a[c].dtype != bool]
    u, v = a[cols].to_numpy(float), b[cols].to_numpy(float)
    same = (u == v) | (np.isnan(u) & np.isnan(v))
    gap = np.abs(np.where(same, 0, u) - np.where(same, 0, v))
    rows.append({"Result": label, "Numbers Compared": u.size, "Largest Gap": gap.max(),
                 "Largest Gap, % of Value": 100 * np.max(gap / np.maximum(np.where(np.isfinite(u), np.abs(u), 1), 1e-6))})
cases = pd.read_csv(S / "fixed_cases.csv")
table = pd.DataFrame(rows)
table.to_csv("comparison/r_vs_python.csv", index=False)
print(table.to_string())
print("fixed cases:", len(cases), "| with a plan:", int(cases["has_plan"].sum()), "| without:", int((~cases["has_plan"]).sum()))
