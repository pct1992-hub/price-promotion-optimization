"""Tests for the Python planning functions, including the 40 fixed cases answered by R.

Author: Peter Thompson
Run from the project folder: python -m pytest tests -q
"""
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parents[1] / "python"))
import numpy as np
import pandas as pd
import pytest
from plan_functions import *

p, a = load_plan_data(), default_assumptions()
inp, t0 = p.inp, terms_from(p, a)
current = inp["current_price"].to_numpy()
now = evaluate_plan(current, t0)
CASES = pd.read_csv("shared/fixed_cases.csv")


@pytest.mark.parametrize("k", range(len(CASES)))
def test_fixed_case_matches_r(k):
    z = CASES.iloc[k]
    b = default_assumptions(
        sensitivity=z.sensitivity, switching=z.switching, pull_share=None if np.isnan(z.pull_share) else z.pull_share,
        supplier_share=z.supplier_share, cost_change=np.full(11, z.cost_change), max_change=z.max_change, max_volume_loss=z.max_volume_loss,
        pack_rule=z.pack_rule, store_brand_rule=z.store_brand_rule, hold=[z.hold], goal=z.goal, promo_prices=z.promo_prices,
        promo_rate=inp["promo_rate"].to_numpy() * z.promo_rate_change)
    t, prices = terms_from(p, b), z[[f"price{i}" for i in range(1, 12)]].to_numpy(float)
    e, o, plan = evaluate_plan(prices, t), one_promotion(int(z.promo_item), z.promo_cut, z.promo_ad, t, prices), best_plan(inp, t, b)
    assert e["profit"].sum() == pytest.approx(z.profit, abs=0.005)
    assert e["sales"].sum() == pytest.approx(z.sales, abs=0.005)
    assert e["ounces"].sum() == pytest.approx(z.ounces, abs=0.005)
    assert e["cartons"].to_numpy() == pytest.approx(z[[f"cartons{i}" for i in range(1, 12)]].to_numpy(float), abs=0.0005)
    assert o.category_profit == pytest.approx(z.promo_profit, abs=0.005)
    assert [o.new, o.from_others, o.from_later] == pytest.approx([z.promo_new, z.promo_switched, z.promo_later], abs=0.005)
    assert (plan is not None) == bool(z.has_plan)
    if plan is not None:  # profit first, then prices
        assert evaluate_plan(plan, t)["profit"].sum() == pytest.approx(z.best_profit, abs=0.005)
        assert plan == pytest.approx(z[[f"best{i}" for i in range(1, 12)]].to_numpy(float), abs=1e-9)


def test_current_plan_reproduces_last_year():
    assert now["cartons"].to_numpy() == pytest.approx(inp["cartons_last_52"].to_numpy(), rel=1e-9)


def test_plan_stays_within_every_limit():
    b = best_plan(inp, t0, a)
    assert rules_met(b, inp, a)[0] and b[6] == current[6]
    assert (np.abs(b / current - 1) <= 0.1 + 1e-9).all()
    assert evaluate_plan(b, t0)["ounces"].sum() >= 0.98 * now["ounces"].sum()


def test_no_answer_when_no_plan_meets_the_limits():
    assert best_plan(inp, t0, default_assumptions(hold=list(range(1, 12)))) is None
