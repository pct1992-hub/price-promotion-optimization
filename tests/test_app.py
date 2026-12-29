"""Tests for the Streamlit app's functions, including 17 saved inputs files answered by R.

Author: Peter Thompson
Run from the project folder: python -m pytest tests/test_app.py -q
"""
import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parents[1] / "python"))
import numpy as np
import pytest
from plan_functions import best_plan, evaluate_plan, load_plan_data, one_promotion
from app_functions import *

p, draws = load_plan_data(), load_draws()
START, SAVED = default_settings(p), json.loads(Path("shared/app_cases.json").read_text())
CASES = SAVED["cases"]
close = lambda x, y: np.testing.assert_allclose(np.asarray(x, float), np.asarray(y, float), rtol=1e-9, atol=1e-7)


@pytest.mark.parametrize("name", CASES)
def test_inputs_saved_by_r_give_the_same_answers(name):
    r = CASES[name]
    s, error = settings_from_json(r["inputs"], p)
    assert error is None
    a = assumptions_from(s, p)
    t = scenario(p, a)
    assert changed_assumptions(s, p) == r["changed"] and range_warnings(s["prices"], p) == r["warnings"]
    mine = compare_plan(s["prices"], p, t)
    for n in ["profit", "sales", "cartons"]:
        close(mine[n], r["own_" + n])
    o = one_promotion(s["promo_item"], s["promo_cut"] / 100, float(s["promo_ad"]), t)
    close([getattr(o, n) for n in ["own_ounces", "new", "from_others", "from_later", "lift", "category_profit"]], r["promotion"])
    b = best_plan(p.inp, t, a)
    if "no_plan" in r:
        assert b is None and why_no_plan(p, a) == r["no_plan"]
        return
    close(b, r["plan"])
    d = compare_plan(b, p, t)
    for n in ["profit", "sales", "cartons"]:
        close(d[n], r[n])
    close(gain_by_sample(b, p, a, draws), r["gains"])


def test_what_matters_most_matches_r():
    d = compare_assumptions(START, p)
    assert d["case"].tolist() == [r["case"] for r in SAVED["compared"]]
    close(d["gain"], [r["gain"] for r in SAVED["compared"]])
    close(d["prices_changed"], [r["prices_changed"] for r in SAVED["compared"]])


@pytest.mark.parametrize("name", CASES)
def test_saved_inputs_load_back_the_same(name):
    s, _ = settings_from_json(CASES[name]["inputs"], p)
    assert settings_from_json(settings_to_json(s), p) == (s, None)
    theirs, ours = json.loads(CASES[name]["inputs"]), json.loads(settings_to_json(s))
    theirs["hold"] = theirs["hold"] if isinstance(theirs["hold"], list) else [theirs["hold"]]
    assert ours == theirs


@pytest.mark.parametrize("text", ["not json", "{}", '{"tool":"something else"}', "[1,2]"])
def test_other_files_are_refused(text):
    assert settings_from_json(text, p) == (None, "This isn't an inputs file from the planner.")


@pytest.mark.parametrize("change", [dict(goal="luck"), dict(max_change=90), dict(hold=[12]), dict(prices=[1, 2]), dict(pack_rule="yes"), dict(pull_share="a lot"), dict(promo_item=2.5)])
def test_bad_values_are_refused_by_name(change):
    s, error = settings_from_json(settings_to_json({**START, **change}), p)
    assert s is None and list(change)[0] in error


def test_the_app_starts_with_nothing_changed():
    assert changed_assumptions(START, p) == [] and range_warnings(START["prices"], p) == []


def test_new_response_settings_keep_last_years_volumes():
    for change in [dict(sensitivity=1.5), dict(switching=0), dict(pull_share=0)]:
        t = scenario(p, assumptions_from({**START, **change}, p))
        np.testing.assert_allclose(evaluate_plan(START["prices"], t)["cartons"], p.inp["cartons_last_52"], rtol=1e-6)
