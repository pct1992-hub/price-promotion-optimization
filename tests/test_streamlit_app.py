"""Click tests for the Streamlit app: starting values, warnings, reset, and the comparison of assumptions.

Author: Peter Thompson
Run from the project folder: python -m pytest tests/test_streamlit_app.py -q
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).parents[1]
sys.path.insert(0, str(ROOT / "python"))
import pytest
from streamlit.testing.v1 import AppTest


def text(app):
    return re.sub(r"\s+", " ", re.sub(r"<[^>]+>", " ", " ".join(h.body for h in app.get("html")))).replace("&#x27;", "'")


@pytest.fixture
def app():
    a = AppTest.from_file(str(ROOT / "python" / "app.py"), default_timeout=90).run()
    assert not a.exception
    return a


def button(app, label):
    return next(b for b in app.button if b.label == label)


def test_it_starts_with_the_saved_plan(app):
    t = text(app)
    assert "Expected Profit Gain +$27" in t and "90% Range $17 to $37" in t and "your assumptions, not only" not in t


def test_changed_assumptions_are_labeled_and_reset_clears_them(app):
    app.radio(key="promo_prices").set_value("percent")
    app.slider(key="supplier_share").set_value(50)
    app.number_input(key="weeks4").set_value(2.0).run()
    t = text(app)
    assert "same percent off (starts" in t and "Supplier pays 50%" in t and "Weeks on promotion changed for Tropicana 64 oz" in t
    button(app, "Reset").click().run()
    t = text(app)
    assert "Expected Profit Gain +$27" in t and "your assumptions, not only" not in t and app.number_input(key="weeks4").value == 5.5


def test_it_says_when_no_plan_meets_the_limits(app):
    app.slider(key="max_change").set_value(5).run()
    assert "No plan meets these limits." in text(app)
    button(app, "Compare Assumptions").click().run()
    assert not app.exception and text(app).count("No plan meets these limits.") == 2


def test_prices_outside_the_data_are_flagged_and_recommended_prices_carry_over(app):
    app.number_input(key="price2").set_value(6.0).run()
    assert "$6.00 is outside the regular prices" in text(app)
    button(app, "Use Recommended Prices").click().run()
    assert app.number_input(key="price11").value == 4.15 and "Outside the data" not in text(app) and "break a price rule" not in text(app)
    button(app, "Back to Current Prices").click().run()
    assert app.number_input(key="price11").value == 3.79


def test_the_discount_stops_at_the_deepest_cut_seen(app):
    app.slider(key="promo_cut").set_value(40)
    app.selectbox(key="promo_item").set_value(6).run()
    assert not app.exception and app.slider(key="promo_cut").max == 25 and app.slider(key="promo_cut").value == 25
    app.selectbox(key="promo_item").set_value(9).run()
    assert "Supplier Share to Break Even Over 100%" in text(app) and "Break-Even Lift None" in text(app)


def test_volume_pulled_forward_can_be_set_and_is_remembered(app):
    app.checkbox(key="own_pull").check().run()
    app.slider(key="pull_share").set_value(40).run()
    assert "40% of new volume pulled forward" in text(app)
    app.checkbox(key="own_pull").uncheck().run()
    assert "pulled forward (the model" not in text(app)
    app.checkbox(key="own_pull").check().run()
    assert app.slider(key="pull_share").value == 40


def test_the_comparison_of_assumptions(app):
    button(app, "Compare Assumptions").click().run()
    assert not app.exception and 'moves the expected gain from $27 to $116, and changes 4 of the 11 prices' in text(app).replace("&quot;", '"')
    app.slider(key="max_volume_loss").set_value(3.0).run()
    assert "Your settings have changed since this comparison" in text(app)
