"""Price and Promotion Planner (Streamlit)

Author: Peter Thompson
Run from the project folder: streamlit run python/app.py
The app reads only the estimates and item averages in shared/. It never needs the raw data. It matches r/app.R.
"""
import json
from html import escape
from pathlib import Path
from types import SimpleNamespace
import altair as alt
import numpy as np
import pandas as pd
import streamlit as st
from plan_functions import best_plan, candidate_prices, load_plan_data, one_promotion, rules_met
from app_functions import (assumptions_from, changed_assumptions, compare_assumptions, compare_plan, default_settings, gain_by_sample,
                           load_draws, range_warnings, scenario, settings_from_json, settings_to_json, why_no_plan)

ROOT = Path(__file__).resolve().parents[1]
st.set_page_config(page_title="Price and Promotion Planner", page_icon="🍊", layout="wide", initial_sidebar_state=350)
BLUE, GREY, LIGHT, INK, QUIET, LINE = "#257de0", "#a9adb3", "#d5d8dc", "#191919", "#666666", "#e7e7e7"


@st.cache_resource
def load():
    p = load_plan_data(ROOT / "shared")
    return p, load_draws(ROOT / "shared"), default_settings(p)


P, DRAWS, START = load()
NAMES, NOW = P.inp["name"].tolist(), P.inp["current_price"].to_numpy()
ITEMS, OZ = list(range(1, 12)), P.inp["ounces"].to_numpy()
DEEPEST = [int(100 * v) for v in P.inp["deepest_cut"]]
name_of = lambda i: NAMES[int(i) - 1]


# ---- Formatting ----
def tidy(x, d=0):  # halves round away from zero, so both apps show the same number
    return round(x + np.sign(x) * 1e-9, d) + 0.0


def usd(x, d=0):
    r = tidy(x, d)
    return f"{'-' if r < 0 else ''}${abs(r):,.{d}f}"


signed = lambda x, d=0: ("+" if tidy(x, d) > 0 else "") + usd(x, d)
count = lambda x: f"{'+' if tidy(x) > 0 else ''}{tidy(x):,.0f}"
pct = lambda x, d=1: f"{'+' if tidy(x, d) > 0 else ''}{tidy(x, d):.{d}f}%"
box = lambda label, value, note="", tone="": f'<div class="result {tone}"><div class="result-label">{escape(label)}</div><div class="result-value">{escape(value)}</div><div class="result-note">{escape(note)}</div></div>'
boxes = lambda *v: st.html(f'<div class="results">{"".join(v)}</div>')
bullets = lambda v: "<ul>" + "".join(f"<li>{escape(x)}</li>" for x in v) + "</ul>"
message_box = lambda kind, strong="", text="", items=(): st.html(f'<div class="note {kind}" role="status">{f"<strong>{escape(strong)}</strong> " if strong else ""}{escape(text)}{bullets(items) if items else ""}</div>')
hint = lambda text: st.html(f'<div class="hint">{escape(text)}</div>')
heading = lambda level, text: st.html(f"<h{level}>{escape(text)}</h{level}>")


def data_table(head, rows):
    cells = lambda tag, r: "<tr>" + "".join(f"<{tag}>{escape(v)}</{tag}>" for v in r) + "</tr>"
    st.html(f'<div class="table-wrap"><table class="plan-table"><thead>{cells("th", head)}</thead><tbody>{"".join(cells("td", r) for r in rows)}</tbody></table></div>')


HEAD = ["Item", "Current Price", "New Price", "Change", "Cartons", "Sales", "Profit", ""]


def item_rows(d, note):
    rows = [[r["name"], usd(r.current_price, 2), usd(r.price, 2), "No change" if abs(r.change_percent) < .005 else pct(r.change_percent),
             count(r.cartons - r.cartons_now), signed(r.sales - r.sales_now), signed(r.profit - r.profit_now), note[i]] for i, r in d.iterrows()]
    return rows + [["Category", "", "", "", "", signed((d.sales - d.sales_now).sum()), signed((d.profit - d.profit_now).sum()), ""]]


def csv(d):
    out = {"Item": d["name"], "Current Price": d["current_price"], "New Price": d["price"], "Change (%)": d["change_percent"], "Cartons Now": d["cartons_now"], "Cartons": d["cartons"],
           "Sales Now": d["sales_now"], "Sales": d["sales"], "Profit Now": d["profit_now"], "Profit": d["profit"]}
    rows = [",".join(f'"{h}"' for h in out)]
    for k in range(len(d)):
        rows.append(",".join([f'"{out["Item"][k]}"'] + [f"{tidy(v[k], 2):.12g}" for h, v in out.items() if h != "Item"]))
    return "\n".join(rows) + "\n"


def gain_bars(v):  # one bar per assumption, largest gain first
    v = v.dropna(subset=["gain"]).sort_values("gain", ascending=False, kind="stable")
    low = min(0, v["gain"].min())
    size = (max(0, v["gain"].max()) - low) or 1
    out = f'<div class="bars" style="--start:{(v.loc[v["case"] == "Your Settings", "gain"].iloc[0] - low) / size:.4f}">'
    for name, gain, n in zip(v["case"], v["gain"], v["prices_changed"]):
        yours = name == "Your Settings"
        words = "start" if yours else "same prices" if n == 0 else "1 different price" if n == 1 else f"{n:.0f} different prices"
        out += (f'<div class="bar-name">{escape(name)}</div><div class="bar-track" style="--from:{(min(0, gain) - low) / size:.4f};--size:{abs(gain) / size:.4f}">'
                f'<div class="bar {"yours" if yours else ""}"></div><div class="bar-value">{usd(gain)} ({words})</div></div>')
    st.html(out + "</div>")


def show_chart(chart, height, alt_text):
    chart = chart.properties(height=height).configure(font="system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif").configure_view(stroke=None).configure_axis(
        labelColor=QUIET, titleColor=QUIET, titleFontWeight="normal", labelFontSize=12, titleFontSize=12, gridColor=LINE, domain=False, ticks=False, labelPadding=6, titlePadding=8)
    st.altair_chart(chart, theme=None, width="stretch", alt=alt_text)


CSS = """<style>
.stMainBlockContainer{padding-top:1.4rem;padding-bottom:3rem}.stApp:has(.stAppToolbar) .stMainBlockContainer{padding-top:4rem}
.app-title{font-size:1.25rem;font-weight:650;margin:0;padding:0;line-height:1.3}.app-sub{color:#666;font-size:.85rem;border-bottom:1px solid #e3e5e8;padding-bottom:.9rem}
.hint{color:#666;font-size:.8rem;line-height:1.35;margin:-.35rem 0 .35rem}.stSlider+.stHtml .hint,[data-testid=stElementContainer]:has(.stSlider)+[data-testid=stElementContainer] .hint{margin-top:-1rem}
h2{font-size:1.2rem!important;font-weight:650!important;margin:.4rem 0 0!important;padding:0!important}h3{font-size:1rem!important;font-weight:650!important;margin:.8rem 0 0!important;padding:0!important}
.results{display:grid;grid-template-columns:repeat(auto-fit,minmax(145px,1fr));gap:.75rem;margin:.25rem 0}
.result{border:1px solid #e3e5e8;border-radius:.6rem;padding:.8rem 1rem;background:#fff}
.result.lead{border-color:#257de0;background:#f3f8fe}
.result-label{font-size:.8rem;color:#555}.result-value{font-size:1.5rem;font-weight:650;line-height:1.3;font-variant-numeric:tabular-nums}.result-note{font-size:.8rem;color:#666}
.note{border-radius:.5rem;padding:.65rem .9rem;font-size:.9rem;border-left:4px solid}
.note.changed{background:#eef5fd;border-color:#257de0}.note.warn{background:#fff6e0;border-color:#d28e05}.note.stop{background:#fdecec;border-color:#c93636}
.note ul{margin:.25rem 0 0;padding-left:1.1rem;list-style:disc}.note li{font-size:.9rem;margin:0}
.table-wrap{overflow-x:auto}.plan-table{width:100%;border-collapse:collapse;font-variant-numeric:tabular-nums;font-size:.9rem}
.plan-table th{font-weight:600;color:#555;font-size:.8rem;vertical-align:bottom;border-bottom:1px solid #555}.plan-table th,.plan-table td{padding:.5rem;text-align:left;white-space:nowrap}
.plan-table th:not(:first-child),.plan-table td:not(:first-child){text-align:right}.plan-table tr:last-child td{font-weight:650}.plan-table tbody tr:last-child td{border-top:2px solid #bbb}
.bars{display:grid;grid-template-columns:max-content 1fr;align-items:center;column-gap:.75rem;margin:.75rem 0;font-size:.9rem;--span:72%}.bar-name{text-align:right;color:#666}
.bar-track{position:relative;height:2.2rem}.bar-track::before{content:'';position:absolute;top:0;bottom:0;left:calc(var(--start)*var(--span));border-left:1px dashed #888}
.bar{position:absolute;top:.35rem;bottom:.35rem;left:calc(var(--from)*var(--span));width:calc(var(--size)*var(--span));background:#a9adb3;border-radius:0 .2rem .2rem 0}.bar.yours{background:#257de0}
.bar-value{position:absolute;top:.35rem;line-height:1.5rem;left:calc((var(--from) + var(--size))*var(--span) + .4rem);background:#fff;padding:0 .15rem;white-space:nowrap;font-variant-numeric:tabular-nums}
@media(max-width:700px){.bars{grid-template-columns:1fr;--span:46%}.bar-name{text-align:left;margin-top:.35rem}}
.split{display:flex;gap:2px;height:2.2rem}.split div:first-child{border-radius:.3rem 0 0 .3rem}.split div:last-child{border-radius:0 .3rem .3rem 0}
.split-key{display:flex;flex-wrap:wrap;gap:.25rem 1.5rem;margin:.5rem 0 0;font-size:.9rem}.split-key strong{margin:0 .35rem}.dot{display:inline-block;width:.75rem;height:.75rem;border-radius:50%;vertical-align:-1px}
@media(max-width:700px){.stMainBlockContainer{padding-top:4rem}}
.side-label{font-size:.875rem;margin-bottom:.35rem}
.about{max-width:46rem}.about h2{margin-bottom:.5rem!important}.about h3{margin:1.2rem 0 .4rem!important}.about ul{list-style:disc;padding-left:1.4rem}
</style>"""

# ---- Settings ----
WEEKS, PRICES = [f"weeks{i}" for i in ITEMS], [f"price{i}" for i in ITEMS]
state = st.session_state
snap = lambda v, step: round(round(v / step) * step, 2)


def show_prices(v):
    for key, x in zip(PRICES, v):
        state[key] = float(x)


def show_settings(s):
    state.update({k: s[k] for k in ["goal", "pack_rule", "store_brand_rule", "promo_prices", "promo_ad"]})
    state.update({k: int(s[k]) for k in ["cost_item", "promo_item"]}, hold=[int(i) for i in s["hold"]])
    state.update(max_change=int(snap(s["max_change"], 1)), max_volume_loss=float(snap(s["max_volume_loss"], .5)), cost_change=int(snap(s["cost_change"], 1)), supplier_share=int(snap(s["supplier_share"], 5)),
                 sensitivity=float(snap(s["sensitivity"], .05)), switching=float(snap(s["switching"], .05)), promo_cut=int(snap(s["promo_cut"], 1)), own_pull=s["pull_share"] is not None)
    if s["pull_share"] is not None:
        state["pull_share"] = int(snap(s["pull_share"], 5))
    for key, x in zip(WEEKS, s["promo_weeks"]):
        state[key] = float(x)
    show_prices(s["prices"])


def load_file():
    if state["load_inputs"] is None:
        return
    s, error = settings_from_json(state["load_inputs"].getvalue().decode("utf-8", "replace"), P)
    if error:
        st.toast(error, icon=":material/error:", duration=10)
    else:
        show_settings(s)
        st.toast("Inputs loaded.")


if "goal" not in state:
    show_settings(START)
state["pull_share"] = state.get("pull_share", int(snap(100 * P.pull / P.growth, 5)))  # keeps the value while the slider is hidden
state["promo_cut"] = min(state["promo_cut"], DEEPEST[state["promo_item"] - 1])
number = lambda key, start: start if state[key] is None else state[key]
S = {k: state[k] for k in START if k in state}
S.update(pull_share=state["pull_share"] if state["own_pull"] else None, promo_weeks=[number(k, v) for k, v in zip(WEEKS, START["promo_weeks"])], prices=[number(k, v) for k, v in zip(PRICES, START["prices"])])
S = {k: S[k] for k in START}
LIMITS, SCREEN_ONLY = ["goal", "max_change", "max_volume_loss", "pack_rule", "store_brand_rule", "hold"], ["prices", "promo_item", "promo_cut", "promo_ad"]


# Results are kept until an input that affects them changes.
@st.cache_data(show_spinner=False, max_entries=200)
def terms_for(key):
    return scenario(P, assumptions_from({**START, **json.loads(key)}, P))


@st.cache_data(show_spinner="Finding the best plan", max_entries=200)
def plan_for(key, terms_key):
    return best_plan(P.inp, terms_for(terms_key), assumptions_from({**START, **json.loads(key)}, P))


@st.cache_data(show_spinner="Checking the plan on 200 samples", max_entries=200)
def gains_for(prices, terms_key):
    return gain_by_sample(np.array(prices), P, assumptions_from({**START, **json.loads(terms_key)}, P), DRAWS)


TERMS_KEY = json.dumps({k: v for k, v in S.items() if k not in LIMITS + SCREEN_ONLY})
PLAN_KEY = json.dumps({k: v for k, v in S.items() if k not in SCREEN_ONLY})
A, T, PLAN = assumptions_from(S, P), terms_for(TERMS_KEY), plan_for(PLAN_KEY, TERMS_KEY)

# ---- Sidebar ----
st.html(CSS)
with st.sidebar:
    with st.container(horizontal=True):
        st.button("Reset", on_click=show_settings, args=[START])
        st.download_button("Save Inputs", settings_to_json(S), "planner_inputs.json", "application/json", on_click="ignore")
    st.file_uploader("Load Inputs", type="json", key="load_inputs", on_change=load_file, max_upload_size=1)
    with st.expander("Goal", expanded=True):
        st.radio("Goal", ["profit", "sales", "volume"], format_func={"profit": "Profit", "sales": "Sales", "volume": "Volume, Without Losing Profit"}.get, key="goal", label_visibility="collapsed")
        hint("What the recommended prices try to raise for the whole category.")
    with st.expander("Limits", expanded=True):
        st.slider("Largest Price Change", 5, 20, step=1, format="%d%%", key="max_change")
        hint("How far any regular price can move from today.")
        st.slider("Most Volume the Plan Can Lose", 0.0, 10.0, step=.5, format="%g%%", key="max_volume_loss")
        hint("Category ounces, compared with current prices.")
        st.toggle("Larger Packs Cost No More per Ounce", key="pack_rule")
        hint("Compares pack sizes within a brand.")
        st.toggle("Store Brand Costs Less Than National Brands", key="store_brand_rule")
        hint("Per ounce. Florida Gold is left out, because it already sells below the store brand.")
        st.multiselect("Hold an Item's Price", ITEMS, format_func=name_of, key="hold")
        hint("Held items keep today's price. Citrus Hill starts held because it was being withdrawn.")
    with st.expander("Costs and Supplier Support"):
        st.selectbox("Item Whose Cost Changes", [0] + ITEMS, format_func=lambda i: "All Items" if i == 0 else name_of(i), key="cost_item")
        st.slider("Wholesale Cost Change", -20, 20, step=1, format="%d%%", key="cost_change")
        hint("Raises or lowers what the store pays.")
        st.slider("Supplier Share of Each Discount", 0, 100, step=5, format="%d%%", key="supplier_share")
        hint("How much of each promotion discount the supplier pays. The data doesn't show this.")
    with st.expander("Promotions"):
        st.radio("When a Regular Price Changes, Promotions", ["dollars", "percent"], format_func={"dollars": "Keep the Same Price in Dollars", "percent": "Keep the Same Percent Off"}.get, key="promo_prices")
        hint("At the starting settings, this choice changes the expected gain more than any other.")
        st.html('<div class="side-label">Weeks on Promotion per Quarter</div>')
        hint("Out of 13 weeks. Starts at last year's rate.")
        for row in range(0, 11, 2):
            for col, i in zip(st.columns(2), ITEMS[row:row + 2]):
                col.number_input(name_of(i), 0.0, 13.0, step=.5, format="%g", key=f"weeks{i}")
    with st.expander("Shopper Response"):
        st.slider("Sensitivity to Price", .5, 1.5, step=.05, format="%gx", key="sensitivity")
        hint("1x is the model's estimate. Higher means that shoppers react more to price.")
        st.slider("Switching Between Items", 0.0, 1.5, step=.05, format="%gx", key="switching")
        hint("1x is the model's estimate. Lower means that more of a promotion's volume is new.")
        with st.expander("Advanced", type="compact"):
            st.checkbox("Set the Volume Pulled Forward Myself", key="own_pull")
            if state["own_pull"]:
                st.slider("New Volume Pulled Forward", 0, 60, step=5, format="%d%%", key="pull_share")
            hint("The share of new category volume borrowed from the next week.")

# ---- Page ----
st.html('<h1 class="app-title">Price and Promotion Planner</h1><div class="app-sub">Orange juice in 83 Chicago-area supermarkets, 1990 to 1992. By Peter Thompson.</div>')
if CHANGED := changed_assumptions(S, P):
    message_box("changed", "These results use your assumptions, not only the model's estimates.", items=CHANGED)
recommended, own, promotion, matters, about = st.tabs(["Recommended Prices", "Your Prices", "Test a Promotion", "What Matters Most", "About"])
total_change = lambda d, n: 100 * (d[n].sum() / d[n + "_now"].sum() - 1)

with recommended:
    if PLAN is None:
        message_box("stop", "No plan meets these limits.", why_no_plan(P, A))
    else:
        d, cand, g = compare_plan(PLAN, P, T), candidate_prices(P.inp, A), gains_for(tuple(PLAN.tolist()), TERMS_KEY)
        low, high = np.quantile(g, [.05, .95])
        gain = (d["profit"] - d["profit_now"]).sum()
        at_limit = [(b > n + 1e-9 and b >= c.max() - 1e-9) or (b < n - 1e-9 and b <= c.min() + 1e-9) for b, n, c in zip(PLAN, NOW, cand)]
        note = ["Held" if i in A.hold else "At its limit" if at_limit[i - 1] else "" for i in ITEMS]
        heading(2, "Best Plan Within Your Limits")
        boxes(box("Expected Profit Gain", signed(gain), f"{pct(100 * gain / d['profit_now'].sum())}, per store per week", "lead"), box("90% Range", f"{usd(low)} to {usd(high)}", "From 200 random samples"),
              box("Beats Current Prices", f"{(g > 0).sum()} of 200", "Random samples"), box("Category Volume", pct(total_change(d, "ounces")), "Ounces"), box("Category Sales", pct(total_change(d, "sales")), "Dollars"))
        if any(at_limit):
            message_box("warn", text=f"{sum(at_limit)} of the {(np.abs(PLAN - NOW) > 1e-9).sum()} price changes stop at a limit. That is the math pushing against your limits, not evidence that those are the right prices.")
        data_table(HEAD, item_rows(d, note))
        hint("Changes in cartons, sales, and profit are per store per week. An item's profit can change because shoppers switch to it or away from it.")
        st.download_button("Download Plan (CSV)", csv(d), "recommended_prices.csv", "text/csv", on_click="ignore")
        heading(3, "Expected Gain Across 200 Samples")
        n, edge = np.histogram(g, bins=25)
        h = pd.DataFrame({"start": edge[:-1], "end": edge[1:], "n": n, "zero": 0})
        mid = (h["start"] + h["end"]) / 2
        h["inside"], h["Gain"] = (mid >= low) & (mid <= high), [f"{usd(x)} to {usd(y)}" for x, y in zip(h["start"], h["end"])]
        bars = alt.Chart(h).mark_bar(stroke="white", strokeWidth=1).encode(
            x=alt.X("start:Q", title="Gain in Weekly Profit per Store", scale=alt.Scale(domain=[min(0, edge[0]), max(0, edge[-1])], nice=False, padding=12), axis=alt.Axis(format="$,.0f", tickCount=6)), x2="end:Q",
            y=alt.Y("n:Q", title="Samples", axis=alt.Axis(grid=False, tickCount=4)), y2="zero:Q",
            color=alt.Color("inside:N", scale=alt.Scale(domain=[True, False], range=[BLUE, LIGHT]), legend=None), tooltip=["Gain", alt.Tooltip("n:Q", title="Samples")])
        show_chart(bars + alt.Chart(pd.DataFrame({"x": [0]})).mark_rule(color=QUIET, strokeDash=[4, 4]).encode(x="x:Q"), 230, "Histogram of the expected gain in weekly profit per store across 200 random samples")
        hint("Blue marks the middle 90% of samples. The dashed line is no gain. The range covers sampling error only. It doesn't cover the assumptions, or the chance that the model itself is wrong.")

with own:
    heading(2, "Try Your Own Prices")
    st.write("Change any regular price to see the effect on volume, sales, and profit.")

    def use_plan():
        if PLAN is None:
            st.toast("No plan meets these limits.", icon=":material/error:")
        else:
            show_prices(PLAN)

    with st.container(horizontal=True):
        st.button("Use Recommended Prices", on_click=use_plan)
        st.button("Back to Current Prices", on_click=show_prices, args=[START["prices"]])
    for row in range(0, 11, 4):
        for col, i in zip(st.columns(4), ITEMS[row:row + 4]):
            col.number_input(name_of(i), .5, 10.0, step=.05, format="%.2f", key=f"price{i}")
    d, w = compare_plan(S["prices"], P, T), range_warnings(S["prices"], P)
    rule = lambda pack, store: rules_met(S["prices"], P.inp, SimpleNamespace(pack_rule=pack, store_brand_rule=store))[0]
    breaks = ([] if rule(True, False) else ["A larger pack costs more per ounce than a smaller one of the same brand."]) + ([] if rule(False, True) else ["The store brand costs as much per ounce as a national brand, or more."])
    boxes(box("Profit", signed((d.profit - d.profit_now).sum()), f"{pct(total_change(d, 'profit'))}, per store per week", "lead"), box("Sales", signed((d.sales - d.sales_now).sum()), pct(total_change(d, "sales"))),
          box("Category Volume", pct(total_change(d, "ounces")), "Ounces"))
    if w:
        message_box("warn", "Outside the data.", items=w)
    if breaks:
        message_box("warn", "These prices break a price rule.", items=breaks)
    data_table(HEAD[:7], [r[:7] for r in item_rows(d, [""] * 11)])
    st.download_button("Download Your Prices (CSV)", csv(d), "your_prices.csv", "text/csv", on_click="ignore")

with promotion:
    heading(2, "Test One Promotion")
    st.write("One item goes on promotion for one week, while every other item stays at its current regular price.")
    pick, depth, ad = st.columns([4, 5, 3], vertical_alignment="center")
    pick.selectbox("Item", ITEMS, format_func=name_of, key="promo_item")
    depth.slider("Discount", 5, DEEPEST[state["promo_item"] - 1], step=1, format="%d%%", key="promo_cut")
    ad.toggle("Advertised", key="promo_ad")
    k, cut = state["promo_item"], state["promo_cut"] / 100
    run = lambda share: one_promotion(k, cut, float(state["promo_ad"]), SimpleNamespace(**{**vars(T), "supplier": share}))
    o, none, full = run(T.supplier), run(0).category_profit, run(1).category_profit
    need, finite = -none / (full - none), np.isfinite(o.break_even_lift)
    boxes(box("Category Profit", signed(o.category_profit), f"Per store, if the supplier pays {100 * T.supplier:.0f}% of the discount", "lead"),
          box("Supplier Share to Break Even", "None" if need <= 0 else "Over 100%" if need > 1 else f"{100 * need:.0f}%", "It loses money even if the supplier pays it all" if need > 1 else "Share of the discount"),
          box("Expected Lift", pct(100 * o.lift, 0), f"{o.own_ounces / OZ[k - 1]:,.0f} extra cartons"),
          box("Break-Even Lift", pct(100 * o.break_even_lift, 0) if finite else "None", "Covers the discount on this item alone" if finite else "Each carton sells at a loss"))
    hint(f"Promotion price: {usd(NOW[k - 1] * (1 - cut), 2)}. Discounts stop at the deepest cut seen for this item. The cost of the ad isn't counted.")
    heading(3, "Where the Extra Volume Comes From")
    if o.own_ounces >= 1e-9:
        parts = [(100 * v / o.own_ounces, label, color) for v, label, color in [(o.new, "New to the Category", BLUE), (o.from_others, "From Other Items", GREY), (o.from_later, "From Next Week", LIGHT)]]
        st.html('<div class="split" aria-hidden="true">' + "".join(f'<div style="width:{v:.2f}%;background:{c}"></div>' for v, _, c in parts) + '</div><div class="split-key">'
                + "".join(f'<div><span class="dot" style="background:{c}"></span><strong>{v:.0f}%</strong> {label}</div>' for v, label, c in parts) + "</div>")
    heading(3, "Category Profit by Supplier Share")
    line = pd.DataFrame({"share": np.arange(101)})
    line["profit"] = none + line["share"] / 100 * (full - none)
    line["Category Profit"], line["Supplier Share"] = line["profit"].map(signed), line["share"].map("{}%".format)
    room = .15 * abs(full - none)
    x = alt.X("share:Q", title="Supplier Share of the Discount", axis=alt.Axis(grid=False, tickCount=5, labelExpr="datum.value + '%'"), scale=alt.Scale(domain=[0, 100], padding=12))
    y = alt.Y("profit:Q", title="Category Profit", axis=alt.Axis(format="$,.0f", tickCount=5, labelExpr="replace(datum.label, '\u2212', '-')"), scale=alt.Scale(domain=[min(0, none, full) - room, max(0, none, full) + room], nice=False))
    here = alt.Chart(pd.DataFrame({"share": [100 * T.supplier], "profit": [o.category_profit], "label": [signed(o.category_profit)]}))
    right = T.supplier > .8
    base = alt.Chart(line).encode(x=x, y=y)
    show_chart(alt.Chart(pd.DataFrame({"y": [0]})).mark_rule(color=QUIET, strokeDash=[4, 4]).encode(y="y:Q") + base.mark_line(color=BLUE, strokeWidth=2)
               + here.mark_point(color=BLUE, filled=True, size=90, opacity=1).encode(x="share:Q", y="profit:Q")
               + here.mark_text(align="right" if right else "left", dx=-10 if right else 10, dy=14, fontSize=13, color=INK).encode(x="share:Q", y="profit:Q", text="label:N")
               + base.mark_point(size=300, opacity=0, filled=True).encode(tooltip=["Supplier Share", "Category Profit"]), 260, "Line showing the change in category profit as the supplier pays more of the discount")

with matters:
    heading(2, "Which Assumption Changes the Plan Most?")
    st.write("Changes one assumption at a time from your settings and finds the best plan again. This takes about 15 seconds, or up to two minutes with wide limits.")
    compared = {k: v for k, v in S.items() if k not in SCREEN_ONLY}
    if st.button("Compare Assumptions", type="primary"):
        bar = st.progress(0.0, "Finding the best plan")
        state["cases"] = dict(settings=compared, rows=compare_assumptions(S, P, lambda share, name: bar.progress(share, f"Finding the best plan for: {name}")))
        bar.empty()
    if "cases" in state:
        v = state["cases"]["rows"]
        if v is None:
            message_box("stop", "No plan meets these limits.", why_no_plan(P, assumptions_from({**START, **state["cases"]["settings"]}, P)))
        else:
            if state["cases"]["settings"] != compared:
                message_box("warn", text="Your settings have changed since this comparison. Run it again to update it.")
            top, base_gain = v.iloc[0], v.loc[v["case"] == "Your Settings", "gain"].iloc[0]
            message_box("changed", text=f"Biggest effect: \"{top['case']}\" moves the expected gain from {usd(base_gain)} to {usd(top['gain'])}, and changes {top['prices_changed']:.0f} of the 11 prices.")
            heading(3, "Expected Gain of the Best Plan, One Change at a Time")
            gain_bars(v)
            hint("Gain in weekly profit per store. The dashed line is your settings.")

with about:
    st.html("""<div class="about"><h2>How It Works</h2>
<p>The planner uses weekly sales of 11 orange juice items. The model first estimates which item shoppers buy, then how much juice the store sells in total. The planner searches realistic prices, ending in 5 or 9, for the best plan within your limits.</p>
<p>Dollar amounts are per store per week. Ranges show the middle 90% of results from 200 random samples of stores and weeks.</p>
<h3>What It Can't Tell You</h3><ul>
<li>These are estimates of how shoppers respond, not proof of cause. Test a change in a few stores first.</li>
<li>The data is from one supermarket chain, 1990 to 1992. The numbers don't apply to today's stores.</li>
<li>The ranges don't cover errors in the model, costs, or supplier share.</li>
<li>The model assumes that promotions bring in new volume at the same rate for every item, so it can't rank items on that.</li>
<li>Profit is the store's. It doesn't show whether a promotion paid off for a brand, and it leaves out the cost of ads.</li>
<li>For single items, simpler methods sometimes predict better. The planner is stronger on category totals.</li></ul>
<h3>Data</h3><p>orangeJuice, from the bayesm R package. Montgomery (1997), <em>Marketing Science</em> 16(4), 315-337. Provided by the Kilts Center, Chicago Booth. The app holds only estimates and item averages.</p></div>""")
