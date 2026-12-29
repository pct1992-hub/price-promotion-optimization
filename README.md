# Which Promotions Pay Off? Price and Promotion Optimization for Orange Juice

By Peter Thompson

**Most promotions only raise the store's profit if the supplier pays for a large share of the discount.** Using weekly sales of 11 orange juice items at 83 supermarkets, the model expects 1% of past promotions to raise category profit if the store pays the full discount, 16% if the supplier pays half, and 87% if the supplier pays it all.

**Try the planner online:** [Shiny App](https://pct1992-price-promotion-optimization.share.connect.posit.cloud/) | [Streamlit App](https://pct1992-price-promotion-optimization.streamlit.app/)

Change the costs, supplier share, shopper response, or limits, and the app finds a new plan. Both apps give the same answers, with no install or login. If an app has been idle, it needs a moment to start. The Shiny app opens by itself. If the Streamlit app says it's asleep, click "Yes, get this app back up!"

![Share of the Discount the Supplier Must Pay for the Store to Break Even](report/break_even_chart.png)

*Each item is advertised for one week at its average discount. Dots show the model's estimate, and bars show the 90% range.*

## Main Findings

- **Much of a promotion's extra volume isn't new.** Averaged across the items when advertised, about 34% is new to the category, 53% comes from other items, and 13% is borrowed from the next week.
- **Tropicana 64 oz comes closest to paying for itself.** It breaks even when the supplier pays about 26% of the discount. Florida Gold loses money even if the supplier pays it all.
- **Better regular prices are expected to add $27 a week per store** (3.8%, with a 90% range of $17 to $37), if promotion prices stay the same in dollars. If promotions keep the same percent off instead, the expected gain is $116.
- **These are estimates of how shoppers respond, not proof of cause.** A test in a few stores should come before any rollout.

## Promotion Scorecard in Power BI

The apps plan the next promotion. This dashboard scores the 356 past ones: which items were expected to raise profit, where the extra volume came from, and every promotion on a calendar. A slider sets how much of the discount the supplier pays.

![Promotion Scorecard: Tropicana 64 oz Is the Only Item Expected to Raise Profit per Promotion When the Supplier Pays Half of the Discount](screenshots/powerbi_1_promotion_scorecard.png)

![Promotion Calendar for 1991: Each Item and Week Colored by Expected Profit, with the Details of One Tropicana 64 oz Promotion](screenshots/powerbi_3_promotion_calendar.png)

*Expected profit is the model's estimate for the retailer, in dollars per store for one week on promotion, counting the week after.* See also [Where the Extra Volume Comes From](screenshots/powerbi_2_extra_volume.png) and [Method and Limitations](screenshots/powerbi_4_method_and_limitations.png).

**To open it,** you need Power BI Desktop, which is free and runs on Windows.

1. Download this repository and open `dashboard/promotion_scorecard.pbip`.
2. On the Home tab, choose Transform Data, then Edit Parameters. Set `DataFolder` to the full path of `data/processed` on your computer.
3. Select Refresh.

The dashboard shows Tropicana 64 oz breaking even at 32%, not 26%, because it averages all 47 past promotions instead of scoring one advertised promotion at last year's average discount.

## What's Here

| Folder | Contents |
| --- | --- |
| `report/` | The full report (HTML and PDF) and a one-page recommendation |
| `index.html` | The project page, built by `report/portfolio_page.R` |
| `docs/` | `model_spec.md`, with every formula, definition, and limit |
| `r/` | The R version and the Shiny app (`app.R`) |
| `python/` | The Python version and the Streamlit app (`app.py`) |
| `dashboard/` | The Power BI Promotion Scorecard (`promotion_scorecard.pbip`) |
| `shared/` | Estimates and item averages that both versions and both apps read |
| `comparison/` | The check that R and Python give the same results |
| `tests/` | Tests for both versions and both apps |
| `app.R`, `manifest.json` | What Posit Connect Cloud needs to host the Shiny app |
| `data/processed/` | Result tables |

## Run the Apps Yourself

Both apps have the same inputs, defaults, and results. An inputs file saved in one app opens in the other.

```sh
Rscript -e 'shiny::runApp("r/app.R")'

pip install -r requirements.txt
streamlit run python/app.py
```

The Shiny app needs the R packages shiny, bslib, ggplot2, and jsonlite.

## Two Versions, One Answer

The model was fit separately in R and in Python from the same cleaned file. Across 19 result tables, 22,136 numbers match, with a largest gap of 0.000000005. In 40 sets of random prices and assumptions, profit and sales match to the cent, and so does every recommended price. The two apps show the same results for 17 saved sets of inputs.

## Rebuild Everything

The raw data isn't in this repository. The first step exports it from the bayesm R package.

```sh
sh run_all.sh
quarto render report/price_promotion_report.qmd
quarto render report/one_page_recommendation.qmd
Rscript report/portfolio_page.R
```

- **R packages:** bayesm, testthat, jsonlite, ggplot2, knitr, and rmarkdown
- **Hosting:** Run `Rscript r/write_manifest.R` after changing the Shiny app's files or packages. It needs the rsconnect package.
- **Python packages:** `requirements.txt`, plus pytest
- **Report:** Quarto. The PDF versions need LaTeX. Run `quarto install tinytex` once if it isn't installed.

## Limitations

1. One supermarket chain in the Chicago area, 1990 to 1992. The method carries over to today. The numbers don't.
2. The stores set prices for reasons the data doesn't show, so the results are estimates.
3. Only orange juice is counted, not what else shoppers buy during a promotion.
4. Recorded costs lag the true wholesale price.
5. The data doesn't show who paid for each discount or what ads cost, so supplier funding is shown as scenarios.
6. Promotions may be under-recorded, and competing supermarkets' prices aren't in the data.
7. The profit is the retailer's. Nothing here shows whether a promotion paid off for a brand.

## Data Source

The `orangeJuice` dataset comes from the bayesm R package. The original study is Montgomery, A. L. (1997), "Creating Micro-Marketing Pricing Strategies Using Supermarket Scanner Data," *Marketing Science*, 16(4), 315-337. Dominick's data is provided by the Kilts Center for Marketing at the University of Chicago Booth School of Business.
