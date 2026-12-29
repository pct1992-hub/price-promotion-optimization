# Model Specification

Author: Peter Thompson

This file holds every formula, definition, and limit. The R version (`r/`) and the Python version (`python/`) both follow it. If the code and this file disagree, one of them is wrong.

## 1. Data

- **Source:** the `orangeJuice` data in the bayesm R package (83 stores, 11 items, weeks 40 to 160, June 14, 1990 to October 7, 1992). Montgomery (1997), *Marketing Science* 16(4), 315-337. Dominick's data provided by the Kilts Center, Chicago Booth.
- **Raw data stays out of the repository.** `r/01_export_data.R` recreates it.
- **Units:** the package's `logmove` is the log of ounces. Prices are dollars per ounce. `profit` is gross margin as a percent of price.

| Measure | Definition |
| --- | --- |
| Cartons | exp(logmove) / ounces in the pack |
| Price | price per ounce x ounces in the pack |
| Cost | price x (1 - profit / 100) |
| Advertised | 1 when `feat` is at least 0.5, otherwise 0 |
| Regular price | the lower of the highest price in the last 8 weeks and in the next 8 weeks, counting this week in both |
| Price cut | 1 - price / regular price |
| Promotion | price cut of at least 10% (0.05 of a point allowed for rounding) |

In the first 7 weeks the regular price uses only the weeks ahead, and in the last 7 weeks only the weeks behind. The package's `deal` flag isn't used, because it misses many price cuts.

## 2. Demand Model

The model has two stages. The first asks which item shoppers buy. The second asks how much juice the store sells in total.

### Stage 1: Share of Ounces

For store s, week w, and item i:

    appeal(s,w,i) = level(s,i) + regular(i) x log(regular price) + cut(i) x log(price / regular price)
                    + ad(i) x advertised + sin(i) x sin(2 pi w / 52.18) + cos(i) x cos(2 pi w / 52.18)
    share(s,w,i)  = exp(appeal(s,w,i)) / sum over items of exp(appeal(s,w,j))

It is estimated by least squares on log(share) minus the average log(share) of the 11 items in the same store and week. Store-item levels are removed by subtracting each store's average. The season terms are relative to item 11, whose season terms are zero. 52.18 is 365.25 / 7.

### Stage 2: Total Ounces

    I(s,w)               = log(sum over items of exp(appeal(s,w,i)))
    log(ounces(s,w))     = store level + growth x I(s,w) - pull_forward x I(s,w-1) + season

- `growth` is how much of a rise in appeal becomes extra category volume. The rest comes from other items.
- `pull_forward` is how much of last week's appeal is missing from this week, because shoppers stocked up. If its estimate is negative, it is set to zero and the rest is refit.
- Standard errors allow for shocks shared by all stores in the same week.
- Predicted ounces are multiplied by the average of exp(residual), because the average of a log isn't the log of an average.

### What the Model Assumes

- **One growth rate for every item.** Separate rates for premium, national, and store brand items could not be told apart with confidence. So the model can't say that one item's promotions bring in more new volume than another's.
- **Switching follows share.** When one item becomes more appealing, the others lose volume in proportion to their size. The model can't show who competes most closely with whom.
- **Stocking up lasts one week.** Longer effects aren't measured.
- **Regular prices and promotions move total volume alike.** `category_response_check.csv` tests this. The net effects are 0.28 (SE 0.07) and 0.30 (SE 0.07).

### Why Not One Regression per Item?

The first model tried was a separate regression for each item: log(cartons) on its own regular price, cut, and ad, the prices of the other 10 items, season, and store levels. It is kept in the code and predicts single items better. It isn't used for planning because 29 of its 110 competitor effects had the wrong sign, its category totals were less accurate, and raising one item's price could raise the category's total volume. The share model can't produce that kind of answer.

### Accuracy Test

- Fit on weeks 40 to 134. Test on weeks 135 to 160.
- Regular prices in the test weeks use past prices only. Training weeks look no further ahead than week 134.
- The test uses the prices and ads that actually ran, so it checks the response to prices, not a forecast of them.
- Baselines: each store and item's average over the last 13 training weeks, and the same week a year earlier.
- The share model's settings were chosen on weeks 109 to 134. One early calibration check of the separate regressions did look at the test weeks, before the design was final.

## 3. Starting Point for the Plan

One average store, built from item averages in `shared/plan_inputs.csv`.

| Input | Definition |
| --- | --- |
| Current price | middle regular price over the last 13 weeks, to the cent |
| Cost | middle cost in weeks without a promotion, last 26 weeks |
| Price range | 1st to 99th percentile of regular prices, last 52 weeks |
| Promotion rate | share of store-weeks on promotion, last 52 weeks |
| Promotion depths | the cuts that ran in the last 52 weeks, with and without an ad, each split into five equal groups |
| Starting volume | scaled until the current plan reproduces each item's average week over the last 52 weeks |

## 4. The Expected Week

Each item is on promotion or not, which gives 2^11 = 2,048 possible weeks. Each item's chance is its promotion rate, and items are treated as independent.

For regular price P(i), current price P0(i), and starting share s0(i):

    regular week:     a(i) = s0(i) x (P(i) / P0(i)) ^ regular(i)
    promotion week:   a(i) = s0(i) x (P(i) / P0(i)) ^ e(i) x boost(i)
    boost(i)          = average over depths of (1 - cut) ^ cut(i) x exp(ad(i) x advertised)
    A                 = sum of a(i)
    category ounces   = V0 x A ^ growth x average over last week's possibilities of A ^ (-pull_forward)
    item ounces       = category ounces x a(i) / A

The expected week is the average over all 2,048 combinations, weighted by their chance.

**Promotion prices when a regular price changes.** There are two settings:

- `dollars`: the promotion price stays the same in dollars, so e(i) = regular(i) - cut(i), and the net price is P0(i) x (1 - average cut).
- `percent`: the percent off stays the same, so e(i) = regular(i), and the net price is P(i) x (1 - average cut).

**Profit per carton**

    regular week:     P(i) - cost(i)
    promotion week:   net price - cost(i) + supplier share x average cut x P0(i)

The average cut is weighted by cartons sold. The supplier's payment is a share of today's discount, so raising a regular price can't raise the payment. The cost of running an ad isn't in the data and isn't counted.

## 5. One Promotion

One item is on promotion for one week, with every other item at its regular price.

| Part | Definition |
| --- | --- |
| Extra ounces | the item's ounces in the promotion week minus a regular week |
| From other items | ounces the other 10 items lose that week |
| Pulled forward | ounces the category loses the week after |
| New to the category | extra ounces minus the other two parts |
| Category profit | change in the item's profit, plus the other items' profit, plus the week after |
| Break-even lift | regular margin / promotion margin - 1, for the item alone |
| Break-even supplier share | the share of the discount the supplier must pay for category profit to be zero |

"Promotions that ran" are item-weeks when at least half of the stores had the item on promotion. Each is scored at its average cut, at today's prices and costs, so that all are compared on the same terms. They are estimates, not records of what each promotion earned.

## 6. Limits and Goal

- **Goal:** category gross profit dollars per store per week. Sales and volume are reported beside it.
- **Price points:** ends in 5 or 9, within 10% of the current price, and inside the price range. The current price is always allowed.
- **Held:** Citrus Hill stays at its current price.
- **Pack size rule:** a larger pack costs no more per ounce than the smaller pack of the same brand (items 2 and 1, 6 and 5, 11 and 10).
- **Store brand rule:** Dominick's costs less per ounce than every national brand except Florida Gold.
- **Volume:** the category loses at most 2% of its ounces.

## 7. Price Search

1. Start from the smallest total percent change that meets the price rules. If none exists, there is no plan, and the tool says so.
2. Find a second start by putting a value on each ounce kept, and adjusting it until the volume limit is just met.
3. From each start, try every pair of items at every allowed pair of prices, keep the best move, and repeat until nothing improves by more than 0.0000001.
4. Keep the better result.

This looks at a few thousand combinations, not all of them. `tests/check_price_search.py` starts it from random prices, and none beat the plan at the default settings. In a one-time check of 40 what-if cases, random starts did better in 6, by at most $0.70 of weekly profit per store, or 129 ounces when volume was the goal.

**Simple rules for comparison:** the same margin on every item, and the same percent change on every item. Each uses the best single number that keeps the volume limit, rounded to the nearest allowed price. They ignore the pack size and store brand rules.

## 8. Uncertainty

- 200 samples. Each draws 83 stores and 31 four-week blocks, with replacement. Weeks are drawn as well as stores because most promotions ran in every store at once. Drawing stores alone would make the ranges too narrow.
- The samples are saved in `shared/sample_stores.csv` and `shared/sample_weeks.csv`, and both versions use them.
- Each sample refits both stages, rescales the starting volumes, and scores the same plan. Ranges are the 5th to 95th percentiles.
- **What the ranges leave out:** the choice of model, costs, how promotion prices move, supplier funding, and competitors' reactions.

## 9. Proof That the Versions Match

| Check | Rule |
| --- | --- |
| Same estimates | every estimate, input, and result table compared in `comparison/r_vs_python.csv` |
| Fixed cases | 40 sets of random prices and assumptions, profit and sales within half a cent |
| Price search | same 40 cases, profit first and then every price |
| Same samples | same 200 saved samples, same ranges |

## 10. Limitations

1. One supermarket chain in the Chicago area, 1990 to 1992. The numbers don't carry over to today. The method does.
2. The stores set prices for reasons the data doesn't show. These are estimates of response, not proof of cause.
3. One category. Other things shoppers buy during a promotion aren't counted.
4. Costs reflect inventory on hand, so they lag the true wholesale price.
5. No information on supplier funding, so promotion costs are scenarios.
6. Competing supermarkets' prices aren't in the data.
7. The margin is the retailer's. Nothing here shows whether a promotion paid off for a brand.
