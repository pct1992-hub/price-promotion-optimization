# Step 10: Answer a set of app settings in R, so that the Python app can be checked against them.
# Author: Peter Thompson
# Writes shared/app_cases.json. tests/test_app.py reads each saved inputs file and must reach the same answers and messages.
source(file.path("r", "plan_functions.R")); source(file.path("r", "app_functions.R"))
p <- load_plan_data(); s <- default_settings(p); draws <- load_draws(); weeks <- s$promo_weeks; own <- s$prices; own[c(1, 2, 11)] <- c(3.19, 6, 4.29)
changes <- list(start = list(), percent = list(promo_prices = "percent"), half_paid = list(supplier_share = 50, promo_item = 9, promo_cut = 20, promo_ad = FALSE),
  sales = list(goal = "sales", max_change = 15), volume = list(goal = "volume", max_volume_loss = 0), no_plan = list(max_change = 5), all_held = list(hold = 1:11), rules_off = list(pack_rule = FALSE, store_brand_rule = FALSE, hold = numeric()),
  costs = list(cost_change = 10), one_cost = list(cost_item = 4, cost_change = -12, hold = c(1, 7)), weeks = list(promo_weeks = replace(weeks, 4, 2)), more_weeks = list(promo_weeks = pmin(13, 1.5 * weeks), promo_prices = "percent"),
  sensitive = list(sensitivity = 1.3), little_switching = list(switching = .25, promo_item = 1), no_pull = list(pull_share = 0), own_prices = list(prices = own),
  mixed = list(goal = "volume", max_change = 20, max_volume_loss = 5.5, supplier_share = 35, cost_item = 10, cost_change = 5, sensitivity = .85, switching = 1.2, pull_share = 30, promo_prices = "percent", promo_item = 11, promo_cut = 10))
answers <- lapply(changes, function(v) { x <- s; x[names(v)] <- v; a <- assumptions_from(x, p); t <- scenario(p, a); b <- best_plan(p$inp, t, a); mine <- compare_plan(x$prices, p, t); o <- one_promotion(x$promo_item, x$promo_cut / 100, as.numeric(x$promo_ad), t)
  out <- list(inputs = settings_to_json(x), changed = I(changed_assumptions(x, p)), warnings = I(range_warnings(x$prices, p)), profit_now = sum(mine$profit_now), own_profit = mine$profit, own_sales = mine$sales, own_cartons = mine$cartons,
    promotion = unlist(o[c("own_ounces", "new", "from_others", "from_later", "lift", "category_profit")]))
  c(out, if (is.null(b)) list(no_plan = why_no_plan(p, a)) else { d <- compare_plan(b, p, t); list(plan = b, profit = d$profit, sales = d$sales, cartons = d$cartons, gains = gain_by_sample(b, p, a, draws)) }) })
compared <- compare_assumptions(s, p)
jsonlite::write_json(list(cases = answers, compared = compared), file.path("shared", "app_cases.json"), digits = NA, auto_unbox = TRUE)
cat(length(answers), "app cases saved\n")
