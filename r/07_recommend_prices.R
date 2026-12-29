# Recommend regular prices within the limits, and compare them with simpler plans.
# Author: Peter Thompson
# Run from the project folder after r/05_plan_inputs.R: Rscript r/07_recommend_prices.R

source(file.path("r", "plan_functions.R"))
p <- load_plan_data(); inp <- p$inp; a <- default_assumptions(); t0 <- terms_from(p, a)
now <- evaluate_plan(inp$current_price, t0); cand <- candidate_prices(inp, a)
save <- function(d, f, where = file.path("data", "processed")) write.csv(d, file.path(where, f), row.names = FALSE)
with <- function(...) modifyList(a, list(...))
moving <- with(promo_prices = "percent")               # promotion prices move by the same percent as regular prices

plans <- list(current = inp$current_price, rules_only = rules_only_prices(inp, a, cand), recommended = best_plan(inp, t0, a),
  no_pack_rule = best_plan(inp, t0, with(pack_rule = FALSE)), same_margin = simple_rule(inp, t0, a, "same_margin")$prices,
  same_percent = simple_rule(inp, t0, a, "same_percent")$prices, promo_moves = best_plan(inp, terms_from(p, moving), moving))
save(data.frame(item = 1:11, name = inp$name, plans), "plan_prices.csv", "shared")
row <- function(label, prices, a) { t <- terms_from(p, a); e <- evaluate_plan(prices, t); n <- evaluate_plan(inp$current_price, t)
  data.frame(plan = label, promo_prices = a$promo_prices, profit = sum(e$profit), profit_change = sum(e$profit) - sum(n$profit), profit_change_percent = 100 * (sum(e$profit) / sum(n$profit) - 1),
             sales_change_percent = 100 * (sum(e$sales) / sum(n$sales) - 1), volume_change_percent = 100 * (sum(e$ounces) / sum(n$ounces) - 1), meets_rules = rules_met(prices, inp, a)) }
compare <- rbind(row("Current Prices", plans$current, a), row("Current Prices, Adjusted to Meet the Rules", plans$rules_only, a), row("Recommended Prices", plans$recommended, a),
  row("Best Plan Without the Pack Size Rule", plans$no_pack_rule, a), row("Same Margin on Every Item", plans$same_margin, a), row("Same Percent Change on Every Item", plans$same_percent, a),
  row("Recommended Prices, Promotion Prices Raised by the Same Percent", plans$recommended, moving), row("Best Plan if Promotion Prices Move With Regular Prices", plans$promo_moves, moving))
save(compare, "plan_comparison.csv"); print(compare[, -2], digits = 4)

best <- plans$recommended; e <- evaluate_plan(best, t0); lo <- sapply(cand, min); hi <- sapply(cand, max)
alone <- sapply(1:11, function(i) { q <- inp$current_price; q[i] <- best[i]; sum(evaluate_plan(q, t0)$profit) - sum(now$profit) })
detail <- data.frame(item = 1:11, name = inp$name, current_price = inp$current_price, recommended_price = best, change_percent = 100 * (best / inp$current_price - 1),
  at_limit = (best < inp$current_price - 1e-9 & best <= lo + 1e-9) | (best > inp$current_price + 1e-9 & best >= hi - 1e-9),
  cartons_change = e$cartons - now$cartons, sales_change = e$sales - now$sales, item_profit_change = e$profit - now$profit, category_profit_change_alone = alone)
save(detail, "price_plan_detail.csv"); print(detail, digits = 3); print(as.data.frame(plans), digits = 3)

# ---- The same plan under different assumptions, and what the best plan would be ----
# Starting volumes are rescaled each time so that every case starts from last year's average week.
cases <- list("Model's Estimates" = a, "Price Response 25% Weaker" = with(sensitivity = .75), "Price Response 25% Stronger" = with(sensitivity = 1.25),
  "Half the Switching" = with(switching = .5), "50% More Switching" = with(switching = 1.5), "Costs Up 10%" = with(cost_change = rep(.1, 11)),
  "Supplier Pays Half of Each Discount" = with(supplier_share = .5), "Supplier Pays All of Each Discount" = with(supplier_share = 1),
  "No Volume Pulled Forward" = with(pull_share = 0), "Promotion Prices Rise by the Same Percent" = moving)
stress <- do.call(rbind, lapply(names(cases), function(n) { b <- cases[[n]]; q <- p
  q$base <- calibrate_base(p$base, inp$cartons_last_52 * inp$ounces, function(z) { q$base <- z; terms_from(q, b) }); t <- terms_from(q, b)
  c0 <- evaluate_plan(inp$current_price, t); f <- evaluate_plan(best, t); r <- best_plan(inp, t, b); g <- evaluate_plan(r, t)
  data.frame(case = n, current_profit = sum(c0$profit), plan_gain = sum(f$profit) - sum(c0$profit), plan_volume_change = 100 * (sum(f$ounces) / sum(c0$ounces) - 1),
             best_gain = sum(g$profit) - sum(c0$profit), t(setNames(r, paste0("price", 1:11)))) }))
save(stress, "plan_assumptions.csv"); print(stress, digits = 4)

# ---- How often to promote: this year's rate, half as often, and never ----
often <- do.call(rbind, lapply(c(0, .5, 1), function(f) do.call(rbind, lapply(c(1, .5, 0), function(m) {
  e <- evaluate_plan(inp$current_price, terms_from(p, with(supplier_share = f, promo_rate = inp$promo_rate * m)))
  data.frame(supplier_share = f, promotion_weeks = m, profit = sum(e$profit), sales = sum(e$sales), ounces = sum(e$ounces)) }))))
save(often, "promotion_rate_scenarios.csv"); print(often, digits = 4)
cat("\nresponse to own regular price:", round(diag(price_response(t0)), 2), "\n")
