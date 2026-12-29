# Write 40 fixed cases that both versions must reproduce to the cent.
# Author: Peter Thompson
# Run from the project folder after r/07_recommend_prices.R: Rscript r/09_fixed_cases.R
# Each case is a random set of prices and assumptions, with R's answers saved beside it.

source(file.path("r", "plan_functions.R")); library(parallel)
p <- load_plan_data(); inp <- p$inp; set.seed(160)
pick <- function(...) sample(c(...), 1)
cases <- do.call(rbind, lapply(1:40, function(k) data.frame(case = k,
  sensitivity = pick(.5, .75, 1, 1.25, 1.5), switching = pick(0, .5, 1, 1.5), pull_share = pick(NA, 0, .3, .6), supplier_share = pick(0, .25, .5, 1),
  cost_change = pick(-.05, 0, .05, .1), max_change = pick(.05, .10, .15, .20), max_volume_loss = pick(0, .01, .02, .05), pack_rule = pick(TRUE, FALSE),
  store_brand_rule = pick(TRUE, FALSE), hold = pick(0, 7, 7, 10), goal = pick("profit", "profit", "sales", "volume"), promo_rate_change = pick(0, .5, 1, 1.25),
  promo_prices = pick("dollars", "percent"), promo_item = sample(11, 1), promo_cut = pick(.1, .15, .2, .25, .3, .4), promo_ad = pick(0, 1),
  t(setNames(round(inp$current_price * runif(11, .9, 1.1), 2), paste0("price", 1:11))))))
answer <- function(k) {
  z <- cases[k, ]; a <- modifyList(default_assumptions(), as.list(z[c("sensitivity", "switching", "pull_share", "supplier_share", "max_change", "max_volume_loss", "pack_rule", "store_brand_rule", "hold", "goal", "promo_prices")]))
  a$cost_change <- rep(z$cost_change, 11); a$promo_rate <- inp$promo_rate * z$promo_rate_change
  t <- terms_from(p, a); prices <- unlist(z[paste0("price", 1:11)], use.names = FALSE)
  e <- evaluate_plan(prices, t); o <- one_promotion(z$promo_item, z$promo_cut, z$promo_ad, t, prices); b <- best_plan(inp, t, a)
  data.frame(profit = sum(e$profit), sales = sum(e$sales), ounces = sum(e$ounces), t(setNames(e$cartons, paste0("cartons", 1:11))),
    promo_profit = o$category_profit, promo_lift = o$lift, promo_new = o$new, promo_switched = o$from_others, promo_later = o$from_later, promo_break_even = o$break_even_lift,
    has_plan = !is.null(b), best_profit = if (is.null(b)) NA else sum(evaluate_plan(b, t)$profit), t(setNames(if (is.null(b)) rep(NA, 11) else b, paste0("best", 1:11))))
}
cores <- if (.Platform$OS.type == "windows") 1 else detectCores()
write.csv(cbind(cases, do.call(rbind, mclapply(1:40, answer, mc.cores = cores))), file.path("shared", "fixed_cases.csv"), row.names = FALSE)
cat("40 fixed cases saved\n")
