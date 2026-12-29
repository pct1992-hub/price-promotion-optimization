# Repeat the analysis on 200 random samples to show how uncertain the results are.
# Author: Peter Thompson
# Run from the project folder after r/07_recommend_prices.R: Rscript r/08_uncertainty.R
# Each sample draws 83 stores and 31 four-week blocks, both with replacement. Weeks are drawn as well as stores
# because most promotions and price changes happened in every store at once, so resampling stores alone would
# make the results look far more certain than they are. The samples are saved so that Python uses the same ones.

source(file.path("r", "model_functions.R")); source(file.path("r", "plan_functions.R")); library(parallel)
DRAWS <- 200; BLOCK <- 4
x <- load_cubes(); p <- load_plan_data(); inp <- p$inp; a <- default_assumptions()
n_s <- length(x$stores); n_w <- length(x$weeks); target <- inp$cartons_last_52 * inp$ounces
files <- file.path("shared", c("sample_stores.csv", "sample_weeks.csv"))
if (!all(file.exists(files))) {
  set.seed(1992)
  stores <- t(replicate(DRAWS, tabulate(sample(n_s, n_s, TRUE), n_s)))
  weeks <- t(replicate(DRAWS, { s <- sample(n_w - BLOCK + 1, ceiling(n_w / BLOCK), TRUE); tabulate(as.vector(outer(0:(BLOCK - 1), s, "+"))[1:n_w], n_w) }))
  colnames(stores) <- paste0("store", x$stores); colnames(weeks) <- paste0("week", x$weeks)
  write.csv(stores, files[1], row.names = FALSE); write.csv(weeks, files[2], row.names = FALSE)
}
stores <- as.matrix(read.csv(files[1])); weeks <- as.matrix(read.csv(files[2]))
plans <- read.csv(file.path("shared", "plan_prices.csv")); all_weeks <- !is.na(x$total); cand <- candidate_prices(inp, a)
typical_cut <- as.vector(rowsum(p$depths$cut * p$depths$chance, p$depths$item))

one_draw <- function(k, optimize = TRUE) {
  weight <- outer(stores[k, ], weeks[k, ])
  s1 <- fit_shares(x, all_weeks, weight); s2 <- fit_category(x, s1, all_weeks, weight)
  q <- p; q$coef <- s1$coef; q$growth <- s2$growth; q$pull <- s2$pull_forward
  q$base <- calibrate_base(p$base, target, function(b) { q$base <- b; terms_from(q, a) })
  t <- terms_from(q, a); now <- evaluate_plan(inp$current_price, t)
  gain <- sapply(c("rules_only", "recommended", "no_pack_rule", "same_margin", "same_percent"), function(n) sum(evaluate_plan(plans[[n]], t)$profit) - sum(now$profit))
  moving <- t; moving$promo_prices <- "percent"        # the same plans if promotion prices move with regular prices
  gain <- c(gain, sapply(c(recommended_promo_moves = "recommended", promo_moves = "promo_moves"), function(n) sum(evaluate_plan(plans[[n]], moving)$profit) - sum(now$profit)))
  plan <- evaluate_plan(plans$recommended, t)
  volume <- 100 * (sum(plan$ounces) / sum(now$ounces) - 1)
  item_gain <- sapply(1:11, function(i) { y <- plans$recommended; y[i] <- inp$current_price[i]; sum(plan$profit) - sum(evaluate_plan(y, t)$profit) })
  rate <- unlist(lapply(c(0, .5, 1), function(f) { u <- t; u$supplier <- f; full <- sum(evaluate_plan(inp$current_price, u)$profit)      # promoting half as often, and never
    sapply(c(.5, 0), function(m) { u$rate <- t$rate * m; sum(evaluate_plan(inp$current_price, u)$profit) - full }) }))
  promo <- unlist(lapply(1:11, function(i) lapply(1:0, function(ad) sapply(c(0, .5, 1), function(f) { t$supplier <- f; one_promotion(i, typical_cut[i], ad, t)$category_profit }))))
  split <- unlist(lapply(1:11, function(i) { o <- one_promotion(i, typical_cut[i], 1, t); c(o$new, o$from_others, o$from_later) / o$own_ounces }))
  list(draw = c(k, q$growth, q$pull, s1$coef[, 1:3], q$base / inp$ounces), gain = gain, volume = volume, item_gain = item_gain, rate = rate, promo = promo, split = split,
       response = as.vector(t(price_response(t))), best = if (optimize) best_plan(inp, t, a) else rep(NA, 11), base_profit = sum(now$profit))
}
cores <- if (.Platform$OS.type == "windows") 1 else detectCores()
out <- mclapply(1:DRAWS, one_draw, mc.cores = cores)
pull <- function(n) do.call(rbind, lapply(out, `[[`, n)); save <- function(d, f, where = file.path("data", "processed")) write.csv(d, file.path(where, f), row.names = FALSE)

draws <- as.data.frame(pull("draw")); names(draws) <- c("draw", "growth", "pull_forward", paste0(rep(c("regular", "cut", "ad", "base"), each = 11), 1:11)); save(draws, "draws.csv", "shared")
range90 <- function(m) t(apply(m, 2, quantile, c(.05, .5, .95), names = FALSE))
g <- pull("gain"); r <- range90(g)
gains <- data.frame(plan = colnames(g), low = r[, 1], middle = r[, 2], high = r[, 3], beats_current = colMeans(g > 0), beats_rules_only = colMeans(g > g[, "rules_only"]))
save(gains, "plan_uncertainty.csv"); print(gains, digits = 4)
v <- pull("volume"); cat("volume change of the plan, 5th/50th/95th:", quantile(v, c(.05, .5, .95)), "| loses more than 2%:", mean(v < -2), "| more than 3%:", mean(v < -3), "\n")
b <- pull("best"); cur <- matrix(inp$current_price, DRAWS, 11, byrow = TRUE); ig <- pull("item_gain"); ri <- range90(ig)
steady <- data.frame(item = 1:11, name = inp$name, current = inp$current_price, recommended = plans$recommended, adds_low = ri[, 1], adds_middle = ri[, 2], adds_high = ri[, 3], adds_profit_share = colMeans(ig > 0),
  raise = colMeans(b > cur + 1e-9, na.rm = TRUE), same = colMeans(abs(b - cur) < 1e-9, na.rm = TRUE), lower = colMeans(b < cur - 1e-9, na.rm = TRUE), price_low = apply(b, 2, quantile, .05, na.rm = TRUE), price_high = apply(b, 2, quantile, .95, na.rm = TRUE))
save(setNames(as.data.frame(b), paste0("price", 1:11)), "best_prices_by_draw.csv"); save(steady, "plan_steadiness.csv"); print(steady, digits = 3)
save(data.frame(item = rep(1:11, 11), affected_item = rep(1:11, each = 11), response = as.vector(t(price_response(terms_from(p, a)))), low = range90(pull("response"))[, 1], high = range90(pull("response"))[, 3]), "price_response.csv")
rp <- range90(pull("promo")); promo <- data.frame(item = rep(1:11, each = 6), name = rep(inp$name, each = 6), advertised = rep(rep(1:0, each = 3), 11), supplier_share = rep(c(0, .5, 1), 22),
  low = rp[, 1], middle = rp[, 2], high = rp[, 3], profitable = colMeans(pull("promo") > 0)); save(promo, "promotion_uncertainty.csv")
pr <- pull("promo"); need <- sapply(1:22, function(k) -pr[, 3 * k - 2] / (pr[, 3 * k] - pr[, 3 * k - 2]))      # supplier share at which category profit is zero
rn <- range90(need); breakeven <- data.frame(item = rep(1:11, each = 2), name = rep(inp$name, each = 2), advertised = rep(1:0, 11), low = rn[, 1], middle = rn[, 2], high = rn[, 3])
save(breakeven, "break_even_supplier_share.csv"); print(breakeven, digits = 2)
rr <- range90(pull("rate")); rates <- data.frame(supplier_share = rep(c(0, .5, 1), each = 2), promotion_weeks = rep(c(.5, 0), 3), low = rr[, 1], middle = rr[, 2], high = rr[, 3], better = colMeans(pull("rate") > 0))
save(rates, "promotion_rate_uncertainty.csv"); print(rates, digits = 4)
rs <- range90(pull("split")); cat("\nsplit of an advertised promotion, middle of items: new", mean(rs[c(TRUE, FALSE, FALSE), 2]), "switched", mean(rs[c(FALSE, TRUE, FALSE), 2]), "later", mean(rs[c(FALSE, FALSE, TRUE), 2]), "\n")
print(round(cbind(rs[seq(1, 33, 3), ], rs[seq(2, 33, 3), ], rs[seq(3, 33, 3), ]), 2))
cat("growth range", quantile(draws$growth, c(.05, .5, .95)), "| pull forward", quantile(draws$pull_forward, c(.05, .5, .95)), "| at zero:", mean(draws$pull_forward == 0), "\n")
