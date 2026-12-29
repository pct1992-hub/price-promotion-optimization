# Tests for the R planning functions. Run from the project folder: Rscript tests/test_plan.R
# Author: Peter Thompson
library(testthat); source(file.path("r", "plan_functions.R"))
p <- load_plan_data(); inp <- p$inp; a <- default_assumptions(); t0 <- terms_from(p, a); now <- evaluate_plan(inp$current_price, t0)

test_that("the current plan reproduces last year's average week", expect_equal(now$cartons, inp$cartons_last_52, tolerance = 1e-9))
test_that("extra volume from a promotion adds up", { o <- one_promotion(4, .25, 1, t0)
  expect_equal(o$own_ounces, o$new + o$from_others + o$from_later); expect_true(all(c(o$new, o$from_others, o$from_later) > 0))
  expect_equal(o$category_profit, o$item_profit + o$others_profit + o$later_profit) })
test_that("a promotion with no cut and no ad does nothing", { o <- one_promotion(4, 0, 0, t0); expect_equal(c(o$own_ounces, o$category_profit), c(0, 0)) })
test_that("the break-even lift covers the discount on the item", { o <- one_promotion(4, .1, 0, t0); m <- inp$current_price[4] - inp$cost[4]
  expect_equal((1 + o$break_even_lift) * (m - .1 * inp$current_price[4]), m) })
test_that("the recommended plan stays within every limit", { b <- best_plan(inp, t0, a); e <- evaluate_plan(b, t0)
  expect_true(rules_met(b, inp, a)); expect_true(all(abs(b / inp$current_price - 1) <= .1 + 1e-9)); expect_equal(b[7], inp$current_price[7])
  expect_true(all(b >= inp$range_low - .005 & b <= inp$range_high + .005 | b == inp$current_price)); expect_gte(sum(e$ounces), .98 * sum(now$ounces))
  expect_true(all(round(100 * b) %% 10 %in% c(5, 9) | b == inp$current_price)) })
test_that("no single price change improves the plan", { b <- best_plan(inp, t0, a); top <- sum(evaluate_plan(b, t0)$profit); cand <- candidate_prices(inp, a)
  for (i in 1:11) for (v in cand[[i]]) { q <- b; q[i] <- v; e <- evaluate_plan(q, t0)
    if (rules_met(q, inp, a) && sum(e$ounces) >= .98 * sum(now$ounces)) expect_lte(sum(e$profit), top + 1e-6) } })
test_that("different starting prices lead to the same plan", { b <- best_plan(inp, t0, a); cand <- candidate_prices(inp, a)
  low <- rules_only_prices(inp, a, cand); low[c(3, 4, 5, 8)] <- sapply(cand[c(3, 4, 5, 8)], min); expect_equal(best_plan(inp, t0, a, low), b) })
test_that("no answer is given when no plan meets the limits", { tight <- modifyList(a, list(hold = 1:11)); expect_null(best_plan(inp, t0, tight)) })
cat("all R tests passed\n")
