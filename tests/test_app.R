# Tests for the app's functions. Run from the project folder: Rscript tests/test_app.R
# Author: Peter Thompson
library(testthat); source(file.path("r", "plan_functions.R")); source(file.path("r", "app_functions.R"))
p <- load_plan_data(); s <- default_settings(p); plain <- default_assumptions(); draws <- load_draws()
solve <- function(s) { a <- assumptions_from(s, p); t <- scenario(p, a); list(a = a, t = t, best = best_plan(p$inp, t, a)) }

test_that("the app starts from the model's own assumptions", { a <- assumptions_from(s, p); expect_equal(a$promo_rate, p$inp$promo_rate)
  for (n in setdiff(names(plain), c("promo_rate", "cost_change"))) expect_equal(a[[n]], plain[[n]], info = n); expect_true(all(a$cost_change == 0) && all(plain$cost_change == 0)) })
test_that("the app's first plan matches the saved results", { o <- solve(s); saved <- read.csv(file.path("data", "processed", "price_plan_detail.csv"))
  expect_equal(o$best, saved$recommended_price); g <- gain_by_sample(o$best, p, o$a, draws)
  expect_equal(length(g), 200); expect_equal(round(unname(quantile(g, c(.05, .95)))), c(17, 37)) })
test_that("current prices change nothing", { o <- solve(s); d <- compare_plan(p$inp$current_price, p, o$t); expect_equal(d$cartons, d$cartons_now); expect_equal(d$profit, d$profit_now) })
test_that("new response settings keep last year's volumes", for (change in list(list(sensitivity = 1.5), list(switching = 0), list(pull_share = 0))) {
  o <- solve(modifyList(s, change)); expect_equal(evaluate_plan(p$inp$current_price, o$t)$cartons, p$inp$cartons_last_52, tolerance = 1e-6) })
test_that("saved inputs load back the same", for (change in list(list(), list(goal = "sales", hold = c(1, 7), pull_share = 20, sensitivity = 1.2), list(hold = integer(0), cost_item = 4, cost_change = -10))) {
  mine <- modifyList(s, change); back <- settings_from_json(settings_to_json(mine), p); expect_null(back$error); expect_equal(back[names(mine)], mine) })
test_that("bad files are refused", { bad <- function(from, to) { text <- sub(from, to, settings_to_json(s)); expect_false(identical(as.character(text), as.character(settings_to_json(s)))); settings_from_json(text, p)$error }
  for (text in c("not json", "{}", '{"tool":"something else"}', "[1,2]")) expect_type(settings_from_json(text, p)$error, "character")
  expect_type(bad('"goal": *"profit"', '"goal":"luck"'), "character"); expect_type(bad('"max_change": *10', '"max_change":90'), "character") })
test_that("a price outside the data is flagged, and today's prices are not", { q <- p$inp$current_price; expect_length(range_warnings(q, p), 0); q[2] <- 6; expect_length(range_warnings(q, p), 1) })
test_that("only changed assumptions are labeled", { expect_length(changed_assumptions(s, p), 0); expect_length(changed_assumptions(modifyList(s, list(supplier_share = 50)), p), 1) })
test_that("no plan comes with a reason", { o <- solve(modifyList(s, list(max_change = 5))); expect_null(o$best); expect_true(nchar(paste(why_no_plan(p, o$a), collapse = " ")) > 20) })
cat("all app function tests passed\n")
