# Functions behind the planner app that don't draw anything. Used by the Shiny app and its tests.
# Author: Peter Thompson
# python/app_functions.py mirrors this file, and an inputs file saved from one app opens in the other.

WEEKS_PER_QUARTER <- 13

# Starting settings: the model's estimates and the agreed limits.
default_settings <- function(p) list(
  goal = "profit", max_change = 10, max_volume_loss = 2, pack_rule = TRUE, store_brand_rule = TRUE, hold = 7,
  cost_item = 0, cost_change = 0, supplier_share = 0,
  promo_prices = "dollars", promo_weeks = round(WEEKS_PER_QUARTER * p$inp$promo_rate, 1),
  sensitivity = 1, switching = 1, pull_share = NULL,
  prices = p$inp$current_price, promo_item = 4, promo_cut = 25, promo_ad = TRUE)

# Settings hold percents as whole numbers, as shown in the app. The planning functions use fractions.
assumptions_from <- function(s, p) {
  a <- default_assumptions()
  a$goal <- s$goal; a$max_change <- s$max_change / 100; a$max_volume_loss <- s$max_volume_loss / 100
  a$pack_rule <- s$pack_rule; a$store_brand_rule <- s$store_brand_rule; a$hold <- s$hold
  a$cost_change <- if (s$cost_item == 0) rep(s$cost_change / 100, 11) else replace(rep(0, 11), s$cost_item, s$cost_change / 100)
  a$supplier_share <- s$supplier_share / 100; a$promo_prices <- s$promo_prices
  a$sensitivity <- s$sensitivity; a$switching <- s$switching; a$pull_share <- if (is.null(s$pull_share)) NA else s$pull_share / 100
  start <- default_settings(p)$promo_weeks                 # an unchanged item keeps its exact rate, not the rounded one
  a$promo_rate <- ifelse(abs(s$promo_weeks - start) < 1e-9, p$inp$promo_rate, s$promo_weeks / WEEKS_PER_QUARTER)
  a
}

# Terms for the chosen assumptions. When shopper response changes, starting volumes are rescaled so that
# today's plan still reproduces last year's average week.
scenario <- function(p, a) {
  if (a$sensitivity != 1 || a$switching != 1 || !is.na(a$pull_share)) {
    last_year <- a; last_year["promo_rate"] <- list(NULL); q <- p
    p$base <- calibrate_base(p$base, p$inp$cartons_last_52 * p$inp$ounces, function(b) { q$base <- b; terms_from(q, last_year) })
  }
  terms_from(p, a)
}

load_draws <- function(folder = "shared") read.csv(file.path(folder, "draws.csv"))

# Gain of a plan over current prices in each of the 200 saved samples.
gain_by_sample <- function(prices, p, a, draws, progress = function(share) NULL) sapply(seq_len(nrow(draws)), function(k) {
  if (k %% 20 == 0) progress(k / nrow(draws))
  d <- draws[k, ]; q <- p; pick <- function(n) unlist(d[paste0(n, 1:11)], use.names = FALSE)
  q$coef <- cbind(regular = pick("regular"), cut = pick("cut"), ad = pick("ad")); q$growth <- d$growth; q$pull <- d$pull_forward; q$base <- pick("base") * p$inp$ounces
  t <- scenario(q, a); sum(evaluate_plan(prices, t)$profit) - sum(evaluate_plan(p$inp$current_price, t)$profit)
})

# One row per item, comparing a plan with current prices.
compare_plan <- function(prices, p, t) {
  now <- evaluate_plan(p$inp$current_price, t); new <- evaluate_plan(prices, t)
  data.frame(item = 1:11, name = p$inp$name, current_price = p$inp$current_price, price = prices, change_percent = 100 * (prices / p$inp$current_price - 1),
    cartons_now = now$cartons, cartons = new$cartons, sales_now = now$sales, sales = new$sales, profit_now = now$profit, profit = new$profit,
    ounces_now = now$ounces, ounces = new$ounces)
}

# Why no plan was found, in words.
why_no_plan <- function(p, a) {
  if (is.null(rules_only_prices(p$inp, a, candidate_prices(p$inp, a))))
    sprintf("No prices within %g%% of today's meet the price rules. Allow a larger price change, hold fewer items, or turn off a rule.", 100 * a$max_change)
  else sprintf("No plan that meets the price rules keeps volume loss within %g%%. Allow a larger volume loss or price change, or turn off a rule.", 100 * a$max_volume_loss)
}

# Prices outside the range of regular prices seen in the last 52 weeks.
range_warnings <- function(prices, p) {
  out <- which(prices < p$inp$range_low - 0.005 | prices > p$inp$range_high + 0.005)
  sprintf("%s at $%.2f is outside the regular prices seen in the last 52 weeks ($%.2f to $%.2f). The model can't be trusted there.",
          p$inp$name[out], prices[out], p$inp$range_low[out], p$inp$range_high[out])
}

# Assumptions that differ from the model's estimates or today's costs, in words. Limits and the goal are choices, not assumptions.
changed_assumptions <- function(s, p) {
  d <- default_settings(p); out <- character()
  if (s$cost_change != 0) out <- c(out, sprintf("Costs %+g%% for %s", s$cost_change, if (s$cost_item == 0) "all items" else p$inp$name[s$cost_item]))
  if (s$supplier_share != d$supplier_share) out <- c(out, sprintf("Supplier pays %g%% of each discount (starts at 0%%)", s$supplier_share))
  if (s$promo_prices != d$promo_prices) out <- c(out, "Promotions keep the same percent off (starts at the same price in dollars)")
  weeks <- which(abs(s$promo_weeks - d$promo_weeks) > 1e-9)
  if (length(weeks)) out <- c(out, sprintf("Weeks on promotion changed for %s", if (length(weeks) == 1) p$inp$name[weeks] else paste(length(weeks), "items")))
  if (s$sensitivity != 1) out <- c(out, sprintf("Price sensitivity %g times the model's estimate", s$sensitivity))
  if (s$switching != 1) out <- c(out, sprintf("Switching between items %g times the model's estimate", s$switching))
  if (!is.null(s$pull_share)) out <- c(out, sprintf("%g%% of new volume pulled forward (the model estimates %.0f%%)", s$pull_share, 100 * p$pull / p$growth))
  out
}

# One change at a time from the chosen settings: what happens to the best plan?
assumption_cases <- function(s) {
  with <- function(...) { v <- list(...); s[names(v)] <- v; s }
  cases <- list("Shoppers 25% Less Sensitive to Price" = with(sensitivity = s$sensitivity * .75), "Shoppers 25% More Sensitive to Price" = with(sensitivity = s$sensitivity * 1.25),
    "Half as Much Switching Between Items" = with(switching = s$switching * .5), "50% More Switching Between Items" = with(switching = s$switching * 1.5),
    "No Volume Pulled Forward" = with(pull_share = 0), "All Costs Up 10%" = with(cost_item = 0, cost_change = 10),
    "Supplier Pays None of the Discount" = with(supplier_share = 0), "Supplier Pays Half of the Discount" = with(supplier_share = 50), "Supplier Pays All of the Discount" = with(supplier_share = 100),
    "Promotion Prices Stay the Same in Dollars" = with(promo_prices = "dollars"), "Promotions Keep the Same Percent Off" = with(promo_prices = "percent"))
  cases[!sapply(cases, function(v) isTRUE(all.equal(v, s)))]          # leave out changes that match the current settings
}
compare_assumptions <- function(s, p, progress = function(share, name) NULL) {
  score <- function(s) { a <- assumptions_from(s, p); t <- scenario(p, a); b <- best_plan(p$inp, t, a); if (is.null(b)) return(NULL)
    list(prices = b, gain = sum(evaluate_plan(b, t)$profit) - sum(evaluate_plan(p$inp$current_price, t)$profit)) }
  start <- score(s); if (is.null(start)) return(NULL); cases <- assumption_cases(s)
  rows <- lapply(seq_along(cases), function(k) { progress(k / length(cases), names(cases)[k]); r <- score(cases[[k]])
    data.frame(case = names(cases)[k], gain = if (is.null(r)) NA else r$gain, prices_changed = if (is.null(r)) NA else sum(abs(r$prices - start$prices) > 1e-9)) })
  out <- rbind(data.frame(case = "Your Settings", gain = start$gain, prices_changed = 0), do.call(rbind, rows))
  out$difference <- out$gain - start$gain
  out[order(-abs(out$difference)), ]
}

# ---- Saved inputs ----
settings_to_json <- function(s) jsonlite::toJSON(c(list(tool = "price-promotion-planner", version = 1), s[setdiff(names(s), "pull_share")], list(pull_share = s$pull_share)),
                                                 auto_unbox = TRUE, null = "null", digits = 10, pretty = TRUE)
# Reads a saved file and returns the settings, or a message that says what is wrong with it.
settings_from_json <- function(text, p) {
  d <- default_settings(p); bad <- function(m) list(error = m)
  v <- tryCatch(jsonlite::fromJSON(text), error = function(e) NULL)
  if (!is.list(v) || !identical(v$tool, "price-promotion-planner")) return(bad("This isn't an inputs file from the planner."))
  s <- d; for (n in setdiff(names(d), "hold")) if (!is.null(v[[n]])) s[[n]] <- v[[n]]
  s["pull_share"] <- list(v$pull_share); s$hold <- if (length(v$hold)) as.numeric(unlist(v$hold)) else numeric()
  num <- function(x, low, high, n = 1) is.numeric(x) && length(x) == n && !anyNA(x) && all(x >= low & x <= high)
  flag <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)
  ok <- c(goal = isTRUE(s$goal %in% c("profit", "sales", "volume")), promo_prices = isTRUE(s$promo_prices %in% c("dollars", "percent")),
    max_change = num(s$max_change, 5, 20), max_volume_loss = num(s$max_volume_loss, 0, 10), pack_rule = flag(s$pack_rule), store_brand_rule = flag(s$store_brand_rule),
    hold = all(s$hold %in% 1:11), cost_item = num(s$cost_item, 0, 11) && s$cost_item %% 1 == 0, cost_change = num(s$cost_change, -20, 20), supplier_share = num(s$supplier_share, 0, 100),
    promo_weeks = num(s$promo_weeks, 0, 13, 11), sensitivity = num(s$sensitivity, .5, 1.5), switching = num(s$switching, 0, 1.5), pull_share = is.null(s$pull_share) || num(s$pull_share, 0, 60),
    prices = num(s$prices, .5, 10, 11), promo_item = num(s$promo_item, 1, 11) && s$promo_item %% 1 == 0, promo_cut = num(s$promo_cut, 5, 60), promo_ad = flag(s$promo_ad))
  if (!all(ok)) return(bad(paste0("These inputs are missing or out of range: ", paste(names(ok)[!ok], collapse = ", "), ". Nothing was changed.")))
  s
}
