# Price and promotion planning functions, used by the R scripts and the Shiny app.
# Author: Peter Thompson
# Formulas are in docs/model_spec.md. python/plan_functions.py mirrors this file.

PACK_PAIRS <- list(c(1, 2), c(5, 6), c(10, 11))      # small pack, large pack of the same brand
STORE_BRAND <- c(10, 11)
NATIONALS <- c(1:8)                                  # Florida Gold (item 9) is left out of the store brand rule

# Every combination of items on promotion in a week: 2^11 = 2,048 rows of zeros and ones.
STATES <- as.matrix(expand.grid(rep(list(0:1), 11))); dimnames(STATES) <- NULL

default_assumptions <- function() list(
  sensitivity = 1,        # multiplies every price effect
  switching = 1,          # multiplies the share of a promotion's lift that comes from other items
  pull_share = NA,        # share of new category volume borrowed from the next week; NA = model's estimate
  supplier_share = 0,     # share of each promotion discount paid by the supplier
  cost_change = rep(0, 11),   # percent change in cost by item, as a fraction
  max_change = 0.10, max_volume_loss = 0.02, pack_rule = TRUE, store_brand_rule = TRUE,
  hold = 7, goal = "profit",
  promo_rate = NULL,          # chance that each item is on promotion in a week; NULL = last year's rate
  promo_prices = "dollars")   # when a regular price changes, promotions keep the same price in "dollars" or the same "percent" off

# Turn estimates, starting volumes, and assumptions into the numbers the plan needs.
# depths lists the price cuts that actually ran: item, ad (0 or 1), cut, and chance (adds to 1 for each item).
plan_terms <- function(inp, depths, coef, growth, pull_forward, base_ounces, a = default_assumptions()) {
  g <- 1 - min(1, (1 - growth) * a$switching)
  k <- if (is.na(a$pull_share)) g * pull_forward / growth else g * a$pull_share
  b_reg <- coef[, "regular"] * a$sensitivity; b_cut <- coef[, "cut"] * a$sensitivity; b_ad <- coef[, "ad"]
  lift <- depths$chance * (1 - depths$cut)^b_cut[depths$item] * exp(b_ad[depths$item] * depths$ad)
  boost <- as.vector(rowsum(lift, depths$item))                              # average jump in appeal on promotion
  list(growth = g, pull = k, b_reg = b_reg, b_cut = b_cut, b_ad = b_ad, boost = boost,
       cut = as.vector(rowsum(lift * depths$cut, depths$item)) / boost,      # average cut per carton sold on promotion
       cost = inp$cost * (1 + a$cost_change), rate = if (is.null(a$promo_rate)) inp$promo_rate else a$promo_rate,
       supplier = a$supplier_share, promo_prices = a$promo_prices, base = base_ounces, total = sum(base_ounces), share = base_ounces / sum(base_ounces),
       current = inp$current_price, oz = inp$ounces)
}
state_chance <- function(rate) {
  p <- rep(1, nrow(STATES))
  for (i in 1:11) p <- p * ifelse(STATES[, i] == 1, rate[i], 1 - rate[i])
  p
}

# Appeal and money per carton for each item at a regular price.
# When a regular price changes, its promotions either keep the same price in dollars ("dollars"),
# which makes the cut a little deeper or shallower, or keep the same percent off ("percent").
# The supplier's payment stays at its share of today's discount, so raising a price can't raise the payment.
unit_terms <- function(price, i, t) {
  move <- price / t$current[i]
  if (t$promo_prices == "percent") { on_sale <- t$share[i] * move^t$b_reg[i] * t$boost[i]; net <- price * (1 - t$cut[i]) }
  else { on_sale <- t$share[i] * move^(t$b_reg[i] - t$b_cut[i]) * t$boost[i]; net <- t$current[i] * (1 - t$cut[i]) }
  list(regular = t$share[i] * move^t$b_reg[i], on_sale = on_sale, net = net, promo_margin = net + t$supplier * t$cut[i] * t$current[i] - t$cost[i])
}

# Expected week at a set of regular prices, averaged over every promotion combination.
evaluate_plan <- function(prices, t) {
  p <- state_chance(t$rate); u <- unit_terms(prices, 1:11, t)
  A <- sweep(1 - STATES, 2, u$regular, "*") + sweep(STATES, 2, u$on_sale, "*")
  D <- rowSums(A)
  week <- t$total * D^t$growth * sum(p * D^(-t$pull))
  reg <- colSums(p * week / D * A * (1 - STATES)); pro <- colSums(p * week / D * A * STATES)   # ounces
  data.frame(cartons = (reg + pro) / t$oz, promo_cartons = pro / t$oz, ounces = reg + pro,
             sales = (reg * prices + pro * u$net) / t$oz,
             profit = (reg * (prices - t$cost) + pro * u$promo_margin) / t$oz)
}

# Scale starting volumes so that the current plan reproduces last year's average week for every item.
calibrate_base <- function(start, target_ounces, make_terms) {
  b <- start
  for (k in 1:200) {
    e <- evaluate_plan(make_terms(b)$current, make_terms(b))$ounces
    b <- b * target_ounces / e
    if (max(abs(target_ounces / e - 1)) < 1e-12) break
  }
  b
}

# ---- Limits ----
candidate_prices <- function(inp, a) lapply(1:11, function(i) {
  now <- round(100 * inp$current_price[i])
  if (i %in% a$hold) return(now / 100)
  cents <- 1:2000; cents <- cents[cents %% 10 %in% c(5, 9)]
  ok <- cents >= now * (1 - a$max_change) - 1e-6 & cents <= now * (1 + a$max_change) + 1e-6 &
    cents >= 100 * inp$range_low[i] - 1e-6 & cents <= 100 * inp$range_high[i] + 1e-6
  sort(unique(c(cents[ok], now))) / 100
})
# TRUE for each row of prices that meets the pack size and store brand rules.
rules_met <- function(prices, inp, a) {
  prices <- if (is.matrix(prices)) prices else matrix(prices, 1)
  c_oz <- sweep(prices, 2, inp$ounces, "/"); ok <- rep(TRUE, nrow(prices))
  if (a$pack_rule) for (p in PACK_PAIRS) ok <- ok & c_oz[, p[2]] <= c_oz[, p[1]] + 1e-9
  if (a$store_brand_rule) for (s in STORE_BRAND) for (n in NATIONALS) ok <- ok & c_oz[, s] < c_oz[, n] - 1e-9
  ok
}
# Smallest total percent change that meets the price rules, ignoring profit.
rules_only_prices <- function(inp, a, cand) {
  out <- inp$current_price
  if (a$pack_rule) for (p in PACK_PAIRS) {
    if (out[p[2]] / inp$ounces[p[2]] <= out[p[1]] / inp$ounces[p[1]] + 1e-9) next
    grid <- expand.grid(s = cand[[p[1]]], l = cand[[p[2]]])
    grid <- grid[grid$l / inp$ounces[p[2]] <= grid$s / inp$ounces[p[1]] + 1e-9, ]
    if (nrow(grid) == 0) return(NULL)
    move <- abs(grid$s / inp$current_price[p[1]] - 1) + abs(grid$l / inp$current_price[p[2]] - 1)
    best <- order(round(move, 10), grid$s, grid$l)[1]
    out[p] <- c(grid$s[best], grid$l[best])
  }
  if (rules_met(out, inp, a)) out else NULL
}

# ---- Best plan within the limits ----
# The search changes one or two prices at a time, keeps the best move, and repeats until nothing improves.
# It starts from two places: the smallest changes that meet the price rules, and a plan found by putting a
# value on each ounce kept (or each dollar kept, when the goal is volume) and adjusting it until the limit is just met.
# Candidates are a fixed list, so R and Python search the same prices.
best_plan <- function(inp, t, a, start = NULL) {
  cand <- candidate_prices(inp, a); p <- state_chance(t$rate); now <- evaluate_plan(t$current, t)
  need_oz <- sum(now$ounces) * (1 - a$max_volume_loss); now_profit <- sum(now$profit)
  if (is.null(start)) start <- rules_only_prices(inp, a, cand)
  if (is.null(start)) return(NULL)
  D <- N <- S <- vector("list", 11)                    # appeal, margin, and sales by state and candidate price
  for (i in 1:11) {
    pr <- cand[[i]]; on <- STATES[, i]; u <- unit_terms(pr, i, t)
    D[[i]] <- outer(1 - on, u$regular) + outer(on, u$on_sale)
    N[[i]] <- outer(1 - on, u$regular * (pr - t$cost[i]) / t$oz[i]) + outer(on, u$on_sale * u$promo_margin / t$oz[i])
    S[[i]] <- outer(1 - on, u$regular * pr / t$oz[i]) + outer(on, u$on_sale * u$net / t$oz[i])
  }
  result <- function(d, n, s) {                         # ounces, profit, and sales; columns are candidate plans
    G <- colSums(p * d^(-t$pull)) * t$total; w <- p * d^(t$growth - 1)
    list(oz = G * colSums(w * d), profit = G * colSums(w * n), sales = if (a$goal == "sales") G * colSums(w * s))
  }
  goal <- function(z) switch(a$goal, profit = z$profit, sales = z$sales, volume = z$oz)
  slack <- function(z) if (a$goal == "volume") z$profit - now_profit else z$oz - need_oz      # room left under the limit
  strict <- function(z) ifelse(slack(z) >= -1e-9 & z$oz >= need_oz - 1e-9, goal(z), -Inf)
  search <- function(at, blocks, value) {
    pick <- function(M) Reduce(`+`, lapply(1:11, function(i) M[[i]][, at[i]]))
    d <- pick(D); n <- pick(N); s <- pick(S); z <- result(cbind(d), cbind(n), cbind(s)); best <- value(z)
    repeat {
      before <- best
      for (b in blocks) {
        i <- b[1]; j <- b[2]; ci <- rep(seq_along(cand[[i]]), times = length(cand[[j]])); cj <- rep(seq_along(cand[[j]]), each = length(cand[[i]]))
        if (i == j) ci <- cj <- seq_along(cand[[i]])
        if (length(ci) == 1) next
        trial <- matrix(sapply(1:11, function(k) cand[[k]][at[k]]), length(ci), 11, byrow = TRUE)
        trial[, i] <- cand[[i]][ci]; trial[, j] <- cand[[j]][cj]
        ok <- which(rules_met(trial, inp, a)); if (!length(ok)) next
        ci <- ci[ok]; cj <- cj[ok]
        move <- function(M, total) { m <- total - M[[i]][, at[i]] + M[[i]][, ci, drop = FALSE]
          if (i == j) m else m - M[[j]][, at[j]] + M[[j]][, cj, drop = FALSE] }
        dd <- move(D, d); nn <- move(N, n); ss <- if (a$goal == "sales") move(S, s) else nn
        zz <- result(dd, nn, ss); v <- value(zz); m <- which.max(v)
        if (v[m] > best + 1e-7) { best <- v[m]; at[i] <- ci[m]; at[j] <- cj[m]; d <- dd[, m]; n <- nn[, m]; s <- ss[, m]; z <- lapply(zz, `[`, m) }
      }
      if (!(best > before + 1e-7)) break
    }
    list(at = at, value = best, slack = slack(z))
  }
  first <- sapply(1:11, function(i) which.min(abs(cand[[i]] - start[i])))
  few <- c(lapply(1:11, function(i) c(i, i)), PACK_PAIRS)
  pairs <- unlist(lapply(1:10, function(i) lapply((i + 1):11, function(j) c(i, j))), recursive = FALSE)
  priced <- function(worth, at) search(at, few, function(z) goal(z) + worth * slack(z))
  met <- NULL; r <- priced(0, first)                    # first with no value on the limit, then raise it until the limit is met
  if (r$slack >= -1e-9) met <- r else {
    low <- 0; high <- if (a$goal == "volume") 1 else 0.001
    for (k in 1:20) { r <- priced(high, r$at); if (r$slack >= -1e-9) { met <- r; break }; low <- high; high <- high * 2 }
    if (!is.null(met)) for (k in 1:8) { mid <- (low + high) / 2; r <- priced(mid, met$at); if (r$slack >= -1e-9) { met <- r; high <- mid } else low <- mid }
  }
  best <- NULL
  for (at in if (is.null(met)) list(first) else list(met$at, first)) { r <- search(at, pairs, strict)
    if (is.finite(r$value) && (is.null(best) || r$value > best$value + 1e-7)) best <- r }
  if (is.null(best)) return(NULL)
  sapply(1:11, function(i) cand[[i]][best$at[i]])
}

# ---- One promotion, with every other item at its regular price ----
one_promotion <- function(item, cut, ad, t, prices = t$current) {
  appeal <- t$share * (prices / t$current)^t$b_reg; D0 <- sum(appeal)
  lift <- (1 - cut)^t$b_cut[item] * exp(t$b_ad[item] * ad)
  up <- appeal; up[item] <- appeal[item] * lift; D1 <- sum(up)
  steady <- D0^(-t$pull); week <- function(D) t$total * D^t$growth * steady
  before <- week(D0) * appeal / D0; during <- week(D1) * up / D1
  after <- t$total * D0^t$growth * D1^(-t$pull) * appeal / D0     # the week after, prices back to normal
  margin <- (prices - t$cost) / t$oz
  net <- (prices[item] * (1 - cut * (1 - t$supplier)) - t$cost[item]) / t$oz[item]
  own <- during[item] - before[item]; others <- sum(before[-item] - during[-item]); later <- sum(before - after)
  need <- if (net > 0) margin[item] / net - 1 else Inf            # break-even lift on the item alone
  list(own_ounces = own, from_others = others, from_later = later, new = own - others - later,
       lift = during[item] / before[item] - 1, break_even_lift = need,
       item_profit = during[item] * net - before[item] * margin[item],
       others_profit = sum((during - before)[-item] * margin[-item]), later_profit = sum((after - before) * margin),
       category_profit = during[item] * net - before[item] * margin[item] + sum((during - before)[-item] * margin[-item]) +
         sum((after - before) * margin))
}

# ---- Two simple rules to compare the plan with ----
# Each uses the best single number that keeps volume within the limit, with prices rounded to the nearest allowed price.
simple_rule <- function(inp, t, a, kind) {
  cand <- candidate_prices(inp, a); now <- evaluate_plan(t$current, t)
  grid <- if (kind == "same_margin") seq(0.05, 0.60, by = 0.005) else seq(-a$max_change, a$max_change, by = 0.01)
  best <- NULL
  for (g in grid) {
    want <- if (kind == "same_margin") t$cost / (1 - g) else t$current * (1 + g)
    prices <- sapply(1:11, function(i) cand[[i]][which.min(round(abs(cand[[i]] - want[i]), 9))])
    e <- evaluate_plan(prices, t)
    if (sum(e$ounces) >= sum(now$ounces) * (1 - a$max_volume_loss) - 1e-9 && (is.null(best) || sum(e$profit) > best$profit + 1e-9))
      best <- list(value = g, prices = prices, profit = sum(e$profit))
  }
  best
}

# ---- Load everything the plan needs from shared/ ----
load_plan_data <- function(folder = "shared") {
  inp <- read.csv(file.path(folder, "plan_inputs.csv")); depths <- read.csv(file.path(folder, "promotion_depths.csv"))
  coef <- as.matrix(read.csv(file.path(folder, "share_estimates.csv"))[, -1])
  ce <- read.csv(file.path(folder, "category_estimates.csv")); ce <- setNames(ce$value, ce$name)
  list(inp = inp, depths = depths, coef = coef, growth = ce[["growth"]], pull = ce[["pull_forward"]], base = inp$base_cartons * inp$ounces)
}
terms_from <- function(p, a = default_assumptions()) plan_terms(p$inp, p$depths, p$coef, p$growth, p$pull, p$base, a)

# Percent change in volume of each item (rows) for a 1% change in one item's regular price (columns), in a regular week.
# Counts both weeks: the change in this week's sales and what is borrowed from or left for the next.
price_response <- function(t) {
  own <- diag(t$b_reg)
  own - matrix(1 - (t$growth - t$pull), 11, 11) * matrix(t$share * t$b_reg, 11, 11, byrow = TRUE)
}
