# Work through the data checks in the context brief and save summary tables.
# Author: Peter Thompson
# Run from the project folder after r/01_export_data.R: Rscript r/02_check_data.R
# No model is fitted here. Every number is a count, an average, or a ratio.

yx <- read.csv(file.path("data", "raw", "yx.csv"))
storedemo <- read.csv(file.path("data", "raw", "storedemo.csv"))
out_dir <- file.path("data", "processed")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
save_table <- function(x, name) write.csv(x, file.path(out_dir, name), row.names = FALSE)

items <- data.frame(
  item = 1:11,
  name = c("Tropicana Premium 64 oz", "Tropicana Premium 96 oz", "Florida's Natural 64 oz",
           "Tropicana 64 oz", "Minute Maid 64 oz", "Minute Maid 96 oz", "Citrus Hill 64 oz",
           "Tree Fresh 64 oz", "Florida Gold 64 oz", "Dominick's 64 oz", "Dominick's 128 oz"),
  ounces = c(64, 96, 64, 64, 64, 96, 64, 64, 64, 64, 128)
)
sz <- items$ounces
stores <- sort(unique(yx$store)); weeks <- 40:160
n_s <- length(stores); n_w <- length(weeks); n_i <- 11
week_start <- as.Date("1989-09-14") + 7 * (weeks - 1)   # Week 1 began September 14, 1989.
wk <- function(w) w - 39                                # week number -> position

# ---- Reshape to store x week x item, in cartons and dollars per carton ----
own_ppo <- as.matrix(yx[, paste0("price", 1:11)])[cbind(seq_len(nrow(yx)), yx$brand)]
cube <- function(v) {
  a <- array(NA_real_, c(n_s, n_w, n_i))
  a[cbind(match(yx$store, stores), yx$week - 39, yx$brand)] <- v
  a
}
oz_sold <- cube(exp(yx$logmove))
cartons <- cube(exp(yx$logmove) / sz[yx$brand])
price   <- cube(own_ppo * sz[yx$brand])
margin  <- cube(yx$profit)                 # percent of price
cost    <- price * (1 - margin / 100)
deal    <- cube(yx$deal) == 1
ad      <- cube(yx$feat) >= 0.5            # feat is a share for a few rows; half or more counts

by_item <- function(f) sapply(1:n_i, f)
cat("\n== Structure ==\n")
cat("rows", nrow(yx), "| columns", ncol(yx), "| stores", n_s, "| weeks", min(yx$week), "to", max(yx$week),
    "|", format(week_start[1]), "to", format(week_start[n_w] + 6), "\n")
cat("missing values", sum(is.na(yx)), "| duplicate store-item-weeks",
    sum(duplicated(yx[, c("store", "brand", "week")])), "| storedemo", dim(storedemo),
    "| stores matched", all(stores %in% storedemo$STORE), "\n")

# ---- Check 1: is volume in ounces? ----
whole <- function(x, unit) mean(abs(x / unit - round(x / unit)) < 1e-4)
check1 <- cbind(items, t(by_item(function(b) {
  v <- exp(yx$logmove[yx$brand == b])
  c(pct_whole_cartons = 100 * whole(v, sz[b]),
    pct_whole_if_64oz = 100 * whole(v, 64), pct_whole_if_96oz = 100 * whole(v, 96),
    pct_whole_if_128oz = 100 * whole(v, 128),
    median_cartons = median(v / sz[b]), max_cartons = max(v / sz[b]))
})))
cat("\n== Check 1: volume in ounces ==\n"); print(check1, digits = 4); save_table(check1, "check1_volume_units.csv")

# ---- Check 2: are prices dollars per ounce? ----
check2 <- cbind(items, t(by_item(function(b) {
  p <- price[, , b]; p <- p[!is.na(p)]
  c(min_price = min(p), median_price = median(p), max_price = max(p),
    pct_whole_cents = 100 * mean(abs(100 * p - round(100 * p)) < 1e-3),
    pct_ending_in_9 = 100 * mean(round(100 * p) %% 10 == 9))
})))
cat("\n== Check 2: price per ounce ==\n"); print(check2, digits = 4); save_table(check2, "check2_price_units.csv")

# ---- Check 3: is profit a gross margin percent? ----
# Stores pay about the same cost in a week. Under the right definition, implied cost should
# agree across stores even when shelf prices differ.
cv <- function(a) apply(a, c(2, 3), function(x) sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE))
differ <- cv(price) > 0.03
cost_if_markup <- price / (1 + margin / 100)
cat("\n== Check 3: margin definition ==\n")
cat("range", range(margin, na.rm = TRUE), "| item-weeks where prices differ by store", sum(differ), "\n")
cat("spread across stores (median CV): price", median(cv(price)[differ]),
    "| cost if share of price", median(cv(cost)[differ]),
    "| cost if markup on cost", median(cv(cost_if_markup)[differ]), "\n")
wk_cost <- apply(cost, c(2, 3), median, na.rm = TRUE)
gap <- abs(sweep(cost, c(2, 3), wk_cost))
cat("rows with cost within 1 cent of that week's median:", mean(gap <= 0.01, na.rm = TRUE), "\n")
cat("rows with margin under 1%:", mean(margin < 1, na.rm = TRUE), "| negative:", sum(margin < 0, na.rm = TRUE), "\n")

# ---- Regular price ----
# The level the price came from and went back to: the lower of (a) the highest price in this week
# and the 7 before it, and (b) the highest price in this week and the 7 after it. In the first and
# last 7 weeks only the side with a full window is used.
regular_price <- function(p, k = 8) {
  r <- p; n <- dim(p)[2]
  hi <- function(s, b, a, z) max(p[s, a:z, b], na.rm = TRUE)
  for (b in seq_len(dim(p)[3])) for (s in seq_len(dim(p)[1])) for (t in seq_len(n)) {
    if (is.na(p[s, t, b])) next
    back <- hi(s, b, max(1, t - k + 1), t); ahead <- hi(s, b, t, min(n, t + k - 1))
    r[s, t, b] <- if (t < k) ahead else if (t > n - k + 1) back else min(back, ahead)
  }
  r
}
regular <- regular_price(price)
cut <- 1 - price / regular
eps <- 5e-4                                # tolerance so an exact 10% cut counts
promo <- cut >= 0.10 - eps

# ---- Check 4: does cost lag? ----
ev <- list()
for (b in 1:n_i) for (s in 1:n_s) {
  x <- promo[s, , b]; k <- cost[s, , b]
  for (t in 6:112) {                       # start after 4 clean weeks, with room to follow up
    if (is.na(x[t]) || !x[t] || anyNA(x[(t - 4):(t - 1)]) || any(x[(t - 4):(t - 1)])) next
    e <- t; while (e < n_w && !is.na(x[e + 1]) && x[e + 1]) e <- e + 1
    if (e + 8 > n_w || is.na(x[e + 1])) next
    base <- mean(k[(t - 4):(t - 2)])
    still_off <- cumsum(ifelse(is.na(x[(e + 1):(e + 8)]), 1, x[(e + 1):(e + 8)])) == 0
    after <- ifelse(still_off, k[(e + 1):(e + 8)] / base, NA)
    ev[[length(ev) + 1]] <- c(b, t, e - t + 1, k[t] / base,
                              (base - k[t]) / (regular[s, t, b] - price[s, t, b]), after)
  }
}
ev <- do.call(rbind, ev); funded <- ev[, 4] <= 0.95
cat("\n== Check 4: cost lag ==\n")
cat("promotions followed", nrow(ev), "| one week long", mean(ev[, 3] == 1), "| two weeks or less", mean(ev[, 3] <= 2), "\n")
cat("cost at least 5% lower in the first promotion week:", mean(funded), "\n")
cat("those: cost index in week 1", median(ev[funded, 4]), "| 1 to 8 weeks after the price went back up:",
    round(apply(ev[funded, 6:13], 2, median, na.rm = TRUE), 3), "\n")
cat("  share still 3% or more below:", round(colMeans(ev[funded, 6:13] < 0.97, na.rm = TRUE), 2), "\n")
share <- pmin(pmax(ev[, 5], -1), 1.5)
funding <- cbind(items, promotions = by_item(function(b) sum(ev[, 1] == b)),
                 cost_drop_share_mean = by_item(function(b) mean(share[ev[, 1] == b])),
                 cost_drop_share_median = by_item(function(b) median(ev[ev[, 1] == b, 5])))
cat("cost drop as a share of the price cut, all items:", mean(share), "\n"); print(funding, digits = 2)
save_table(funding, "check4_cost_drop_share.csv")

# ---- Check 5: are promotions under-recorded? ----
ok <- !is.na(price); flagged <- deal | ad
typical <- apply(ifelse(promo, NA, cartons), c(1, 3), median, na.rm = TRUE)
lift <- sweep(cartons, c(1, 3), typical, "/")
no_cut <- cut < 0.05 - eps
prev_promo <- array(FALSE, dim(promo)); prev_promo[, -1, ] <- promo[, -n_w, ]
unflagged <- promo & !flagged
cat("\n== Check 5: promotion flags ==\n")
cat("store-item-weeks with a 10%+ cut:", sum(promo, na.rm = TRUE), mean(promo[ok]),
    "| no deal or ad marked:", sum(unflagged, na.rm = TRUE), sum(unflagged, na.rm = TRUE) / sum(promo, na.rm = TRUE), "\n")
cat("of those, second or later week:", mean(prev_promo[which(unflagged)], na.rm = TRUE),
    "| share of 20%+ cuts unmarked:", mean(unflagged[which(cut >= 0.20 - eps)]), "\n")
cat("deal marked:", mean(deal[ok]), "| of those, cut under 5%:", mean(no_cut[which(deal)]),
    "| ad marked, cut under 5%:", mean(no_cut[which(ad)]), "\n")
cat("median lift: cut, unmarked", median(lift[which(unflagged)]), "| cut, marked", median(lift[which(promo & flagged)]),
    "| deal, no cut, no ad", median(lift[which(no_cut & deal & !ad)]), "| ad, no cut", median(lift[which(no_cut & ad)]), "\n")
q <- which(no_cut & !flagged)
cat("no cut and no flag, volume over 3 times typical:", sum(lift[q] > 3), "of", length(q), mean(lift[q] > 3), "\n")
cat("cut with ad", sum(promo & ad, na.rm = TRUE), "| cut, no ad", sum(promo & !ad, na.rm = TRUE),
    "| ad, no 10% cut", sum(ad & !promo, na.rm = TRUE), "\n")

# ---- Check 6: missing weeks ----
gone <- is.na(price[, , 1])
cat("\n== Check 6: missing weeks ==\n")
cat("possible", n_s * n_w * n_i, "| missing", n_s * n_w * n_i - nrow(yx), 1 - nrow(yx) / (n_s * n_w * n_i),
    "| missing store-weeks", sum(gone), "| all 11 items missing together", all(apply(is.na(price), c(1, 2), sum) %in% c(0, 11)), "\n")
ms <- setNames(rowSums(gone), stores); mw <- setNames(colSums(gone), weeks)
cat("stores with none missing", sum(ms == 0), "| most:", paste(names(sort(-ms))[1:5], sort(ms, decreasing = TRUE)[1:5], sep = ":"), "\n")
cat("weeks with most:", paste(names(sort(-mw))[1:4], sort(mw, decreasing = TRUE)[1:4], sep = ":"),
    "| store 134 weeks", range(weeks[gone[stores == 134, ]]), "| store 137 weeks", range(weeks[gone[stores == 137, ]]), "\n")
save_table(data.frame(store = stores, missing_weeks = ms), "check6_missing_by_store.csv")
save_table(data.frame(week = weeks, missing_stores = mw), "check6_missing_by_week.csv")

# ---- Check 7: how much do prices vary? ----
changes <- function(a, b) median(apply(a[, , b], 1, function(z) { z <- z[!is.na(z)]; sum(abs(diff(z)) >= 0.0095) }))
last13 <- (n_w - 12):n_w; last52 <- (n_w - 51):n_w
now <- by_item(function(b) median(regular[, last13, b], na.rm = TRUE))
now_cost <- by_item(function(b) median(ifelse(promo, NA, cost)[, last13, b], na.rm = TRUE))
q <- function(a, w, b, p) unname(quantile(a[, w, b], p, na.rm = TRUE))
check7 <- cbind(items,
  min_price = by_item(function(b) min(price[, , b], na.rm = TRUE)),
  max_price = by_item(function(b) max(price[, , b], na.rm = TRUE)),
  price_changes_per_store = by_item(function(b) changes(price, b)),
  regular_low = by_item(function(b) q(regular, 1:n_w, b, .01)), regular_high = by_item(function(b) q(regular, 1:n_w, b, .99)),
  regular_changes_per_store = by_item(function(b) changes(regular, b)),
  current_regular = now, current_cents_per_oz = 100 * now / sz, current_cost = now_cost,
  current_margin_pct = 100 * (1 - now_cost / now))
cat("\n== Check 7: price variation and current levels ==\n"); print(check7, digits = 3); save_table(check7, "check7_price_variation.csv")
yoy <- regular[, 53:n_w, ] / regular[, 1:(n_w - 52), ] - 1
cat("regular price changes over 52 weeks bigger than 10%:", mean(abs(yoy) > 0.10, na.rm = TRUE), "\n")

# ---- Promotion frequency by item ----
promo_tab <- cbind(items,
  pct_weeks_promoted = 100 * apply(promo, 3, mean, na.rm = TRUE),
  pct_weeks_with_ad = 100 * apply(promo & ad, 3, sum, na.rm = TRUE) / apply(ok, 3, sum),
  pct_weeks_no_ad = 100 * apply(promo & !ad, 3, sum, na.rm = TRUE) / apply(ok, 3, sum),
  average_cut_pct = 100 * by_item(function(b) mean(cut[, , b][which(promo[, , b])])),
  pct_weeks_promoted_last_52 = 100 * apply(promo[, last52, ], 3, mean, na.rm = TRUE),
  pct_volume_on_promotion = 100 * by_item(function(b) sum(cartons[, , b][which(promo[, , b])]) / sum(cartons[, , b], na.rm = TRUE)),
  margin_on_promotion = 100 * by_item(function(b) { k <- which(promo[, , b]); 1 - sum((cost * cartons)[, , b][k]) / sum((price * cartons)[, , b][k]) }),
  margin_other_weeks = 100 * by_item(function(b) { k <- which(!promo[, , b]); 1 - sum((cost * cartons)[, , b][k]) / sum((price * cartons)[, , b][k]) }))
cat("\n== Promotion frequency ==\n"); print(promo_tab, digits = 3); save_table(promo_tab, "promotion_frequency.csv")
cat("share of ounces sold on promotion:", sum(oz_sold[which(promo)]) / sum(oz_sold, na.rm = TRUE),
    "| last 52 weeks:", sum(oz_sold[, last52, ][which(promo[, last52, ])]) / sum(oz_sold[, last52, ], na.rm = TRUE), "\n")
sens <- sapply(c(.05, .10, .15, .20), function(d) mean(cut[ok] >= d - eps))
cat("share of store-item-weeks at 5/10/15/20% cut:", round(sens, 3), "\n")
cat("10% rule with a 5-week and 13-week window:", mean(1 - price[ok] / regular_price(price, 5)[ok] >= .10 - eps),
    mean(1 - price[ok] / regular_price(price, 13)[ok] >= .10 - eps), "\n")
trail <- price
for (b in 1:n_i) for (s in 1:n_s) for (t in 1:n_w) if (ok[s, t, b]) trail[s, t, b] <- max(price[s, max(1, t - 7):t, b], na.rm = TRUE)
cat("10% rule looking back only:", mean(1 - price[ok] / trail[ok] >= .10 - eps), "\n")
cat("category margin:", 1 - sum(cost * cartons, na.rm = TRUE) / sum(price * cartons, na.rm = TRUE), "\n")

# ---- Pack sizes and store brand ----
ppo <- sweep(regular, 3, sz, "/")
cat("\n== Pack size and store brand rules ==\n")
for (p in list(c(1, 2), c(5, 6), c(10, 11))) {
  d <- ppo[, , p[2]] > ppo[, , p[1]] + 1e-6
  cat(items$name[p[2]], "dearer per ounce than", items$name[p[1]], ": all weeks", mean(d, na.rm = TRUE),
      "| last 13", mean(d[, last13], na.rm = TRUE), "| gap now", now[p[2]] / sz[p[2]] / (now[p[1]] / sz[p[1]]) - 1, "\n")
}
sb <- ppo[, , 10] > ppo[, , 9] + 1e-6
cat("Dominick's 64 oz above Florida Gold 64 oz: all weeks", mean(sb, na.rm = TRUE), "| last 13", mean(sb[, last13], na.rm = TRUE), "\n")
oth <- apply(ppo[, , c(1, 3, 4, 5, 7, 8)], c(1, 2), min)
cat("Dominick's 64 oz above the cheapest other national brand, last 13:", mean((ppo[, , 10] > oth + 1e-6)[, last13], na.rm = TRUE), "\n")

# ---- Price zones: group stores that share regular prices, last 26 weeks ----
last26 <- (n_w - 25):n_w
flat <- matrix(regular[, last26, ], n_s); d <- matrix(0, n_s, n_s)
for (i in 1:n_s) for (j in 1:n_s) d[i, j] <- mean(abs(flat[i, ] - flat[j, ]) > 0.015, na.rm = TRUE)
zone <- cutree(hclust(as.dist(d), "average"), h = 0.3)
big <- names(sort(-table(zone)))[1:4]
zones <- cbind(items, sapply(big, function(z) apply(regular[zone == z, last26, ], 3, median, na.rm = TRUE)))
names(zones)[4:7] <- paste0("group_of_", table(zone)[big], "_stores")
cat("\n== Price zones ==\n"); print(zones, digits = 3); print(sort(table(zone), decreasing = TRUE)); save_table(zones, "price_zones.csv")

# ---- Possible price test on the store brand, weeks 106 to 135 ----
w <- wk(106:135)
steady <- rowMeans(abs(price[, w, 10] - 1.58) < 0.011, na.rm = TRUE)
cat("\n== Store brand price, weeks 106 to 135 ==\n")
cat("stores at $1.58 in 90%+ of weeks:", sum(steady >= 0.9), "| others, typical share at $1.58:", median(steady[steady < 0.9]), "\n")
print(table(steady = steady >= 0.9, zone = zone))
nodeal <- rowMeans(deal[, wk(94:103), 1], na.rm = TRUE)
cat("stores with almost no Tropicana Premium deals marked in weeks 94 to 103:", sum(nodeal < 0.2),
    "| of those, in the steady group:", sum(nodeal < 0.2 & steady >= 0.9), "\n")

# ---- Other numbers used in the write-up ----
cat("\n== Other ==\n")
cost_now <- function(w) round(by_item(function(b) median(ifelse(promo, NA, cost)[, w, b], na.rm = TRUE)), 2)
cat("regular-week cost, last 13:", cost_now(last13), "\n                   last 26:", cost_now(last26), "\n                   last 52:", cost_now(last52), "\n")
cat("margins above 60%:", sum(margin > 60, na.rm = TRUE), "| above 80%:", sum(margin > 80, na.rm = TRUE), "\n")
ends <- function(set) by_item(function(b) { x <- seq(1, 999) ; x <- x[x >= 90 * now[b] - 1e-6 & x <= 110 * now[b] + 1e-6]; sum(x %% 10 %in% set) })
cat("prices within 10% of current, ending in 9:", ends(9), "| ending in 5 or 9:", ends(c(5, 9)), "\n")
last_digit <- round(100 * price[ok]) %% 10
cat("shelf prices ending in 9:", mean(last_digit == 9), "| in 5:", mean(last_digit == 5), "\n")
after_promo <- prev_promo & !promo; after_promo[is.na(after_promo)] <- FALSE
cat("volume in the first week after a promotion, against typical:", median(lift[after_promo], na.rm = TRUE), "\n")
r52 <- by_item(function(b) q(regular, last52, b, .99)); l52 <- by_item(function(b) q(regular, last52, b, .01))
cat("room to rise before leaving the last-52-week range:", round(100 * (r52 / now - 1), 1), "\n")
cat("room to fall:", round(100 * (l52 / now - 1), 1), "\n")
cat("store-item-weeks above 5,000 cartons:", sum(cartons > 5000, na.rm = TRUE), "| rows where feat is a share:", sum(yx$feat > 0 & yx$feat < 1), "\n")

# ---- Weekly averages for the charts (averages across stores, not raw rows) ----
weekly <- do.call(rbind, lapply(1:n_i, function(b) data.frame(
  item = b, name = items$name[b], week = weeks, date = format(week_start),
  price = round(colMeans(price[, , b], na.rm = TRUE), 4),
  regular = round(colMeans(regular[, , b], na.rm = TRUE), 4),
  cartons = round(colMeans(cartons[, , b], na.rm = TRUE), 2),
  margin = round(100 * (1 - colSums(cost[, , b] * cartons[, , b], na.rm = TRUE) / colSums(price[, , b] * cartons[, , b], na.rm = TRUE)), 2),
  cost = round(colMeans(cost[, , b], na.rm = TRUE), 4),
  pct_stores_promoted = round(100 * colMeans(promo[, , b], na.rm = TRUE), 1))))
save_table(weekly, "weekly_item_averages.csv")
cat("\nCitrus Hill cartons per store by 26-week block:", round(tapply(weekly$cartons[weekly$item == 7], (0:120) %/% 26, mean)), "\n")
cat("Saved tables to", out_dir, "\n")
