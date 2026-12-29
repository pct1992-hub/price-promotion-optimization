# Build the starting point for the promotion and price planning steps.
# Author: Peter Thompson
# Run from the project folder after r/04_fit_demand.R: Rscript r/05_plan_inputs.R
# Writes shared/plan_inputs.csv and shared/promotion_depths.csv, the item averages that both versions and both apps read.

source(file.path("r", "model_functions.R")); source(file.path("r", "plan_functions.R"))
x <- load_cubes(); n_w <- length(x$weeks)
last52 <- (n_w - 51):n_w; last26 <- (n_w - 25):n_w; last13 <- (n_w - 12):n_w
mid <- function(a, w, i, p = .5) unname(quantile(a[, w, i], p, na.rm = TRUE))
each <- function(f) sapply(1:N_ITEMS, f)

inputs <- data.frame(x$items,
  current_price = each(function(i) round(mid(x$regular, last13, i), 2)),                     # middle regular price, last 13 weeks
  cost = each(function(i) mid(ifelse(x$promo == 1, NA, x$cost), last26, i)),                 # middle cost in regular weeks, last 26 weeks
  range_low = each(function(i) mid(x$regular, last52, i, .01)), range_high = each(function(i) mid(x$regular, last52, i, .99)),
  lowest_price = each(function(i) min(x$price[, , i], na.rm = TRUE)), highest_price = each(function(i) max(x$price[, , i], na.rm = TRUE)),
  deepest_cut = each(function(i) mid(1 - x$price / x$regular, 1:n_w, i, .99)),
  promo_rate = each(function(i) mean(x$promo[, last52, i], na.rm = TRUE)),
  cartons_last_52 = each(function(i) mean(x$cartons[, last52, i], na.rm = TRUE)))

# The cuts that ran in the last 52 weeks: advertised and not, each split into five equal groups from shallow to deep.
depths <- do.call(rbind, lapply(1:N_ITEMS, function(i) {
  on <- which(x$promo[, last52, i] == 1); cut <- (1 - x$price / x$regular)[, last52, i][on]; ad <- x$ad[, last52, i][on]
  do.call(rbind, lapply(0:1, function(k) {
    v <- sort(cut[ad == k]); if (!length(v)) return(NULL)
    group <- floor(5 * (seq_along(v) - 1) / length(v)) + 1
    data.frame(item = i, ad = k, cut = as.vector(tapply(v, group, mean)), chance = as.vector(table(group)) / length(cut))
  }))
}))

# Starting volumes: scaled so that the current plan reproduces each item's average week over the last 52 weeks.
coef <- as.matrix(read.csv(file.path("shared", "share_estimates.csv"))[, -1])
ce <- read.csv(file.path("shared", "category_estimates.csv")); ce <- setNames(ce$value, ce$name)
target <- inputs$cartons_last_52 * inputs$ounces
terms_for <- function(base) plan_terms(inputs, depths, coef, ce[["growth"]], ce[["pull_forward"]], base)
inputs$base_cartons <- calibrate_base(target, target, terms_for) / inputs$ounces
write.csv(inputs, file.path("shared", "plan_inputs.csv"), row.names = FALSE)
write.csv(depths, file.path("shared", "promotion_depths.csv"), row.names = FALSE)

# Check: the averages are matched by construction, but the split between regular and promotion weeks is not.
t0 <- terms_for(inputs$base_cartons * inputs$ounces); e <- evaluate_plan(t0$current, t0)
part <- function(i, on) mean(x$cartons[, last52, i][which(x$promo[, last52, i] == on)])
split_check <- data.frame(item = 1:N_ITEMS, name = inputs$name,
  regular_week_actual = each(function(i) part(i, 0)), regular_week_model = (e$cartons - e$promo_cartons) / (1 - t0$rate),
  promotion_week_actual = each(function(i) part(i, 1)), promotion_week_model = e$promo_cartons / t0$rate)
write.csv(split_check, file.path("data", "processed", "volume_split_check.csv"), row.names = FALSE)
print(split_check, digits = 3)
cat("model week per store: sales", sum(e$sales), "profit", sum(e$profit), "ounces", sum(e$ounces), "\n")
avg <- function(v) sum(each(function(i) mean(v[, last52, i], na.rm = TRUE)))
cat("actual week per store, last 52 weeks: sales", avg(x$cartons * x$price), "profit", avg(x$cartons * (x$price - x$cost)), "\n")
