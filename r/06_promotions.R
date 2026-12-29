# Split each promotion's extra volume, work out its category profit, and rank promotions.
# Author: Peter Thompson
# Run from the project folder after r/05_plan_inputs.R: Rscript r/06_promotions.R
# Every promotion is scored the same way: one item on promotion for one week, at today's prices and costs,
# with every other item at its regular price. Results are per store.

source(file.path("r", "model_functions.R")); source(file.path("r", "plan_functions.R"))
p <- load_plan_data(); inp <- p$inp; lb <- inp$ounces
terms <- lapply(c(0, .5, 1), function(f) { a <- default_assumptions(); a$supplier_share <- f; terms_from(p, a) })
score <- function(item, cut, ad) {
  r <- lapply(terms, function(t) one_promotion(item, cut, ad, t)); o <- r[[1]]
  data.frame(item, name = inp$name[item], cut, advertised = ad, lift = o$lift, extra_ounces = o$own_ounces, new_ounces = o$new,
             switched_ounces = o$from_others, pulled_forward_ounces = o$from_later,
             break_even_lift_0 = r[[1]]$break_even_lift, break_even_lift_50 = r[[2]]$break_even_lift, break_even_lift_100 = r[[3]]$break_even_lift,
             profit_0 = o$category_profit, profit_50 = r[[2]]$category_profit, profit_100 = r[[3]]$category_profit,
             break_even_supplier_share = -o$category_profit / (r[[3]]$category_profit - o$category_profit))   # share at which category profit is zero
}
save <- function(d, f) write.csv(d, file.path("data", "processed", f), row.names = FALSE)

# ---- Each item's typical promotion: its average cut over the last 52 weeks, with and without an ad ----
typical_cut <- as.vector(rowsum(p$depths$cut * p$depths$chance, p$depths$item))
typical <- do.call(rbind, lapply(1:11, function(i) rbind(score(i, typical_cut[i], 1), score(i, typical_cut[i], 0))))
save(typical, "promotion_typical.csv")

# ---- Every depth from 10% to the deepest cut seen for the item ----
grid <- do.call(rbind, lapply(1:11, function(i) do.call(rbind, lapply(seq(.10, .50, by = .05)[seq(.10, .50, by = .05) <= inp$deepest_cut[i] + 1e-9],
  function(d) rbind(score(i, d, 1), score(i, d, 0))))))
save(grid, "promotion_grid.csv")

# ---- Promotions that ran: weeks when at least half of the stores had the item on promotion ----
x <- load_cubes()
ran <- do.call(rbind, lapply(1:11, function(i) {
  share <- colMeans(x$promo[, , i], na.rm = TRUE); k <- which(share >= .5)
  if (!length(k)) return(NULL)
  do.call(rbind, lapply(k, function(w) { on <- which(x$promo[, w, i] == 1); ad <- as.integer(mean(x$ad[on, w, i]) >= .5)
    cbind(week = x$weeks[w], stores_share = share[w], score(i, mean((1 - x$price / x$regular)[on, w, i]), ad)) }))
}))
save(ran, "promotions.csv")

show <- typical; show$name <- substr(show$name, 1, 22)
num <- function(d) { k <- sapply(d, is.numeric); d[k] <- round(d[k], 2); d }
print(num(cbind(show[, c("name", "cut", "advertised", "lift")], cartons = show$extra_ounces / lb[show$item], new = show$new_ounces / show$extra_ounces, switched = show$switched_ounces / show$extra_ounces,
  later = show$pulled_forward_ounces / show$extra_ounces, show[, 10:15])))
cat("\nranked promotion types (grid):", nrow(grid), "| profitable at 0/50/100%:", colSums(grid[, c("profit_0", "profit_50", "profit_100")] > 0), "\n")
for (f in c("profit_0", "profit_50", "profit_100")) { o <- order(-grid[[f]]); cat("\nBest and worst,", f, "\n"); print(num(grid[c(head(o, 5), tail(o, 3)), c("name", "cut", "advertised", "lift", f)])) }
cat("\npromotion weeks that ran:", nrow(ran), "| share profitable at 0/50/100%:", round(colMeans(ran[, c("profit_0", "profit_50", "profit_100")] > 0), 2), "\n")
print(aggregate(cbind(profit_0, profit_50, profit_100, cut, advertised) ~ name, ran, mean), digits = 2); print(table(ran$name))
