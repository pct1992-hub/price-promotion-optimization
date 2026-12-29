# Build the cleaned file that both model versions read.
# Author: Peter Thompson
# Run from the project folder after r/01_export_data.R: Rscript r/03_clean_data.R
# One row per store, item, and week, in cartons and dollars. The rules are in docs/model_spec.md.

yx <- read.csv(file.path("data", "raw", "yx.csv"))
items <- data.frame(
  item = 1:11,
  name = c("Tropicana Premium 64 oz", "Tropicana Premium 96 oz", "Florida's Natural 64 oz",
           "Tropicana 64 oz", "Minute Maid 64 oz", "Minute Maid 96 oz", "Citrus Hill 64 oz",
           "Tree Fresh 64 oz", "Florida Gold 64 oz", "Dominick's 64 oz", "Dominick's 128 oz"),
  ounces = c(64, 96, 64, 64, 64, 96, 64, 64, 64, 64, 128))
WINDOW <- 8          # weeks used on each side to find the regular price
AD_CUTOFF <- 0.5     # share of the item's flavors in the weekly ad that counts as advertised

d <- data.frame(store = yx$store, week = yx$week, item = yx$brand)
oz <- items$ounces[d$item]
d$cartons <- exp(yx$logmove) / oz
d$price <- as.matrix(yx[, paste0("price", 1:11)])[cbind(seq_len(nrow(yx)), yx$brand)] * oz
d$cost <- d$price * (1 - yx$profit / 100)
d$ad <- as.integer(yx$feat >= AD_CUTOFF)
d <- d[order(d$item, d$store, d$week), ]

# Regular price: the lower of the highest price in the last 8 weeks and in the next 8 weeks,
# counting this week in both. In the first and last 7 weeks, only the full side is used.
first <- min(d$week); last <- max(d$week)
one_series <- function(week, price) {
  p <- rep(-Inf, last - first + 1); p[week - first + 1] <- price
  n <- length(p); out <- numeric(length(week))
  for (k in seq_along(week)) {
    t <- week[k] - first + 1
    back <- max(p[max(1, t - WINDOW + 1):t]); ahead <- max(p[t:min(n, t + WINDOW - 1)])
    out[k] <- if (t < WINDOW) ahead else if (t > n - WINDOW + 1) back else min(back, ahead)
  }
  out
}
key <- interaction(d$store, d$item, drop = TRUE)
d$regular <- unsplit(lapply(split(d, key), function(x) one_series(x$week, x$price)), key)
d$cut <- 1 - d$price / d$regular
d$promo <- as.integer(d$cut >= 0.10 - 5e-4)

dir.create(file.path("data", "clean"), recursive = TRUE, showWarnings = FALSE)
dir.create("shared", showWarnings = FALSE)
write.csv(d, file.path("data", "clean", "orange_juice_clean.csv"), row.names = FALSE)
write.csv(items, file.path("shared", "items.csv"), row.names = FALSE)
cat("rows", nrow(d), "| promotion rows", sum(d$promo), "| advertised rows", sum(d$ad), "\n")
