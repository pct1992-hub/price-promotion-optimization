# Fit the demand model, test it on the last 26 weeks, and save the estimates.
# Author: Peter Thompson
# Run from the project folder after r/03_clean_data.R: Rscript r/04_fit_demand.R

source(file.path("r", "model_functions.R"))
x <- load_cubes(); names_i <- x$items$name
dir.create("comparison", showWarnings = FALSE)
w <- col(x$total) + FIRST_WEEK - 1
train <- w < TEST_START; test <- w >= TEST_START

# ---- Accuracy measures ----
accuracy <- function(pred, use, label) {
  has <- use & !is.na(x$total) & !is.na(pred[, , 1])
  item <- t(sapply(1:N_ITEMS, function(i) {
    a <- x$cartons[, , i][has]; p <- pred[, , i][has]
    c(typical_error = sqrt(mean((log(a) - log(p))^2)), error_share = sum(abs(a - p)) / sum(a), bias = sum(p) / sum(a) - 1)
  }))
  oz <- Reduce(`+`, lapply(1:N_ITEMS, function(i) pred[, , i] * x$items$ounces[i]))
  a <- tapply(x$total[has], w[has], mean); p <- tapply(oz[has], w[has], mean)
  list(item = item, row = data.frame(model = label, log_error = mean(item[, 1]), error_share = mean(item[, 2]),
       category_week_error = mean(abs(p / a - 1)), category_slope = unname(coef(lm(a ~ p))[2])))
}

# ---- Baselines: the average of the last 13 training weeks, and the same week last year ----
recent <- last <- x$cartons
for (i in 1:N_ITEMS) {
  recent[, , i] <- rowMeans(x$cartons[, 83:95, i], na.rm = TRUE)
  last[, , i] <- cbind(matrix(NA, length(x$stores), 52), x$cartons[, 1:69, i])
}

z <- as_known_then(x)                       # regular prices as they would have been known during the test
stopifnot(max(abs(as_known_then(x, LAST_WEEK)$regular - x$regular), na.rm = TRUE) < 1e-9)   # same rule as the cleaned file
s1 <- fit_shares(z, train); s2 <- fit_category(z, s1, train)
results <- list(accuracy(recent, test, "Recent 13-Week Average"), accuracy(last, test, "Same Week Last Year"),
                accuracy(predict_loglog(z, fit_loglog(z, train)), test, "Separate Regression per Item"),
                accuracy(predict_cartons(z, s1, s2), test, "Two-Stage Share Model"))
table_test <- do.call(rbind, lapply(results, `[[`, "row"))
cat("== Test on weeks 135 to 160 ==\n"); print(table_test, digits = 3)
write.csv(table_test, file.path("data", "processed", "test_accuracy.csv"), row.names = FALSE)
test_item <- data.frame(item = 1:N_ITEMS, name = names_i, baseline = results[[1]]$item[, 2], model = results[[4]]$item[, 2], bias = results[[4]]$item[, 3])
print(test_item, digits = 2)
write.csv(test_item, file.path("data", "processed", "test_accuracy_by_item.csv"), row.names = FALSE)

# ---- Final fit on all weeks ----
all_weeks <- w > 0
f1 <- fit_shares(x, all_weeks); f2 <- fit_category(x, f1, all_weeks, se = TRUE)
cat("\n== Final estimates ==\n"); print(cbind(name = names_i, as.data.frame(round(f1$coef, 3))))
cat("growth", f2$growth, "| pull forward", f2$pull_forward, "| smear", f2$smear, "\n"); print(f2$se)
cat("share of new category volume borrowed from next week:", f2$pull_forward / f2$growth, "\n")
write.csv(data.frame(item = 1:N_ITEMS, f1$coef), file.path("shared", "share_estimates.csv"), row.names = FALSE)
write.csv(data.frame(name = c("growth", "pull_forward", "sin", "cos", "smear"),
                     value = c(f2$growth, f2$pull_forward, f2$sin, f2$cos, f2$smear)),
          file.path("shared", "category_estimates.csv"), row.names = FALSE)

# ---- The starting regression, kept for comparison and for its warning signs ----
g <- fit_loglog(x, all_weeks)
log_table <- do.call(rbind, lapply(1:N_ITEMS, function(i) data.frame(item = i, term = names(g[[i]]$est), estimate = g[[i]]$est, se = g[[i]]$se)))
write.csv(log_table, file.path("data", "processed", "loglog_estimates.csv"), row.names = FALSE)
cross <- log_table[grepl("price", log_table$term), ]
cat("\n== Separate regressions ==\ncompetitor effects:", nrow(cross), "| negative:", sum(cross$estimate < 0),
    "| clearly negative (t < -2):", sum(cross$estimate / cross$se < -2), "\n")
own <- sapply(g, function(f) f$est[1:3]); colnames(own) <- names_i; print(round(t(own), 2))

# ---- Check: does total juice volume respond to regular prices as it does to promotions? ----
# Category appeal is split into the part from regular prices and the part added by promotions, and each gets its own effect.
quiet <- x; quiet$log_cut <- x$log_cut * 0; quiet$ad <- x$ad * 0
from_regular <- category_appeal(quiet, f1)$log_total; from_promos <- category_appeal(x, f1)$log_total - from_regular
X <- cbind(c(from_regular), c(from_promos), c(last_week(from_regular)), c(last_week(from_promos)), c(x$sin), c(x$cos))
keep <- which(complete.cases(X) & !is.na(c(x$total))); rows <- row(x$total)[keep]; one <- rep(1, length(keep))
Xd <- within_store(X[keep, ], rows, one); yd <- drop(within_store(log(x$total)[keep], rows, one))
inv <- solve(crossprod(Xd)); est <- drop(inv %*% crossprod(Xd, yd))
V <- inv %*% crossprod(rowsum(Xd * (yd - drop(Xd %*% est)), col(x$total)[keep])) %*% inv
net <- rbind(c(1, 0, 1, 0, 0, 0), c(0, 1, 0, 1, 0, 0), c(1, -1, 1, -1, 0, 0))      # this week's effect plus last week's
check <- data.frame(source = c("Regular Prices", "Promotions", "Difference"), net_effect = drop(net %*% est), se = sqrt(diag(net %*% V %*% t(net))))
write.csv(check, file.path("data", "processed", "category_response_check.csv"), row.names = FALSE)
cat("\n== Net response of category volume, two weeks combined ==\n"); print(check, digits = 3)
