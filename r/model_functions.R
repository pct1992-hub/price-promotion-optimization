# Demand model functions, used by the R scripts and the Shiny app.
# Author: Peter Thompson
# Every formula here is written out in docs/model_spec.md. python/model_functions.py mirrors this file.

N_ITEMS <- 11
FIRST_WEEK <- 40; LAST_WEEK <- 160; TEST_START <- 135   # the last 26 weeks are held out for testing

# ---- Load the cleaned file as store x week x item blocks ----
load_cubes <- function(path = file.path("data", "clean", "orange_juice_clean.csv"),
                       items = read.csv(file.path("shared", "items.csv"))) {
  d <- read.csv(path)
  stores <- sort(unique(d$store)); weeks <- FIRST_WEEK:LAST_WEEK
  at <- cbind(match(d$store, stores), d$week - FIRST_WEEK + 1, d$item)
  cube <- function(v) { a <- array(NA_real_, c(length(stores), length(weeks), N_ITEMS)); a[at] <- v; a }
  x <- list(items = items, stores = stores, weeks = weeks,
            cartons = cube(d$cartons), price = cube(d$price), regular = cube(d$regular),
            cost = cube(d$cost), ad = cube(d$ad), promo = cube(d$promo))
  x$log_regular <- log(x$regular)
  x$log_cut <- log(x$price) - log(x$regular)               # zero in a regular week, negative on a cut
  x$ounces <- sweep(x$cartons, 3, items$ounces, "*")
  x$total <- apply(x$ounces, c(1, 2), sum)                 # category ounces per store-week
  w <- matrix(weeks, length(stores), length(weeks), byrow = TRUE)
  x$sin <- sin(2 * pi * w / (365.25 / 7)); x$cos <- cos(2 * pi * w / (365.25 / 7))
  x
}

# ---- Regular price for the test, using only prices known at the time ----
# Training weeks look ahead no further than the last training week. Test weeks use past prices only.
as_known_then <- function(x, last_train = TEST_START - 1, window = 8) {
  p <- x$price; p[is.na(p)] <- -Inf; n <- length(x$weeks); end <- last_train - FIRST_WEEK + 1
  for (k in 1:n) {
    back <- apply(p[, max(1, k - window + 1):k, , drop = FALSE], c(1, 3), max)
    out <- back
    if (k <= end - window + 1) {
      ahead <- apply(p[, k:(k + window - 1), , drop = FALSE], c(1, 3), max)
      out <- if (k < window) ahead else pmin(back, ahead)
    }
    x$regular[, k, ] <- ifelse(is.na(x$price[, k, ]), NA, out)
  }
  x$log_regular <- log(x$regular); x$log_cut <- log(x$price) - log(x$regular)
  x$promo[] <- as.integer(1 - x$price / x$regular >= 0.10 - 5e-4)
  x
}

# Weighted deviation from each store's average. rows: store index of each row.
within_store <- function(v, rows, w) {
  v <- as.matrix(v)
  top <- rowsum(v * w, rows); bottom <- drop(rowsum(w, rows))
  v - (top / bottom)[match(rows, as.integer(rownames(top))), , drop = FALSE]
}

# ---- Stage 1: which item shoppers buy ----
# log(share of ounces) = store-item level + regular price + price cut + ad + season,
# measured against the average item in the same store and week.
fit_shares <- function(x, use, weight = matrix(1, nrow(x$total), ncol(x$total))) {
  keep <- which(use & !is.na(x$total) & weight > 0)
  rows <- row(x$total)[keep]; w <- weight[keep]
  log_share <- sapply(1:N_ITEMS, function(i) log(x$ounces[, , i] / x$total)[keep])
  y <- within_store(log_share - rowMeans(log_share), rows, w)
  X <- lapply(1:N_ITEMS, function(i) {
    m <- cbind(regular = x$log_regular[, , i][keep], cut = x$log_cut[, , i][keep], ad = x$ad[, , i][keep])
    if (i < N_ITEMS) m <- cbind(m, sin = x$sin[keep], cos = x$cos[keep])   # season is relative to item 11
    within_store(m, rows, w)
  })
  size <- sapply(X, ncol); end <- cumsum(size); start <- end - size + 1
  A <- matrix(0, sum(size), sum(size)); b <- numeric(sum(size))
  for (i in 1:N_ITEMS) {
    b[start[i]:end[i]] <- crossprod(X[[i]] * w, y[, i])
    for (j in 1:N_ITEMS)
      A[start[i]:end[i], start[j]:end[j]] <- ((i == j) - 1 / N_ITEMS) * crossprod(X[[i]] * w, X[[j]])
  }
  est <- solve(A, b)
  coef <- t(sapply(1:N_ITEMS, function(i) { v <- est[start[i]:end[i]]; if (i == N_ITEMS) c(v, 0, 0) else v }))
  dimnames(coef) <- list(NULL, c("regular", "cut", "ad", "sin", "cos"))
  pull <- share_pull(x, coef)
  level <- matrix(NA_real_, nrow(x$total), N_ITEMS)          # store-item levels, centered within store
  gap <- log_share - rowMeans(log_share) - (sapply(1:N_ITEMS, function(i) pull[, , i][keep]) -
                                              rowMeans(sapply(1:N_ITEMS, function(i) pull[, , i][keep])))
  lv <- rowsum(gap * w, rows) / drop(rowsum(w, rows))
  level[as.integer(rownames(lv)), ] <- lv
  list(coef = coef, level = level)
}

# The part of each item's appeal that comes from price, ads, and season.
share_pull <- function(x, coef) {
  p <- x$log_regular
  for (i in 1:N_ITEMS)
    p[, , i] <- coef[i, "regular"] * x$log_regular[, , i] + coef[i, "cut"] * x$log_cut[, , i] +
      coef[i, "ad"] * x$ad[, , i] + coef[i, "sin"] * x$sin + coef[i, "cos"] * x$cos
  p
}

# Category appeal: the log of the summed appeal of all 11 items.
category_appeal <- function(x, stage1) {
  appeal <- exp(sweep(share_pull(x, stage1$coef), c(1, 3), stage1$level, "+"))
  total <- apply(appeal, c(1, 2), sum)
  list(items = appeal, total = total, log_total = log(total))
}
last_week <- function(m) cbind(NA, m[, -ncol(m)])

# ---- Stage 2: how much juice the store sells in total ----
# log(category ounces) = store level + growth x appeal this week - pull_forward x appeal last week + season
fit_category <- function(x, stage1, use, weight = matrix(1, nrow(x$total), ncol(x$total)), se = FALSE) {
  a <- category_appeal(x, stage1); before <- last_week(a$log_total)
  keep <- which(use & !is.na(x$total) & !is.na(a$log_total) & !is.na(before) & weight > 0)
  rows <- row(x$total)[keep]; w <- weight[keep]
  X <- cbind(growth = a$log_total[keep], pull = before[keep], sin = x$sin[keep], cos = x$cos[keep])
  y <- log(x$total)[keep]
  Xd <- within_store(X, rows, w); yd <- drop(within_store(y, rows, w))
  est <- drop(solve(crossprod(Xd * w, Xd), crossprod(Xd * w, yd)))
  if (est["pull"] > 0) {                                     # promotions can't add sales to the week after
    est[c("growth", "sin", "cos")] <- drop(solve(crossprod(Xd[, -2] * w, Xd[, -2]), crossprod(Xd[, -2] * w, yd)))
    est["pull"] <- 0
  }
  gap <- y - drop(X %*% est)
  level <- rep(NA_real_, nrow(x$total)); lv <- rowsum(gap * w, rows) / drop(rowsum(w, rows))
  level[as.integer(rownames(lv))] <- lv
  resid <- gap - level[rows]
  out <- list(growth = est[["growth"]], pull_forward = -est[["pull"]], sin = est[["sin"]], cos = est[["cos"]],
              level = level, smear = sum(w * exp(resid)) / sum(w))
  if (se) {                                                  # standard errors that allow for shared weekly shocks
    s <- rowsum(Xd * resid * w, col(x$total)[keep]); inv <- solve(crossprod(Xd * w, Xd))
    out$se <- setNames(sqrt(diag(inv %*% crossprod(s) %*% inv)), names(est))
  }
  out
}

# Predicted cartons for every store, week, and item.
predict_cartons <- function(x, stage1, stage2) {
  a <- category_appeal(x, stage1)
  ounces <- exp(stage2$level + stage2$growth * a$log_total - stage2$pull_forward * last_week(a$log_total) +
                  stage2$sin * x$sin + stage2$cos * x$cos) * stage2$smear
  out <- a$items
  for (i in 1:N_ITEMS) out[, , i] <- ounces * a$items[, , i] / a$total / x$items$ounces[i]
  out
}

# ---- Starting point: a separate log-log regression for each item ----
# log(cartons) = store level + own regular price + own cut + own ad + prices of the other 10 items + season
fit_loglog <- function(x, use) {
  lapply(1:N_ITEMS, function(i) {
    others <- setdiff(1:N_ITEMS, i)
    keep <- which(use & !is.na(x$total)); rows <- row(x$total)[keep]; w <- rep(1, length(keep))
    X <- cbind(x$log_regular[, , i][keep], x$log_cut[, , i][keep], x$ad[, , i][keep],
               sapply(others, function(j) log(x$price[, , j])[keep]), x$sin[keep], x$cos[keep])
    colnames(X) <- c("regular", "cut", "ad", paste0("price", others), "sin", "cos")
    y <- log(x$cartons[, , i])[keep]
    Xd <- within_store(X, rows, w); yd <- drop(within_store(y, rows, w))
    inv <- solve(crossprod(Xd)); est <- drop(inv %*% crossprod(Xd, yd)); names(est) <- colnames(X)
    gap <- y - drop(X %*% est); lv <- rowsum(gap, rows) / drop(rowsum(w, rows))
    level <- rep(NA_real_, nrow(x$total)); level[as.integer(rownames(lv))] <- lv
    resid <- gap - level[rows]; s <- rowsum(Xd * resid, col(x$total)[keep])
    se <- sqrt(diag(inv %*% crossprod(s) %*% inv)); names(se) <- colnames(X)
    list(est = est, se = se, level = level, smear = mean(exp(resid)), others = others)
  })
}
predict_loglog <- function(x, fits) {
  out <- x$cartons; out[] <- NA
  for (i in 1:N_ITEMS) {
    f <- fits[[i]]
    z <- f$level + f$est["regular"] * x$log_regular[, , i] + f$est["cut"] * x$log_cut[, , i] + f$est["ad"] * x$ad[, , i] +
      f$est["sin"] * x$sin + f$est["cos"] * x$cos
    for (j in f$others) z <- z + f$est[paste0("price", j)] * log(x$price[, , j])
    out[, , i] <- exp(z) * f$smear
  }
  out
}
