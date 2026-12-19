test_that("subsidies and tariff revenue reconcile even when products exit", {
  price <- c(2, 4, NA)
  cost <- c(1, 2, NA)
  tau <- c(-.1, .25, .5)
  q <- c(10, 12, 0)
  x <- .tariff_product_accounts(price, q, tau, cost)
  expect_equal(x$government_revenue, c(-2, 12, 0))
  expect_equal(x$producer_profit, c(12, 12, 0))
  expect_equal(.tariff_physical_cost(.tariff_effective_cost(cost, tau), tau), cost)
  expect_true(is.na(x$net_margin[3]))
})

test_that("Cournot reports the actual plant and product for every account", {
  args <- cournot_benchmark()$args
  args$tariffPre <- matrix(0, 3, 2)
  args$tariffPost <- matrix(c(.1, 0, 0, 0, .2, 0), 3)
  # Construct a consistent untaxed baseline before applying selective duties.
  args$quantities <- sweep(sweep(-cournot_benchmark()$cost / matrix(1, 3, 2),
                                  2, args$prices, "+"), 2, c(1, 1.5), "/")
  args$margins <- 1 - outer(cournot_benchmark()$cost, 1 / args$prices)
  result <- do.call(cournot_tariff, args)
  capture.output(detail <- summary(result, levels = TRUE))
  expect_equal(as.character(detail$plant), rep(result@labels[[1]], 2))
  expect_equal(as.character(detail$product), rep(result@labels[[2]], each = 3))
  expect_equal(detail$quantityPost, as.vector(result@quantityPost))
  expect_equal(detail$tariffPost, 100 * as.vector(args$tariffPost))
  expect_equal(detail$priceDelta, rep(unname(result@pricePost - result@pricePre), each = 3))
  printed <- capture.output(market <- summary(result, market = TRUE))
  expect_true(any(grepl("Total producer profit change", printed)))
  expect_true(any(grepl("positive tariff in either period", printed)))
  expect_equal(nrow(market), 1L)
  expect_equal(market[["Consumer Harm ($)"]], sum(CV(result)))
  expect_true(is.na(market[["Domestic Firm Benefit ($)"]]))
  expect_true(is.na(market[["Foreign Firm Harm ($)"]]))
  gross <- sweep(result@quantityPost, 2, result@pricePost, "*")
  gov <- sum(args$tariffPost * gross)
  expect_equal(market[["Gov't Revenue ($)"]], gov)
  delta <- sum(calcProducerSurplus(result, FALSE) - calcProducerSurplus(result, TRUE))
  expect_equal(market[["Net Total Harm ($)"]], market[["Consumer Harm ($)"]] - delta - gov)

  # The only scheduled duty now falls on an unavailable plant-product pair.
  args$tariffPost[2, 2] <- 0
  args$productsPost <- matrix(TRUE, 3, 2)
  args$productsPost[1, 1] <- FALSE
  removed <- do.call(cournot_tariff, args)
  printed <- capture.output(detail <- summary(removed, levels = TRUE))
  expect_true(any(grepl("tariff schedule", printed)))
  expect_equal(as.character(detail$isForeign[1]), "*")
  expect_equal(detail$quantityPost[1], 0)
  printed <- capture.output(market <- summary(removed, market = TRUE))
  expect_true(any(grepl("when the plant offers the product", printed)))
  expect_equal(market[["Foreign Firm Harm ($)"]], 0)
  expect_equal(market[["Gov't Revenue ($)"]], 0)
  expect_equal(market[["Domestic Firm Benefit ($)"]],
               sum(calcProducerSurplus(removed, FALSE) - calcProducerSurplus(removed, TRUE)))
})

test_that("nonlinear plant costs enter welfare as total variable cost", {
  args <- cournot_benchmark()$args
  args$cost <- rep("linear", 3)
  args$tariffPost <- matrix(c(.05, .25, .1, 0, .05, .2), 3)
  fit <- do.call(cournot_tariff, args)
  for (pre in c(TRUE, FALSE)) {
    tau <- if (pre) fit@tariffPre else fit@tariffPost
    q <- if (pre) fit@quantityPre else fit@quantityPost
    price <- if (pre) fit@pricePre else fit@pricePost
    gross <- sweep(q, 2, price, "*")
    variable_cost <- rowSums(q) * calcMC(fit, pre) / 2
    expect_equal(unname(calcProducerSurplus(fit, pre) + rowSums(tau * gross)),
                 unname(rowSums(gross) - variable_cost))
  }
})

test_that("unlimited quota summaries retain columns and handle empty groups", {
  b <- antitrust::beer
  model <- bertrand_quota("logit", b$prices, 100 * b$shares, b$margins, owner = b$ownerPre)
  old <- options("width", "scipen")
  capture.output(detail <- summary(model, parameters = TRUE))
  capture.output(market <- summary(model, market = TRUE))
  expect_identical(options("width", "scipen"), old)
  expect_named(detail, c("isForeign", "pricePre", "pricePost", "priceDelta", "sharesPre",
                         "sharesPost", "outputDelta", "quotaPre", "quotaPost"))
  expect_true(all(is.infinite(detail$quotaPre)))
  expect_true(is.na(market[["Foreign Firm Price Change (%)"]]))
  expect_equal(market[["Foreign Firm Harm ($)"]], 0)
  expect_equal(market[["Gov't Revenue ($)"]], 0)
  expect_equal(market[["Net Harm ($)"]], 0, tolerance = 1e-8)
})

test_that("an exit does not erase the remaining quota firms' profit", {
  b <- antitrust::beer
  fit <- calibrate("logit", "bertrand", policy = "quota", prices = b$prices,
                   quantities = 100 * b$shares, margins = b$margins, owner = b$ownerPre)
  active <- seq_len(nrow(b)) < nrow(b)
  result <- simulate(fit, subset = active)
  post <- (result@pricePost - result@mcPost) * calcQuantities(result, FALSE)
  delta <- sum(post[active]) - sum(calcProducerSurplus(result, TRUE))
  capture.output(market <- summary(result, market = TRUE))
  expect_equal(market[["Domestic Firm Benefit ($)"]], delta)
  expect_equal(market[["Net Harm ($)"]], CV(result) - delta)
})

test_that("quota welfare groups include finite ceilings from either period", {
  b <- antitrust::beer
  # Only the last two products are constrained. Loose ceilings change the
  # reporting groups while preserving that same nontrivial equilibrium.
  scenarios <- list(
    mixed = list(pre = rep(Inf, 6), post = c(rep(Inf, 4), .8, .8), covered = 5:6),
    all = list(pre = rep(Inf, 6), post = c(rep(2, 4), .8, .8), covered = 1:6),
    changed = list(pre = c(2, rep(Inf, 5)), post = c(rep(Inf, 4), .8, .8),
                   covered = c(1, 5, 6))
  )
  for (case in scenarios) {
    x <- bertrand_quota("logit", b$prices, 100 * b$shares, b$margins,
                        owner = b$ownerPre, quotaPre = case$pre, quotaPost = case$post)
    printed <- capture.output(detail <- summary(x))
    report <- capture.output(market <- summary(x, market = TRUE))
    expect_true(any(grepl("finite quota in either period", printed)))
    expect_true(any(grepl("proxy for origin", report)))
    covered <- seq_len(nrow(b)) %in% case$covered
    expect_identical(as.character(detail$isForeign) == "*", covered)
    delta <- calcProducerSurplus(x, FALSE) - calcProducerSurplus(x, TRUE)
    expect_gt(abs(sum(delta[covered])), 1e-6)
    expect_equal(market[["Domestic Firm Benefit ($)"]], sum(delta[!covered]))
    expect_equal(market[["Foreign Firm Harm ($)"]], -sum(delta[covered]))
    expect_equal(market[["Gov't Revenue ($)"]], 0)
    expect_true(is.finite(market[["Net Harm ($)"]]))
    expect_equal(market[["Net Harm ($)"]], CV(x) - sum(delta))
    if (all(covered)) {
      expect_true(is.na(market[["Domestic Firm Price Change (%)"]]))
      expect_equal(market[["Domestic Firm Benefit ($)"]], 0)
    }
  }
})

test_that("quota market price changes use post-policy quantities and the requested units", {
  b <- antitrust::beer
  x <- bertrand_quota("logit", b$prices, 100 * b$shares, b$margins, owner = b$ownerPre,
                      quotaPost = c(rep(Inf, 4), .8, .8))
  q <- calcQuantities(x, FALSE)
  expect_equal(unname(q[5:6]), 80 * b$shares[5:6], tolerance = 1e-6)
  before <- sum(q * x@pricePre)
  after <- sum(q * x@pricePost)
  expect_gt(after, before)
  capture.output(pct <- summary(x, market = TRUE))
  capture.output(unit <- summary(x, market = TRUE, levels = TRUE))
  capture.output(rev <- summary(x, market = TRUE, revenue = TRUE))
  expect_equal(pct[["Industry Price Change (%)"]], 100 * (after / before - 1))
  expect_equal(rev[["Industry Price Change (%)"]], pct[["Industry Price Change (%)"]])
  expect_equal(unit[["Industry Price Change ($/unit)"]], (after - before) / sum(q))
  for (group in c("Domestic", "Foreign")) {
    i <- if (group == "Domestic") 1:4 else 5:6
    expect_equal(unit[[paste(group, "Firm Price Change ($/unit)")]],
                 weighted.mean(x@pricePost[i] - x@pricePre[i], q[i]))
    change <- 100 * (x@pricePost[i] / x@pricePre[i] - 1)
    column <- paste(group, "Firm Price Change (%)")
    expect_equal(pct[[column]], weighted.mean(change, q[i]))
    expect_equal(rev[[column]], weighted.mean(change, q[i] * x@pricePost[i]))
  }
})

test_that("the tariff marker reflects positive exposure, including a removed duty", {
  b <- antitrust::beer
  x <- bertrand_tariff("logit", b$prices, 100 * b$shares, b$margins, owner = b$ownerPre,
                       tariffPre = c(.1, rep(0, 5)), tariffPost = c(0, -.1, 0, 0, .1, 0))
  receipts <- compare(x, market = FALSE, outcomes = "government_revenue")
  expect_lt(receipts$post[2], 0)
  expect_equal(receipts$post, as.numeric(x@tariffPost * x@pricePost * calcQuantities(x, FALSE)))
  printed <- capture.output(detail <- summary(x))
  expect_identical(as.character(detail$isForeign), c("*", " ", " ", " ", "*", " "))
  expect_true(any(grepl("positive tariff in either period", printed)))
  expect_true(any(grepl("proxy for origin", printed)))
})

test_that("product summaries distinguish revenue levels, quantities and shares", {
  b <- antitrust::beer
  models <- list(
    bertrand_tariff("logit", b$prices, 100 * b$shares, b$margins,
                    owner = b$ownerPre, tariffPost = c(rep(0, 4), .2, .2)),
    bertrand_quota("logit", b$prices, 100 * b$shares, b$margins,
                   owner = b$ownerPre, quotaPost = c(rep(Inf, 4), .8, .8))
  )
  for (model in models) {
    capture.output(sales <- summary(model, levels = TRUE, revenue = TRUE))
    capture.output(units <- summary(model, levels = TRUE))
    capture.output(shares <- summary(model, revenue = TRUE))
    expect_identical(names(sales)[5:6], c("revenuePre", "revenuePost"))
    expect_identical(names(units)[5:6], c("quantityPre", "quantityPost"))
    expect_identical(names(shares)[5:6], c("sharesPre", "sharesPost"))
    expect_equal(sales$revenuePre, units$pricePre * units$quantityPre)
    expect_equal(sales$revenuePost, units$pricePost * units$quantityPost)
    expect_equal(sales$outputDelta, sales$revenuePost - sales$revenuePre)
  }
})
