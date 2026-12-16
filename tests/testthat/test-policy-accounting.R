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
  expect_equal(nrow(market), 1L)
  expect_equal(market[["Consumer Harm ($)"]], sum(CV(result)))
  expect_true(is.na(market[["Domestic Firm Benefit ($)"]]))
  expect_true(is.na(market[["Foreign Firm Harm ($)"]]))
  gross <- sweep(result@quantityPost, 2, result@pricePost, "*")
  gov <- sum(args$tariffPost * gross)
  expect_equal(market[["Gov't Revenue ($)"]], gov)
  delta <- sum(calcProducerSurplus(result, FALSE) - calcProducerSurplus(result, TRUE))
  expect_equal(market[["Net Total Harm ($)"]], market[["Consumer Harm ($)"]] - delta - gov)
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
