test_that("tariff price indices use buyer prices and the selected quantity basket", {
  b <- antitrust::beer
  fit <- with(b, antitrust::calibrate("logit", "bertrand", prices = prices,
    shares = shares, margins = margins, ownerPre = ownerPre,
    labels = product, insideSize = 100))
  policy <- as_trade_fit(fit, tariffPre = 0, cost_basis = "effective",
                         margin_basis = "net_revenue")
  result <- simulate(policy, tariffPost = c(0, 0, 0, 0, .2, .2))
  p <- tariff_accounts(result)
  expect_equal(unname(antitrust::calcPriceDelta(result)), p$price / b$prices - 1)
  expect_equal(unname(calcPriceDelta(result, levels = TRUE)), p$price - b$prices)
  expect_equal(calcPriceDelta(result, market = TRUE),
    sum(p$q * p$price) / sum(p$q * b$prices) - 1)
  expect_equal(calcPriceDelta(result, market = TRUE, index = "laspeyres"),
    sum(b$shares * p$price) / sum(b$shares * b$prices) - 1)
  expect_true(is.na(calcPriceDelta(result, party = TRUE)))
  expect_equal(tariff_welfare(result)$importing_government_revenue_delta,
    .2 * sum(p$price[5:6] * p$q[5:6]))
})

test_that("tariffs on fringe firms affect the core even with unchanged core tariffs", {
  game <- coordination::core_fringe(
    prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
    margins = c(.40, .38, .35, .25), ownerPre = c("A", "B", "C", "D"),
    corePre = c("A", "B"), conduct = "bertrand", insideSize = 1000)
  fit <- as_trade_fit(game, tariffPre = 0, cost_basis = "effective",
                      margin_basis = "net_revenue")
  result <- simulate(fit, tariffPost = c(0, 0, .2, .2))
  expect_true(all(calcPriceDelta(result)[1:2] > 0))
  expect_equal(tariff_accounts(result)$government_revenue[1:2], c(0, 0))
})
