test_that("quality alone re-solves demand and persists through a tariff reversal", {
  base <- antitrust::specify("logit", "bertrand", prices = c(2, 2.2, 2.5),
    ownerPre = LETTERS[1:3], parameters = list(alpha = -1, meanval = c(1, .8, .7)),
    insideSize = 100)
  fit <- as_trade_fit(base)
  quality <- counterfactual(quality = c(Prod1 = .2))
  shock <- simulate(fit, quality)
  expected <- antitrust::simulate(base, quality)
  expect_equal(as.numeric(calcPrices(shock, FALSE)), as.numeric(calcPrices(expected, FALSE)))
  expect_gt(calcPrices(shock, FALSE)[1], 2)
  # A quality gain changes the choice set even for unchanged prices.
  v <- c(1, .8, .7)
  before <- 1 + sum(exp(v - c(2, 2.2, 2.5)))
  after <- 1 + sum(exp(v + c(log1p(.2), 0, 0) - calcPrices(shock, FALSE)))
  size <- 100 * before / (before - 1)
  expect_equal(as.numeric(CV(shock)), -size * log(after / before), tolerance = 1e-6)
  path <- simulate(fit, add_step(quality, tariff = c(.1, 0, 0)))
  resumed <- simulate(path, counterfactual(tariff = rep(0, 3)))
  expect_equal(calcPrices(final_result(resumed), FALSE), calcPrices(shock, FALSE),
               tolerance = 1e-6)
  expect_error(simulate(fit, add_step(counterfactual(exit = "Prod1"), quality)),
               "not active")
  expect_error(simulate(fit, counterfactual(quality = c(unknown = .1))), "unknown")
})
