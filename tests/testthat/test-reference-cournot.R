test_that("tariffs and a reference portfolio merger agree jointly and in stages", {
  b <- antitrust::beer
  tau <- tariff_rate(.25) * (b$product %in% c("OTHER-LITE", "OTHER-REG"))
  owner <- c(BUD = "MILLER")
  for (scale in c(1, .8)) {
    fit <- with(b, antitrust::calibrate("logit", "cournot", prices = prices,
      shares = scale * shares, margins = margins, ownerPre = ownerPre,
      labels = product, insideSize = 100))
    d <- as_trade_fit(fit)
    solve_deal <- function(cf) {
      if (scale == 1) {
        expect_warning(result <- simulate(d, cf), "reference product")
      } else result <- simulate(d, cf)
      result
    }
    joint <- solve_deal(counterfactual(ownership = owner, tariff = tau))
    path <- solve_deal(add_step(counterfactual(ownership = owner), tariff = tau))
    staged <- antitrust::final_result(path)
    expect_equal(calcPrices(joint, FALSE), calcPrices(staged, FALSE), tolerance = 1e-6)
    for (x in list(joint, staged)) {
      check <- antitrust::checkEquilibrium(x)
      expect_true(any(check$check == "stationarity"))
      expect_false(any(check$status == "fail"))
    }
  }
})
