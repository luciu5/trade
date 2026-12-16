# Six interior first-order conditions with one constant physical cost per plant.
# The second product has log-linear demand with the same local derivative
# as the corresponding linear market.
cournot_benchmark <- function(mixed = FALSE) {
  p <- c(6, 7)
  cost <- c(1.23456789012, 2.123456789, 3.234567891)
  r <- matrix(c(1, .9, .8, .85, .95, 1), 3, 2)
  slope <- c(-1, -1.5)
  q <- sweep(sweep(cost / r, 2, p, "-"), 2, slope, "/")
  margin <- 1 - cost / sweep(r, 2, p, "*")
  args <- list(prices = p, quantities = q, margins = margin,
               owner = c("A", "B", "C"), cost = rep("constant", 3),
               tariffPre = 1 - r, demand = c("linear", if (mixed) "log" else "linear"))
  if (mixed) slope[2] <- slope[2] * sum(q[, 2]) / p[2]
  list(args = args, cost = cost, slope = slope)
}

test_that("three plants recover costs and two distinct inverse demands internally", {
  for (mixed in c(FALSE, TRUE)) {
    x <- cournot_benchmark(mixed)
    x$args$margins[2, 1] <- NA_real_
    fit <- do.call(cournot_tariff, x$args)
    expect_equal(unname(fit@quantityPre), x$args$quantities, tolerance = 1e-7)
    expect_equal(unname(fit@slopes), x$slope, tolerance = 1e-8)
    expect_equal(unname(calcMC(fit)), x$cost, tolerance = 1e-10)
    expect_equal(unname(antitrust::calcVC(fit)), rowSums(x$args$quantities) * x$cost,
                 tolerance = 1e-9)
  }
  x <- cournot_benchmark()
  x$args$tariffPost <- matrix(c(.05, .25, .1, 0, .05, .2), 3)
  fit <- do.call(cournot_tariff, x$args)
  intercept <- x$args$prices - x$slope * colSums(x$args$quantities)
  effective <- x$cost / (1 - x$args$tariffPost)
  post <- (intercept + colSums(effective)) / 4
  expect_equal(unname(fit@pricePost), post, tolerance = 1e-6)
  expect_equal(unname(fit@quantityPost), sweep(sweep(effective, 2, post, "-"),
                                              2, x$slope, "/"), tolerance = 1e-6)
})

test_that("Cournot controls are honored and failed optimizations cannot return a fit", {
  args <- cournot_benchmark()$args
  args$control.equ <- list(maxit = 250L, tol = 1e-8)
  expect_identical(do.call(cournot_tariff, args)@control.equ, args$control.equ)
  args$margins[1, 1] <- args$margins[1, 1] * .9
  args$control.slopes <- list(maxit = 0L)
  expect_error(do.call(cournot_tariff, args), "Cournot calibration failed .*code 1")
  expect_equal(.cournot_controls(list(reltol = 1e-9), 1)$factr, 1e-9 / .Machine$double.eps)
  expect_equal(.cournot_controls(list(reltol = 1e-9, factr = 42), 1)$factr, 42)
})

test_that("linear costs retain fitted precision after serialization", {
  k <- .420000123456
  mc <- .cournot_cost_function(k, TRUE)
  vc <- .cournot_cost_function(k, TRUE, TRUE)
  expect_equal(unserialize(serialize(mc, NULL))(c(1, NA, 2)), 3 / k, tolerance = 1e-14)
  expect_equal(vc(c(1, NA, 2)), 9 / (2 * k), tolerance = 1e-14)
})

test_that("single owners and fractional ownership survive conversion", {
  expect_equal(unname(.owner_to_matrix(c("A", "A"), 2, "bad")), matrix(1, 2, 2))
  expect_equal(unname(.owner_to_matrix(7, 1, "bad")), matrix(1))
  x <- matrix(c(1, .4, .3, 1), 2)
  expect_identical(.owner_to_matrix(x, 2, "bad"), x)
  expect_error(.owner_to_matrix(c("A", NA), 2, "bad"), "bad")
})

test_that("quota paths share validation and preserve missing and unlimited quotas", {
  b <- antitrust::beer
  args <- list(demand = "logit", prices = b$prices, quantities = 100 * b$shares,
               margins = b$margins, owner = b$ownerPre)
  fit <- do.call(calibrate, c(args, list(conduct = "bertrand", policy = "quota")))
  for (bad in list(-1, -Inf, NaN, "1")) {
    invalid <- rep(bad, nrow(b))
    expect_error(do.call(bertrand_quota, c(args, list(quotaPre = invalid))), "quotaPre")
    expect_error(simulate(fit, quotaPost = invalid), "quotaPost")
  }
  expect_error(simulate(fit, quotaPost = matrix(1, nrow(b))), "quota")
  expect_identical(.quota_capacity(c(Inf, 0, .5), c(0, 0, 4)), c(Inf, 0, 2))
  expect_equal(.normalize_quota(c(NA, 0, Inf), 3, "quota"), c(Inf, 0, Inf))
  model <- fit@model
  model@quotaPost[1] <- -1
  expect_error(suppressWarnings(validObject(model)), "non-negative")
})
