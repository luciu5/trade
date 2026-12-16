test_that("calibration and specification solve only one unchanged price stage", {
  solves <- logical()
  solver <- trade::calcPrices
  local_mocked_bindings(calcPrices = function(object, preMerger = TRUE, ...) {
    solves <<- c(solves, preMerger)
    solver(object, preMerger = preMerger, ...)
  }, .package = "trade")
  b <- antitrust::beer
  fit <- with(b, calibrate("logit", "bertrand", prices = prices,
    quantities = 100 * shares, margins = margins, owner = ownerPre))
  expect_identical(solves, TRUE)
  expect_identical(fit@model@pricePre, fit@model@pricePost)
  expect_identical(solver(fit), fit@model@pricePre)
  expect_identical(solver(fit), fit@model@pricePre)
  expect_identical(solves, TRUE)
  # Explicit solver options always go through the underlying price method.
  reads <- 0L
  reader <- .trade_baseline_reader(function(...) {
    reads <<- reads + 1L
    solver(...)
  }, "pricePre")
  expect_identical(reader(fit), fit@model@pricePre)
  expect_identical(reads, 0L)
  expect_equal(reader(fit, isMax = FALSE), fit@model@pricePre)
  expect_identical(reads, 1L)
  simulated <- simulate(fit, tariffPost = c(0, 0, 0, 0, .2, .2))
  expect_false(isTRUE(all.equal(simulated@pricePost, fit@model@pricePre)))
  expect_identical(tail(solves, 1), FALSE)
  solves <- logical()
  supplied <- specify("logit", "bertrand", prices = c(2, 2.2, 2.4),
    parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2)),
    owner = c("A", "B", "C"), insideSize = 100)
  expect_identical(solves, TRUE)
  expect_identical(supplied@model@pricePost, supplied@model@pricePre)
})

test_that("different plant costs, product availability and capacity prevent reuse", {
  model <- do.call(cournot_tariff, cournot_benchmark()$args)
  expect_true(.trade_same_stages(model))
  for (slot in c("capacitiesPost", "productsPost", "mcfunPost", "vcfunPost",
                 "ownerPost", "mcDelta", "tariffPost")) {
    changed <- model
    x <- methods::slot(changed, slot)
    x[[1]] <- if (is.list(x)) function(q) 2 else if (is.logical(x)) FALSE else .4
    methods::slot(changed, slot) <- x
    expect_false(.trade_same_stages(changed), info = slot)
  }
})

test_that("MonCom retains the noisy margin objective with incomplete observations", {
  p <- c(2, 2.5, 3, 4)
  m <- c(.50, .4, NA, .25)
  for (family in c("logit", "ces")) {
    fit <- monopolistic_competition_tariff(family, p, rep(10, 4), m)
    distance <- function(x) {
      predicted <- if (family == "logit") -1 / (x * p) else 1 / x
      sum((m - predicted)^2, na.rm = TRUE)
    }
    interval <- if (family == "logit") c(-100, -.01) else c(1, 100)
    numerical <- optimize(distance, interval, tol = 1e-10)
    actual <- if (family == "logit") fit@slopes$alpha else fit@slopes$gamma
    expect_equal(actual, numerical$minimum, tolerance = 1e-7)
  }
  fit <- monopolistic_competition_tariff("ces", p, rep(10, 4), m, mktElast = -2,
                                         mktSize = 65)
  share <- sum(fit@shares)
  obj <- function(g) sum((m - 1 / g)^2, na.rm = TRUE) + (1 - share - 1/(g - 1))^2
  expect_equal(fit@slopes$gamma, optimize(obj, c(2, 10001), tol = fit@control.slopes$reltol)$minimum,
               tolerance = 1e-7)
})

test_that("vectorized plant costs agree with unmodified individual functions", {
  functions <- Map(.cournot_cost_function, c(2, 3, .123456789), c(TRUE, FALSE, TRUE))
  q <- matrix(c(1, 0, 3, NA, 5, 2), 3)
  reference <- function() vapply(1:3, function(i) functions[[i]](q[i, ]), numeric(1))
  expect_equal(.cournot_mc_evaluator(functions)(q), reference())
  functions[[2]] <- function(x) sum(x^2)
  expect_equal(.cournot_mc_evaluator(functions)(q), reference())
})
