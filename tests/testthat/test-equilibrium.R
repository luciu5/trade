test_that("retained portfolio profits reflect unequal tariffs and exits in each step", {
    fit <- calibrate("logit", "bertrand", prices = c(2, 2.2, 2.5, 3),
        quantities = c(30, 25, 20, 15), margins = 1 / (2 * c(2, 2.2, 2.5, 3) * c(.7, .55, .55, .85)),
        owner = c("A", "B", "B", "C"))
    cf <- add_step(counterfactual(tariff = c(0, .1, .2, 0)), exit = 1L)
    path <- simulate(fit, cf)
    d <- checkEquilibrium(path, "full")
    expect_identical(unique(d$stage), c("pre", "step_1", "step_2"))
    expect_true(all(d$status == "pass"))
    expect_equal(sum(d$stage == "step_2" & d$check == "stationarity"), 3)
    wrong <- path@results[[1]]
    wrong@tariffPost[2] <- 0
    policy <- checkEquilibrium(wrong)
    expect_true(any(policy$check == "tariff_retention" & policy$status == "fail"))
    path@results[[1]]@mcPost[2] <- path@results[[1]]@mcPost[2] * 1.2
    bad <- checkEquilibrium(path)
    expect_identical(unique(bad$stage[bad$status == "fail"]), "step_1")
})

test_that("binding quotas use complementarity and tighter infeasible limits fail", {
    fit <- calibrate("logit", "bertrand", policy = "quota",
        prices = c(2, 2.2, 2.5), quantities = c(35, 25, 20),
        margins = c(.4, .35, .3), owner = LETTERS[1:3])
    result <- simulate(fit, quotaPost = c(.8, Inf, Inf))
    d <- checkEquilibrium(result)
    expect_equal(sum(d$check == "complementarity" & d$status == "pass"), 6)
    expect_equal(unname(calcQuantities(result, FALSE)[1]),
                 unname(result@capacitiesPost[1]), tolerance = 1e-5)
    result@capacitiesPost[1] <- 0
    bad <- checkEquilibrium(result)
    expect_true(any(bad$check == "capacity" & bad$status == "fail"))
})
