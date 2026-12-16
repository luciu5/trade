# A permanent: old scripts should receive the migration warning even when
# the GUI is absent, without evaluating arguments intended for Shiny.
test_that("retired launcher gives the replacement without running GUI code", {
  expect_warning(
    result <- withVisible(trade_shiny(example = stop("unused GUI argument"))),
    "competitiontoolbox::ct_shiny", class = "deprecatedWarning"
  )
  expect_false(result$visible)
  expect_match(result$value, "competitiontoolbox::ct_shiny", fixed = TRUE)
})
