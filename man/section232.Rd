\name{section232}
\alias{section232}
\docType{data}
\title{U.S. steel and aluminum tariffs in 2018}
\description{
How much did buyers switch away from covered imports? Compare the estimated
effects in \insertCite{USITC2023section232;textual}{trade} with a CES model in
which each origin supplies varieties at constant marginal cost.
}
\usage{section232}
\format{A data frame with two rows, one for each \code{metal}.
\code{domestic} and \code{imports} are domestic production and import values
in millions of dollars. \code{covered} is the fraction of import value
subject to the Section 232 duty. \code{duty} is the statutory ad valorem
rate. \code{substitution} is the elasticity of substitution across sources.
\code{domesticSupply} and \code{importSupply} are the Commission's supply
elasticities. \code{domesticPriceEffect} and \code{coveredQuantityEffect}
are the Commission's estimated percentage changes from imposing each
metal's tariff separately.
}
\source{\insertCite{USITC2023section232;textual}{trade}, chapter 2 and
Appendix F, Tables F.2 (values and coverage), F.3 (supply), F.4
(substitution), and F.9 and F.10 (2018 estimates).}
\details{
Domestic, covered import, and uncovered import are sources of supply.
Each represents many small producers. The example treats the reported import
values as producer receipts, omits freight and other duties, and chooses
quantity units so the observed producer price is one in each group.
Buyers pay one plus the duty on covered imports. Removing the duty and solving
for new quantities gives the duty-free comparison market.

The example holds spending on each metal fixed and uses the CES
monopolistic-competition markup, with a producer margin of one divided by
the substitution elasticity. The USITC instead models competitive supply
with finite elasticities and allows downstream industries to adjust input
purchases. The constant-cost model predicts full pass-through and no domestic
price response. Both models predict a reduction in covered imports.
}
\references{\insertAllCited{}}
\examples{
data(section232)
for (i in seq_len(nrow(section232))) {
  x <- section232[i, ]
  duty <- c(0, x$duty, 0)
  q <- c(x$domestic, x$imports * x$covered, x$imports * (1 - x$covered))
  base_fit <- calibrate("ces", "moncom", prices = 1 + duty,
    quantities = q, margins = rep(1 / x$substitution, 3),
    tariffPre = tariff_rate(duty),
    labels = c("Domestic", "Covered", "Uncovered"))

  fit <- simulate(base_fit, counterfactual(tariff = numeric(3)))
  # The fitted state includes the tariff. Express its effect relative to removal.
  p <- calcPrices(fit, TRUE) / calcPrices(fit, FALSE)
  quantity <- calcQuantities(fit, TRUE) / calcQuantities(fit, FALSE)
  print(data.frame(metal = x$metal, outcome = c("Domestic price", "Covered quantity"),
    model_pct = round(100 * (c(p["Domestic"], quantity["Covered"]) - 1), 2),
    USITC_pct = c(x$domesticPriceEffect, x$coveredQuantityEffect),
    row.names = NULL))
}
}
\keyword{datasets}
