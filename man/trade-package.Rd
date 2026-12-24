\docType{package}
\name{trade-package}
\alias{trade-package}
\alias{trade}
\title{Counterfactual Analysis of Tariffs, Quotas, Subsidies, and Mergers}
\description{
Compare tariffs, quotas, subsidies and mergers in a market fitted with
\pkg{antitrust}. Use a negative tariff to represent a subsidy. To isolate
the effect of a merger under a given policy, compare two scenarios with
the same policy and different ownership.
Alternatively, \code{\link{calibrate}} from observations or \code{\link{specify}}
a model with supplied parameters. See \code{\link{supportedModels}} for availability.
}
\details{
Start with \code{vignette("Reference", package = "trade")}. The example
below treats the two OTHER categories in \code{\link[antitrust]{beer}}
as imports. A statutory duty of 25 percent takes 20 percent of the buyer's
price. The resulting \code{\link{TariffGameFit}} supports price changes,
\code{\link{tariff_accounts}} and \code{\link{tariff_welfare}}.

For direct constructors, supply margins as proportions between zero and one
to \code{bertrand_tariff()}, \code{cournot_tariff()}, \code{logit_cournot_tariff()}
and \code{monopolistic_competition_tariff()}. Use level margins in currency
per unit for \code{auction2nd_tariff()} and \code{bargaining_tariff()}.

To impose a quota on the same fitted Logit market use
\code{as_trade_fit(fit, policy = "quota")} and pass output limits as
multiples of original sales to \code{simulate()} via \code{quotaPost}.
The guides \code{quotas} and \code{cournot-tariffs} compare policies
and show how quantity competition changes the analysis.
}
\examples{
b <- antitrust::beer
imports <- b$product \%in\% c("OTHER-LITE", "OTHER-REG")
fit <- with(b, antitrust::calibrate("logit", "bertrand", prices = prices,
  shares = shares, margins = margins, ownerPre = ownerPre,
  labels = product, insideSize = 100))
duty <- as_trade_fit(fit)
tau <- tariff_rate(.25)
taxed <- simulate(duty, tariffPost = tau * imports)
100 * calcPriceDelta(taxed)
}
\seealso{\code{\link{as_trade_fit}}, \code{\link{counterfactual}},
\code{\link{bertrand_quota}}, \code{\link{cournot_tariff}}}
\keyword{package}
