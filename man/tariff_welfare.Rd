% tariff_welfare documentation
\name{tariff_welfare}
\alias{tariff_welfare}
\title{Tariff welfare accounting}
\description{
Summarize physical producer surplus, importing-government revenue, and the
established antitrust consumer-variation statistic for a \code{TariffGameFit}.
}
\usage{
tariff_welfare(object)
}
\arguments{
\item{object}{A \code{TariffGameFit} with a stored post-policy state.}
}
\value{
A named list containing \code{physical_producer_surplus_delta},
\code{importing_government_revenue_delta}, their sum
\code{physical_plus_government_delta}, \code{consumer_variation},
its negative \code{monetary_consumer_change}, and the interpretation fields
\code{consumer_variation_sign}, \code{consumer_variation_scope},
\code{producer_scope} and \code{government_scope}.}
\details{
The producer and government changes are physical accounting transfers and are
reported separately from consumer variation. Consumer variation uses the
established antitrust convention, in which a positive value is compensation
required for a price increase. No nationality is inferred and no CES-specific
quasilinear welfare measure is introduced.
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
# Positive variation is compensation owed. A negative monetary change is a loss.
w <- tariff_welfare(taxed)
unlist(w[c("physical_producer_surplus_delta", "importing_government_revenue_delta",
           "monetary_consumer_change")])
}
\seealso{\code{\link{as_trade_fit}}, \code{\link{TariffGameFit}}, \code{\link{tariff_accounts}}}
