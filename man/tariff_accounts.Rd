% tariff_accounts documentation
\name{tariff_accounts}
\alias{tariff_accounts}
\title{Product tariff accounts}
\description{
Return product-level revenue, cost, producer-profit, and government-revenue
accounts for a \code{TariffGameFit}.
}
\usage{
tariff_accounts(object, preMerger = FALSE)
}
\arguments{
\item{object}{A \code{TariffGameFit}.}
\item{preMerger}{If \code{TRUE}, report the stored baseline; otherwise report
the current post-policy state.}
}
\value{
A data frame with columns \code{product}, \code{firm}, \code{price},
\code{q} (quantity), \code{tau} (tariff fraction), \code{gross_revenue},
\code{net_revenue}, \code{effective_cost}, \code{physical_cost},
\code{effective_unit_markup}, \code{physical_unit_profit}, \code{net_margin},
\code{producer_profit} and \code{government_revenue}. Gross revenue is price times quantity;
government revenue is the tariff fraction times gross revenue.
}
\details{
For consumer price \eqn{p}, quantity \eqn{q}, tariff fraction \eqn{\tau}
and physical unit cost \eqn{c}, retention is \eqn{r=1-\tau} and effective
cost is \eqn{c/r}. Producer profit \eqn{(rp-c)q} and government revenue
\eqn{\tau pq} sum to \eqn{(p-c)q}, including for subsidies.

Inactive products retain their stored price state but have zero monetary
accounts. Costs are reported in both effective and physical units so that
tariff revenue is not applied twice.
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
accounts <- tariff_accounts(taxed)
accounts[, c("product", "q", "producer_profit", "government_revenue")]
}
\seealso{\code{\link{as_trade_fit}}, \code{\link{TariffGameFit}}, \code{\link{tariff_welfare}}}
