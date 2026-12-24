\name{compare}
\alias{compare}
\alias{comparison_data,TariffAIDS-method}
\alias{comparison_data,QuotaLogit-method}
\alias{comparison_data,QuotaCournot-method}
\alias{comparison_data,TariffCournot-method}
\alias{comparison_data,TariffMonComCES-method}
\alias{comparison_data,TariffMonComLogit-method}
\alias{comparison_data,TariffLogitCournotALM-method}
\alias{comparison_data,TariffLogitCournot-method}
\alias{comparison_data,TariffCES-method}
\alias{comparison_data,TariffLogit-method}
\alias{comparison_data,TariffGameFit-method}
\title{Compare solved predictions}
\description{Use \code{\link[antitrust]{compare}} for side-by-side final predictions
from named results or changes from the initial state of one path.}
\usage{
compare(..., outcomes = c("price", "quantity", "profit", "consumer_welfare",
  "government_revenue"), market = TRUE, reference = c("auto", "initial",
  "previous", "final"), tier = NULL, scenario = NULL,
  index = c("paasche", "laspeyres"), from = NULL, to = NULL)
}
\arguments{
\item{...}{A solved result or path, named results, or a named list.}
\item{outcomes}{Any subset of the defaults, or product-level \code{"margin"}.}
\item{market}{Aggregate within market and tier. FALSE keeps products.}
\item{reference}{Use final predictions, changes from each object's initial state,
or changes from the preceding step. Auto selects final for multiple objects and initial otherwise.}
\item{tier}{Optional tier identifier.}
\item{scenario}{One label or a named character vector indexed by input names.}
\item{index}{For changes, weight both prices by target or reference quantities respectively.}
\item{from,to}{Optional reference and target integers or unique step labels instead of reference. Zero is initial.}
}
\details{Use solved TariffGameFit objects or direct Logit, CES, AIDS and homogeneous policy results. Profit is net of tariffs. Government revenue is the importing government transfer and welfare is minus monetary compensation.
Use \code{market = FALSE} for individual products. For within-object changes
supply \code{reference = "initial"} or \code{reference = "previous"}.
See \code{\link[antitrust]{compare}} for arguments and the result schema.}
\value{A data frame with one row per outcome, entity and comparison.
See \code{\link[antitrust]{compare}} for the full column definitions.}
\examples{
fit <- antitrust::specify("logit", "bertrand", prices = c(2, 2.2, 2.4),
  ownerPre = c("A", "B", "C"), insideSize = 100,
  parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2)))
policy <- counterfactual(tariff = c(tariff_rate(.25), 0, 0))
result <- antitrust::simulate(as_trade_fit(fit), policy)
compare(result, reference = "initial")
}
