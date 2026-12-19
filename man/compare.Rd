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
\details{Use solved TariffGameFit objects or direct Logit, CES, AIDS and homogeneous policy results. Profit is net of tariffs. Government revenue is the importing government transfer and welfare is minus monetary compensation.
Use \code{market = FALSE} for individual products. For within-object changes
supply \code{reference = "initial"} or \code{reference = "previous"}.
See \code{\link[antitrust]{compare}} for arguments and the result schema.}
