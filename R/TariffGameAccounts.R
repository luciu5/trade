#' @include TariffGameFit.R
NULL

.trade_game_account_quantities <- function(object, preMerger = TRUE) {
  if (preMerger && !is.null(object@tariff_state$baseline_quantities)) {
    return(object@tariff_state$baseline_quantities)
  }
  quantities <- try(antitrust::calcQuantities(object@model,
                                               preMerger = preMerger),
                    silent = TRUE)
  if (inherits(quantities, "try-error") || is.matrix(quantities)) {
    .trade_game_error(
      "trade_tariff_invalid_output",
      "the stored game must expose product quantities through calcQuantities()"
    )
  }
  quantities <- as.numeric(quantities)
  n <- length(object@tariff_state$labels)
  if (length(quantities) != n) {
    .trade_game_error("trade_tariff_invalid_output",
                      "the stored game returned the wrong number of product quantities")
  }
  active_name <- if (preMerger) "subsetPre" else "subsetPost"
  active <- object@tariff_state[[active_name]]
  quantities[!active] <- 0
  if (any(!is.finite(quantities[active])) || any(quantities[active] < 0)) {
    .trade_game_error(
      "trade_tariff_invalid_output",
      "active product quantities must be finite and non-negative"
    )
  }
  quantities
}

#' Compact tariff summary
#'
#' The market summary reports physical producer surplus, government transfers
#' and antitrust's consumer variation separately. The detail view returns
#' product accounts for the post-policy market.
#'
#' @param object A `TariffGameFit`.
#' @param market If `TRUE`, return one aggregate market row; otherwise return
#'   `tariff_accounts()`.
#' @param revenue,levels,parameters,insideOnly Legacy summary controls.  They
#'   are unsupported for this wrapper.
#' @param digits Number of printed digits.
#' @param ... Unused.
#' @return An invisible data frame.
#' @export
setMethod("summary", "TariffGameFit", function(object, market = FALSE,
                                                revenue = FALSE, levels = FALSE,
                                                parameters = FALSE,
                                                insideOnly = TRUE, digits = 2,
                                                ...) {
  if (!isTRUE(market) && !identical(market, FALSE)) {
    .trade_game_error("trade_tariff_invalid_summary", "'market' must be TRUE or FALSE")
  }
  if (!identical(revenue, FALSE) || !identical(levels, FALSE) ||
      !identical(parameters, FALSE) || !identical(insideOnly, TRUE)) {
    .trade_game_error(
      "trade_tariff_unsupported_summary",
      "legacy revenue/levels/parameters/insideOnly summary controls are unsupported for TariffGameFit"
    )
  }
  extra <- list(...)
  if (length(extra)) {
    .trade_game_error("trade_tariff_unsupported_summary",
                      paste("unsupported summary argument(s):", paste(names(extra), collapse = ", ")))
  }
  if (length(digits) != 1L || !is.finite(digits)) {
    .trade_game_error("trade_tariff_invalid_summary", "'digits' must be finite")
  }
  pre <- tariff_accounts(object, preMerger = TRUE)
  post <- tariff_accounts(object, preMerger = FALSE)
  if (!isTRUE(market)) {
    print(pre)
    cat("\nPost-policy tariff accounts:\n")
    print(post)
    invisible(post)
  } else {
    welfare <- .trade_game_welfare(object, pre, post)
    result <- data.frame(
      pricePre = .trade_weighted_change(pre$price, pre$q),
      pricePost = .trade_weighted_change(post$price, post$q),
      quantityPre = sum(pre$q, na.rm = TRUE),
      quantityPost = sum(post$q, na.rm = TRUE),
      physicalProducerSurplusDelta = welfare$physical_producer_surplus_delta,
      importingGovernmentRevenueDelta = welfare$importing_government_revenue_delta,
      physicalPlusGovernmentDelta = welfare$physical_plus_government_delta,
      consumerVariation = welfare$consumer_variation,
      stringsAsFactors = FALSE
    )
    print(round(result, digits = as.integer(digits)))
    attr(result, "consumer_variation_sign") <- welfare$consumer_variation_sign
    attr(result, "consumer_variation_scope") <- welfare$consumer_variation_scope
    attr(result, "producer_scope") <- welfare$producer_scope
    attr(result, "government_scope") <- welfare$government_scope
    invisible(result)
  }
})

#' Product tariff accounts
#'
#' @details With retention \eqn{r=1-\tau} and physical unit cost \eqn{c},
#' effective cost is \eqn{c/r}. Producer profit \eqn{(rp-c)q} and government
#' revenue \eqn{\tau pq} sum to \eqn{(p-c)q}, including for subsidies.
#'
#' @param object A `TariffGameFit`.
#' @param preMerger If `TRUE`, report the stored baseline; otherwise report the
#'   current post-policy state.
#' @return A data frame with columns \code{product}, \code{firm}, \code{price},
#'   \code{q} (quantity), \code{tau} (tariff fraction), \code{gross_revenue},
#'   \code{net_revenue}, \code{effective_cost}, \code{physical_cost},
#'   \code{effective_unit_markup}, \code{physical_unit_profit}, \code{net_margin},
#'   \code{producer_profit} and \code{government_revenue}.
#' @examples
#' b <- antitrust::beer
#' imports <- b$product %in% c("OTHER-LITE", "OTHER-REG")
#' fit <- with(b, antitrust::calibrate("logit", "bertrand", prices = prices,
#'   shares = shares, margins = margins, ownerPre = ownerPre,
#'   labels = product, insideSize = 100))
#' duty <- as_trade_fit(fit)
#' tau <- tariff_rate(.25)
#' taxed <- simulate(duty, tariffPost = tau * imports)
#' accounts <- tariff_accounts(taxed)
#' accounts[, c("product", "q", "producer_profit", "government_revenue")]
#' @export
tariff_accounts <- function(object, preMerger = FALSE) {
  if (!methods::is(object, "TariffGameFit")) {
    .trade_game_error("trade_tariff_invalid_object", "object must be a TariffGameFit. For a supported tariff model, use as_trade_fit(source_fit, route = 'accounting') before simulation. Nonzero baseline tariffs also require cost_basis = 'effective' and margin_basis = 'net_revenue'.")
  }
  state <- object@tariff_state
  prices <- calcPrices(object, preMerger = preMerger)
  quantities <- .trade_game_account_quantities(object, preMerger)
  tau <- if (preMerger) state$tariffPre else state$tariffPost
  kappa <- if (preMerger) state$kappaPre else state$kappaPost
  costs <- if (preMerger) state$cPre else state$cPost
  accounts <- .tariff_product_accounts(prices, quantities, tau, costs)
  data.frame(
    product = state$labels,
    firm = if (preMerger) state$ownerPre else state$ownerPost,
    price = prices,
    q = quantities,
    tau = as.numeric(tau),
    gross_revenue = accounts$gross_revenue,
    net_revenue = accounts$net_revenue,
    effective_cost = as.numeric(kappa),
    physical_cost = as.numeric(costs),
    effective_unit_markup = prices - as.numeric(kappa),
    physical_unit_profit = accounts$physical_unit_profit,
    net_margin = accounts$net_margin,
    producer_profit = accounts$producer_profit,
    government_revenue = accounts$government_revenue,
    stringsAsFactors = FALSE,
    row.names = state$labels
  )
}

#' Tariff welfare accounting
#'
#' Returns physical producer-surplus and importing-government transfers
#' separately from the established antitrust consumer-variation statistic.
#' Producer surplus and government revenue are summed over all products in the
#' wrapper; no nationality is inferred.
#'
#' @param object A `TariffGameFit` with a solved post state.
#' @return A named list containing \code{physical_producer_surplus_delta},
#'   \code{importing_government_revenue_delta}, their sum
#'   \code{physical_plus_government_delta}, \code{consumer_variation},
#'   its negative \code{monetary_consumer_change}, and the interpretation fields
#'   \code{consumer_variation_sign}, \code{consumer_variation_scope},
#'   \code{producer_scope} and \code{government_scope}.
#' @examples
#' b <- antitrust::beer
#' imports <- b$product %in% c("OTHER-LITE", "OTHER-REG")
#' fit <- with(b, antitrust::calibrate("logit", "bertrand", prices = prices,
#'   shares = shares, margins = margins, ownerPre = ownerPre,
#'   labels = product, insideSize = 100))
#' duty <- as_trade_fit(fit)
#' tau <- tariff_rate(.25)
#' taxed <- simulate(duty, tariffPost = tau * imports)
#' # Positive variation is compensation owed. A negative monetary change is a loss.
#' w <- tariff_welfare(taxed)
#' unlist(w[c("physical_producer_surplus_delta", "importing_government_revenue_delta",
#'            "monetary_consumer_change")])
#' @export
tariff_welfare <- function(object) {
  if (!methods::is(object, "TariffGameFit")) {
    .trade_game_error("trade_tariff_invalid_object", "object must be a TariffGameFit. For a supported tariff model, use as_trade_fit(source_fit, route = 'accounting') before simulation. Nonzero baseline tariffs also require cost_basis = 'effective' and margin_basis = 'net_revenue'.")
  }
  .trade_game_welfare(object, tariff_accounts(object, TRUE), tariff_accounts(object, FALSE))
}

.trade_game_welfare <- function(object, pre, post) {
  delta <- .tariff_changes(pre, post)
  ps_delta <- sum(delta$profit)
  gov_delta <- delta$government
  cv <- try(CV(object), silent = TRUE)
  cv <- if (inherits(cv, "try-error")) NA_real_ else as.numeric(cv)
  list(
    physical_producer_surplus_delta = ps_delta,
    importing_government_revenue_delta = gov_delta,
    physical_plus_government_delta = ps_delta + gov_delta,
    consumer_variation = cv,
    monetary_consumer_change = if (is.na(cv)) NA_real_ else -cv,
    consumer_variation_sign = "positive compensation required for a price increase",
    consumer_variation_scope = "established antitrust CV",
    producer_scope = "all included producers",
    government_scope = "importing government"
  )
}
