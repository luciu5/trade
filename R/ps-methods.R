#'@title Methods To Calculate Producer Surplus
#'@description Producer Surplus methods for the \code{TariffBertrand} and \code{TariffCournot} classes
#' @name ps-methods
#' @param object an instance of class \code{TariffBertrand} or \code{TariffCournot}
#' @param preMerger when TRUE, calculates producer surplus under the existing tariff regime. When FALSE, calculates
#' producer surplus under the new tariff regime. Default is TRUE.
#' @return product-level (or in the case of Cournot, plant-level) producer surplus
#'@include TariffClasses.R
NULL

.trade_producer_surplus <- function(object, preMerger = TRUE) {
  .legacy_tariff_accounts(object, preMerger)$producer_profit
}

#' @rdname ps-methods
#' @export
setMethod("calcProducerSurplus", "TariffBertrand", .trade_producer_surplus)

#' @rdname ps-methods
#' @export
setMethod("calcProducerSurplus", "TariffLogitCournotModels", .trade_producer_surplus)

#' @rdname ps-methods
#' @export
setMethod("calcProducerSurplus", "TariffCournot", .trade_producer_surplus)
