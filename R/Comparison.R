#' @importFrom antitrust compare comparison_data
#' @export compare
NULL

#' @export
setMethod("comparison_data", "TariffGameFit", function(object, request) {
    if (!object@diagnostics$route %in% c("tariff_reuse_unchanged", "tariff_reuse_simulate"))
        stop("Run simulate() on the promoted tariff fit first")
    state <- function(pre) {
        a <- tariff_accounts(object, preMerger = pre)
        s <- object@tariff_state
        antitrust::comparison_state(a$product, a$price, a$q, a$producer_profit,
            a$government_revenue, active = if (pre) s$subsetPre else s$subsetPost,
            margin = a$net_margin)
    }
    welfare <- if (request$market && "consumer_welfare" %in% request$outcomes)
        tariff_welfare(object)$monetary_consumer_change
    list(pre = state(TRUE), post = state(FALSE), welfare = welfare)
})

# The interactive app also returns direct policy equilibria.
.policy_comparison <- function(object, request) {
    plant <- is(object, "Cournot")
    tariff <- is(object, "TariffCournot") || is(object, "TariffBertrand") ||
        is(object, "TariffLogitCournotModels")
    state <- function(pre) {
        p <- if (pre) object@pricePre else object@pricePost
        if (plant) {
            q <- if (pre) object@quantityPre else object@quantityPost
            active <- colSums(if (pre) object@productsPre else object@productsPost) > 0
            a <- if (tariff) .legacy_tariff_accounts(object, pre)
            x <- antitrust::comparison_state(object@labels[[2L]], p, colSums(q),
                active = active, government_revenue = if (tariff) colSums(a$government_revenue))
            attr(x, "total_profit") <- if (tariff) sum(a$producer_profit) else
                sum(p[active] * colSums(q)[active]) - sum(antitrust::calcVC(object, pre))
            return(x)
        }
        q <- calcQuantities(object, pre)
        scaled <- !all(is.na(q))
        a <- if (tariff && scaled) .legacy_tariff_accounts(object, pre)
        ps <- if (tariff) a$producer_profit else if (scaled) calcProducerSurplus(object, pre)
        antitrust::comparison_state(object@labels, p, q, ps, a$government_revenue,
            active = if (pre) TRUE else object@subset,
            weight = if (scaled) q else calcShares(object, pre, revenue = FALSE))
    }
    pre <- state(TRUE)
    post <- state(FALSE)
    welfare <- if (request$market && "consumer_welfare" %in% request$outcomes &&
        !all(is.na(pre$quantity))) tryCatch(-sum(CV(object)), error = function(e) NA_real_)
    list(pre = pre, post = post, welfare = welfare)
}
#' @export
setMethod("comparison_data", "TariffLogit", .policy_comparison)
#' @export
setMethod("comparison_data", "TariffCES", .policy_comparison)
#' @export
setMethod("comparison_data", "TariffLogitCournot", .policy_comparison)
#' @export
setMethod("comparison_data", "TariffLogitCournotALM", .policy_comparison)
#' @export
setMethod("comparison_data", "TariffMonComLogit", .policy_comparison)
#' @export
setMethod("comparison_data", "TariffMonComCES", .policy_comparison)
#' @export
setMethod("comparison_data", "TariffCournot", .policy_comparison)
#' @export
setMethod("comparison_data", "QuotaCournot", .policy_comparison)
#' @export
setMethod("comparison_data", "QuotaLogit", .policy_comparison)
#' @export
setMethod("comparison_data", "TariffAIDS", .policy_comparison)
