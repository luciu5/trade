#' @include TariffGameFit.R
NULL

#' @rdname antitrust-reexports
#' @export
setMethod("checkEquilibrium", "TariffGameFit",
  function(object, level = c("basic", "full"), tolerance = 1e-6) {
    if (identical(object@diagnostics$route, "tariff_reuse_promote")) {
      return(callNextMethod())
    }
    level <- match.arg(level)
    checks <- antitrust::checkEquilibrium(object@model, level, tolerance)
    # Entry changes the product set. The last solved market is the
    # pre-step equilibrium, including only products present at that time.
    previous <- object@tariff_state$previous_model
    if (is.null(previous)) return(checks)
    before <- antitrust::checkEquilibrium(previous, level, tolerance)
    before <- before[before$stage == "post", , drop = FALSE]
    before$stage <- "pre"
    rbind(before, checks[checks$stage == "post", , drop = FALSE])
  })

#' @rdname antitrust-reexports
#' @export
setMethod("calcPrices", "TariffGameFit", function(object, preMerger = TRUE, ...) {
  if (preMerger && !is.null(object@tariff_state$baseline_prices)) {
    return(object@tariff_state$baseline_prices)
  }
  .trade_game_prices(object@model, preMerger)
})

#' @rdname TariffGameFit
#' @export
setMethod("calcPriceDelta", "TariffGameFit",
  function(object, levels = FALSE, market = FALSE, party = FALSE,
           isMax = FALSE, index = c("paasche", "laspeyres"), ...) {
    index <- match.arg(index)
    state <- object@tariff_state
    # A path step can have a different baseline and product set from the
    # embedded model. Use the two stored policy states, including their masks.
    pre <- calcPrices(object, preMerger = TRUE)
    post <- calcPrices(object, preMerger = FALSE)
    common <- state$subsetPre & state$subsetPost & is.finite(pre) & is.finite(post)
    if (!market && !party) {
      delta <- rep(NA_real_, length(pre))
      if (levels) {
        delta[common] <- post[common] - pre[common]
      } else {
        valid <- common & pre > 0
        delta[valid] <- post[valid] / pre[valid] - 1
      }
      return(stats::setNames(delta, state$labels))
    }

    # Party membership follows changes in common ownership, even when
    # canonical owner IDs are renumbered. A duty alone has no merging parties.
    if (party) {
      before <- outer(state$ownerPre, state$ownerPre, "==")
      after <- outer(state$ownerPost, state$ownerPost, "==")
      common <- common & rowSums(before != after) > 0
    }
    if (!any(common)) return(NA_real_)
    q <- .trade_game_account_quantities(object, preMerger = index == "laspeyres")
    if (levels) {
      # As in antitrust, a subset contributes its share of the whole market.
      if (sum(q) <= 0) return(NA_real_)
      return(sum(q[common] * (post[common] - pre[common])) / sum(q))
    }
    base <- sum(q[common] * pre[common])
    if (base <= 0) return(NA_real_)
    sum(q[common] * post[common]) / base - 1
  })

#' @rdname antitrust-reexports
#' @export
setMethod("calcShares", "TariffGameFit", function(object, preMerger = TRUE, ...) {
  previous <- object@tariff_state$previous_model
  if (preMerger && !is.null(previous)) {
    values <- antitrust::calcShares(previous, preMerger = FALSE, ...)
    return(stats::setNames(c(as.numeric(values), rep(0,
      length(object@tariff_state$labels) - length(values))), object@tariff_state$labels))
  }
  antitrust::calcShares(object@model, preMerger = preMerger, ...)
})

#' @rdname antitrust-reexports
#' @export
setMethod("calcQuantities", "TariffGameFit", function(object, preMerger = TRUE, ...) {
  .trade_game_account_quantities(object, preMerger = preMerger)
})

#' @rdname antitrust-reexports
#' @export
setMethod("calcSlopes", "TariffGameFit", function(object, ...) {
  antitrust::calcSlopes(object@model, ...)
})

#' @rdname antitrust-reexports
#' @export
setMethod("calcMC", "TariffGameFit", function(object, preMerger = TRUE, ...) {
  value <- if (preMerger) object@tariff_state$cPre else object@tariff_state$cPost
  stats::setNames(as.numeric(value), object@tariff_state$labels)
})

#' @rdname antitrust-reexports
#' @export
setMethod("calcProducerSurplus", "TariffGameFit", function(object, preMerger = TRUE, ...) {
  accounts <- tariff_accounts(object, preMerger)
  stats::setNames(accounts$producer_profit, accounts$product)
})

#' @rdname antitrust-reexports
#' @export
setMethod("CV", "TariffGameFit", function(object, ...) {
  if (!is.null(object@tariff_state$previous_model)) {
    return(antitrust::CV(object@model, subsetPre = object@tariff_state$subsetPre, ...))
  }
  antitrust::CV(object@model, ...)
})

#' @rdname antitrust-reexports
#' @export
setMethod("calcRevenues", "TariffGameFit", function(object, preMerger = TRUE, ...) {
  accounts <- tariff_accounts(object, preMerger = preMerger)
  stats::setNames(accounts$gross_revenue, accounts$product)
})

#' @rdname antitrust-reexports
#' @export
setMethod("calcMargins", "TariffGameFit", function(object, preMerger = TRUE,
                                                     level = FALSE, ...) {
  ## Derive both reports from the same account rows used by producer surplus
  ## and government revenue.  This keeps the wrapper's public margin report
  ## exactly aligned with physical costs and net consumer revenue, including
  ## solver residuals in stored post-policy prices.
  accounts <- tariff_accounts(object, preMerger = preMerger)
  value <- if (isTRUE(level)) accounts$physical_unit_profit else accounts$net_margin
  stats::setNames(as.numeric(value), accounts$product)
})
