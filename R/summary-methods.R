#'@title Summary Methods
#'@description Summary methods for the \code{TariffBertrand}, \code{QuotaBertrand}, \code{TariffLogitCournotModels}, and \code{TariffCournot} classes
#' @name summary-methods
#' @param object an instance of class  \code{TariffBertrand}, \code{QuotaBertrand}, \code{TariffLogitCournotModels}, or \code{TariffCournot}
#' @param revenue When TRUE, returns revenues, when FALSE returns quantities. Default is FALSE.
#' @param levels When TRUE returns changes in levels rather than percents and quantities rather than shares, when FALSE, returns
#' changes as a percent and shares rather than quantities. Default is FALSE.
#' @param parameters When TRUE, displays demand and cost parameters. Default is FALSE.
#' @param market When TRUE, displays aggregate effects of a tariff or quota.
#' When FALSE displays product-specific (or in the case of Cournot, plant-specific) effects.
#' Default is FALSE
#' @param insideOnly When TRUE, rescales shares on inside goods to sum to 1. Default is TRUE.
#' @param digits Number of digits to report. Default is 2.
#' @details The domestic and foreign groups use policy exposure as a proxy
#' for origin. The foreign group (marked with an asterisk in \code{isForeign})
#' includes products with a positive tariff in either period. For quotas it
#' includes products with a finite ceiling in either period, even if the ceiling
#' never binds. The remaining products form the domestic group.
#'
#' These labels do not establish where production occurs or who owns the firm.
#' A duty-free, exempt or subsidized import can fall in the domestic group.
#' A single firm can supply products in both groups. Interpret domestic welfare
#' as national welfare only if the grouping and transfer assumptions fit the market.
#' \code{TariffGameFit} reports aggregate producer surplus without assigning origin.
#'
#' Group percentage price changes average individual product changes using
#' post-policy quantity shares, or revenue shares when \code{revenue = TRUE}.
#' The industry percentage change measures how much more the post-policy
#' basket costs at new prices than at baseline prices. This Paasche index
#' weights product percentage changes by baseline prices times post-policy
#' quantities, regardless of \code{revenue}.
#'
#' For Cournot, the detail marker follows the tariff schedule for each
#' plant and product. Market welfare counts exposure only in periods when
#' the plant offers that product. A plant selling both tariffed and untariffed products
#' has a joint cost. In that case the market summary reports \code{NA} for
#' group profits and domestic harm. The total producer profit change is printed
#' separately and equals \code{sum(calcProducerSurplus(object, FALSE) -
#' calcProducerSurplus(object, TRUE))}.
#' The Cournot market price change is always a percentage, including when
#' \code{levels = TRUE}. The Paasche index uses post-policy quantities to
#' weight prices in both periods.
#' @return Prints either market or product/plant-level summary and invisibly returns a data frame containing the same information.
#'@include TariffClasses.R
NULL
.trade_weighted_change <- function(change, weights) {
  valid <- is.finite(change) & is.finite(weights)
  total <- sum(weights[valid])
  if (total <= 0) return(NA_real_)
  sum(change[valid] * weights[valid]) / total
}

.trade_quota_welfare <- function(object, foreign) {
  post <- calcProducerSurplus(object, FALSE)
  if (any(!object@subset) && anyNA(post)) {
    # A missing exit price can make the upstream margin vector entirely NA.
    q <- calcQuantities(object, FALSE)
    if (all(is.na(q))) q <- calcShares(object, FALSE, revenue = FALSE)
    q[!object@subset] <- 0
    fallback <- .tariff_product_accounts(object@pricePost, q, 0, object@mcPost)$producer_profit
    post[is.na(post)] <- fallback[is.na(post)]
  }
  delta <- post - calcProducerSurplus(object, TRUE)
  list(domestic = sum(delta[!foreign]), foreign = sum(delta[foreign]),
       total = sum(delta), government = 0,
       cv = tryCatch(sum(CV(object)), error = function(e) NA_real_))
}

.trade_welfare_row <- function(welfare, quota = FALSE) {
  result <- data.frame(
    'Consumer Harm ($)' = welfare$cv,
    'Domestic Firm Benefit ($)' = welfare$domestic,
    'Foreign Firm Harm ($)' = -welfare$foreign,
    "Gov't Revenue ($)" = welfare$government,
    check.names = FALSE
  )
  total <- welfare$cv - welfare$total - welfare$government
  if (quota) {
    result[["Net Harm ($)"]] <- total
  } else {
    result[["Net Domestic Harm ($)"]] <- welfare$cv - welfare$domestic - welfare$government
    result[["Net Total Harm ($)"]] <- total
  }
  result
}

.trade_summary_notes <- function(object, market, levels, revenue, parameters, digits) {
  exposure <- if (is(object, "QuotaBertrand")) {
    "a finite quota in either period, even if it never binds"
  } else {
    "a positive tariff in either period"
  }
  label <- if (market) "The foreign group" else "An asterisk (*)"
  cat("\n", label, " indicates ", exposure, ".\n", sep = "")
  if (is(object, "TariffCournot")) {
    cat(if (market) "Only periods when the plant offers the product count toward exposure.\n"
        else "The marker follows the tariff schedule, including periods when the product is unavailable.\n")
  }
  cat("Policy exposure is a proxy for origin. It does not establish supplier nationality.\n")
  if (!market) {
    cat(if (levels) "\tDeltas are level changes.\n" else "\tDeltas are percent changes.\n")
    cat(if (revenue) "\tOutput is based on revenues.\n" else "\tOutput is based on units sold.\n")
  }
  cat("\n\n")
  if (parameters) {
    cat("\nDemand Parameter Estimates:\n\n")
    slopes <- object@slopes
    print(if (is.list(slopes)) lapply(slopes, round, digits = digits) else round(slopes, digits))
    if (.trade_has_slot(object, "intercepts")) {
      cat("\nIntercepts:\n\n")
      print(round(object@intercepts, digits))
    }
    if (isTRUE(.trade_slot(object, "constraint"))) {
      cat("\nNote: (non-singleton) nesting parameters are constrained to be equal")
    }
    cat("\n\n")
  }
}

.trade_product_summary <- function(object, revenue = FALSE, levels = FALSE,
                                   parameters = FALSE, market = FALSE,
                                   insideOnly = TRUE, digits = 2) {
  quota <- is(object, "QuotaBertrand")
  if (quota) {
    policy <- data.frame(quotaPre = object@quotaPre, quotaPost = object@quotaPost)
    foreign <- is.finite(object@quotaPre) | is.finite(object@quotaPost)
  } else {
    policy <- data.frame(tariffPre = object@tariffPre, tariffPost = object@tariffPost)
    foreign <- object@tariffPre > 0 | object@tariffPost > 0
  }
  # The stored AIDS price change is proportional, even in a levels report.
  change <- if (is(object, "TariffAIDS")) {
    if (levels) object@pricePost - object@pricePre else object@priceDelta
  } else calcPriceDelta(object, levels = levels)
  if (!levels) change <- 100 * change

  output <- function(pre) {
    if (levels) {
      q <- calcQuantities(object, preMerger = pre)
      if (!revenue) return(q)
      return(q * (if (pre) object@pricePre else object@pricePost))
    }
    shares <- calcShares(object, preMerger = pre, revenue = revenue)
    if (insideOnly) shares <- shares / sum(shares)
    100 * shares
  }
  post <- output(FALSE)
  if (market) {
    industry <- calcPriceDelta(object, market = TRUE, levels = levels)
    welfare <- if (quota) .trade_quota_welfare(object, foreign) else .legacy_tariff_welfare(object)
    results <- data.frame(
      'Domestic Firm Price Change (%)' = .trade_weighted_change(change[!foreign], post[!foreign]),
      'Foreign Firm Price Change (%)' = .trade_weighted_change(change[foreign], post[foreign]),
      'Industry Price Change (%)' = if (levels) industry else 100 * industry,
      .trade_welfare_row(welfare, quota),
      check.names = FALSE
    )
    if (levels) names(results) <- sub("%", "$/unit", names(results), fixed = TRUE)
  } else {
    pre <- output(TRUE)
    isForeign <- factor(foreign, levels = c(FALSE, TRUE), labels = c(" ", "*"))
    results <- data.frame(
      pricePre = object@pricePre, pricePost = object@pricePost, priceDelta = change,
      outputPre = pre, outputPost = post,
      outputDelta = if (levels) post - pre else 100 * (post / pre - 1),
      100 * policy, row.names = paste(isForeign, object@labels)
    )
    unit <- if (!levels) "shares" else if (revenue) "revenue" else "quantity"
    names(results)[4:5] <- paste0(unit, c("Pre", "Post"))
  }

  cat("\n", if (quota) "Quota" else "Tariff", " simulation results under '",
      class(object), "' demand\n\n", sep = "")
  old <- options(width = if (market) 25 else 100)
  on.exit(options(old))
  print(round(results, digits), digits = digits, row.names = !market)
  if (!market) {
    results <- cbind(isForeign, results)
    rownames(results) <- object@labels
  }
  .trade_summary_notes(object, market, levels, revenue, parameters, digits)
  invisible(results)
}

#' @rdname summary-methods
#' @export
setMethod("summary", "TariffBertrand", .trade_product_summary)

#' @rdname summary-methods
#' @export
setMethod("summary", "TariffLogitCournotModels", .trade_product_summary)

#' @rdname summary-methods
#' @export
setMethod("summary", "QuotaBertrand", .trade_product_summary)

#' @rdname summary-methods
setMethod(
  f= "summary",
  signature= "TariffCournot",
  definition=function(object,market=FALSE,revenue=FALSE,levels=FALSE,parameters=FALSE,digits=2){

    pricePre <- object@pricePre
    pricePost <- object@pricePost
    if (market) {
      welfare <- .legacy_tariff_welfare(object)
      # Weight the product prices by total post-policy output (Paasche).
      weights <- colSums(object@quantityPost, na.rm = TRUE)
      common <- weights > 0 & is.finite(pricePre) & is.finite(pricePost)
      denominator <- sum(pricePre[common] * weights[common])
      index <- if (denominator > 0) {
        sum(pricePost[common] * weights[common]) / denominator - 1
      } else NA_real_
      results <- data.frame(
        'Industry Price Change (%)' = 100 * index,
        .trade_welfare_row(welfare),
        check.names = FALSE
      )
    } else {
      output <- function(pre) {
        if (!levels) return(100 * calcShares(object, preMerger = pre, revenue = revenue))
        if (revenue) return(calcRevenues(object, preMerger = pre))
        if (pre) object@quantityPre else object@quantityPost
      }
      # expand.grid varies the plant index first, as does as.vector(matrix).
      ids <- expand.grid(plant = object@labels[[1]], product = object@labels[[2]])
      n <- nrow(object@quantities)
      taxed <- object@tariffPre > 0 | object@tariffPost > 0
      pre <- as.vector(output(TRUE))
      post <- as.vector(output(FALSE))
      price_delta <- calcPriceDelta(object, levels = levels, market = FALSE)
      if (!levels) price_delta <- 100 * price_delta
      results <- data.frame(
        isForeign = factor(as.numeric(taxed), levels = 0:1, labels = c(" ", "*")),
        product = ids$product, plant = ids$plant,
        pricePre = rep(pricePre, each = n), pricePost = rep(pricePost, each = n),
        priceDelta = rep(price_delta, each = n),
        outPre = pre, outPost = post,
        outDelta = if (levels) post - pre else 100 * (post / pre - 1),
        tariffPre = as.vector(object@tariffPre) * 100,
        tariffPost = as.vector(object@tariffPost) * 100
      )
      unit <- if (!levels) "shares" else if (revenue) "revenue" else "quantity"
      names(results)[match(c("outPre", "outPost"), names(results))] <- paste0(unit, c("Pre", "Post"))
    }

    cat("\nTariff simulation results under '",class(object),"' demand:\n\n",sep="")

    old <- options(width = 110, scipen = 999)
    on.exit(options(old))
    print(format(results, digits = digits), row.names = FALSE)
    if (market) {
      cat("Total producer profit change ($) ", format(welfare$total, digits = digits), "\n", sep = "")
    }
    .trade_summary_notes(object, market, levels, revenue, parameters, digits)
    invisible(results)
  })
