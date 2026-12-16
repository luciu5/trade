# Tariffs are fractions of consumer prices. Only the accounting boundary
# converts effective costs back to physical costs for differentiated games.
.tariff_retention <- function(tau) 1 - tau
.tariff_physical_cost <- function(kappa, tau) kappa * .tariff_retention(tau)
.tariff_effective_cost <- function(cost, tau) cost / .tariff_retention(tau)

.tariff_receipts <- function(price, quantity, tau) {
  # Plant quantities have one column per price. Never recycle prices down rows.
  gross <- if (is.matrix(quantity)) sweep(quantity, 2L, price, "*") else price * quantity
  gross[which(quantity == 0)] <- 0
  list(gross_revenue = gross, net_revenue = .tariff_retention(tau) * gross,
       government_revenue = tau * gross)
}

.tariff_product_accounts <- function(price, quantity, tau, physical_cost) {
  receipts <- .tariff_receipts(price, quantity, tau)
  retained <- .tariff_retention(tau) * price
  unit <- retained - physical_cost
  profit <- receipts$net_revenue - physical_cost * quantity
  # An entrant or exited product can have a missing price or cost in one stage.
  profit[which(quantity == 0)] <- 0
  receipts$producer_profit <- profit
  receipts$physical_unit_profit <- unit
  receipts$net_margin <- ifelse(receipts$net_revenue == 0, NA_real_, unit / retained)
  receipts
}

.legacy_tariff_accounts <- function(object, preMerger) {
  price <- if (preMerger) object@pricePre else object@pricePost
  tau <- if (preMerger) object@tariffPre else object@tariffPost
  if (is(object, "TariffCournot")) {
    q <- if (preMerger) object@quantityPre else object@quantityPost
    accounts <- .tariff_receipts(price, q, tau)
    # Costs are incurred jointly by all products of the plant.
    accounts$producer_profit <- rowSums(accounts$net_revenue, na.rm = TRUE) -
      calcVC(object, preMerger = preMerger)
    names(accounts$producer_profit) <- object@labels[[1L]]
  } else {
    kappa <- if (preMerger) object@mcPre else object@mcPost
    q <- calcQuantities(object, preMerger)
    if (all(is.na(q))) {
      warning("'calcQuantities' yielded all NAs. Using 'calcShares' instead")
      q <- calcShares(object, preMerger, revenue = FALSE)
    }
    if (!preMerger) q[!object@subset] <- 0
    accounts <- .tariff_product_accounts(price, q, tau, .tariff_physical_cost(kappa, tau))
    names(accounts$producer_profit) <- object@labels
  }
  accounts
}

.tariff_changes <- function(pre, post) {
  list(profit = post$producer_profit - pre$producer_profit,
       government = sum(post$government_revenue) - sum(pre$government_revenue))
}

.legacy_tariff_welfare <- function(object) {
  delta <- .tariff_changes(.legacy_tariff_accounts(object, TRUE),
                           .legacy_tariff_accounts(object, FALSE))
  taxed <- object@tariffPre > 0 | object@tariffPost > 0
  domestic <- !taxed
  if (is.matrix(taxed)) {
    supplied <- object@productsPre | object@productsPost
    taxed <- (object@productsPre & object@tariffPre > 0) |
      (object@productsPost & object@tariffPost > 0)
    domestic <- rowSums(!taxed & supplied) > 0
    taxed <- rowSums(taxed & supplied) > 0
  }
  # A shared plant cost cannot be allocated between product groups from
  # observed totals. Aggregate welfare remains identified.
  mixed <- any(domestic & taxed)
  list(domestic = if (mixed) NA_real_ else sum(delta$profit[domestic]),
       foreign = if (mixed) NA_real_ else sum(delta$profit[taxed]),
       total = sum(delta$profit), government = delta$government,
       cv = tryCatch(sum(CV(object)), error = function(e) NA_real_))
}
