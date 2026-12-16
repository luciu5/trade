#'@title Additional methods for TariffCournot Class
#'@description Producer Surplus methods for the \code{TariffBertrand} and \code{TariffCournot} classes
#' @name TariffCournot-methods
#' @param object an instance of class \code{TariffCournot}
#' @param preMerger when TRUE, computes result  under the existing tariff regime. When FALSE, calculates
#' tariffs under the new tariff regime. Default is TRUE.
#' @param market when TRUE, computes market-wide results. When FALSE, calculates
#' plant-specific results.
#' @return \code{calcSlopes} return a TariffCournot object containing estimated slopes. \code{CalcQuantities} returns
#' a matrix of equilbrium quantities under either the current or new tariff.
#' \code{calcMC} reports physical marginal production cost, without artificial
#' capacity or nonnegativity penalties. Constraints enter the quantity solver.
#'@include TariffClasses.R
NULL
#' @rdname TariffCournot-methods
#' @export
setMethod("calcMC", "TariffCournot", function(object, preMerger = TRUE) {
  quantity <- if (preMerger) object@quantityPre else object@quantityPost
  mcfun <- if (preMerger) object@mcfunPre else object@mcfunPost
  ## Capacity and nonnegativity are constraints in calcQuantities, not
  ## artificial additions to physical production cost (especially at q=0).
  mc <- vapply(seq_len(nrow(quantity)), function(i) mcfun[[i]](quantity[i, ]),
               numeric(1))
  if (!preMerger) mc <- mc * (1 + object@mcDelta)
  stats::setNames(mc, object@labels[[1L]])
})

# Capture only the fitted parameter, not the optimizer or its input market.
.cournot_cost_function <- function(parameter, linear, variable = FALSE) {
  force(parameter)
  if (linear) {
    if (variable) function(q, mcparm = parameter) sum(q, na.rm = TRUE)^2 / (2 * mcparm)
    else function(q, mcparm = parameter) sum(q, na.rm = TRUE) / mcparm
  } else {
    if (variable) function(q, mcparm = parameter) sum(q, na.rm = TRUE) * mcparm
    else function(q, mcparm = parameter) mcparm
  }
}

# Inspect once before iteration. Only closures from our own factory qualify.
# Old serialized fits and arbitrary user-supplied functions stay callable.
.cournot_mc_evaluator <- function(functions) {
  standard <- vapply(functions, function(fun) {
    env <- environment(fun)
    !is.null(env) && !identical(env, emptyenv()) &&
      identical(parent.env(env), environment(.cournot_cost_function)) &&
      exists("parameter", env, inherits = FALSE) && exists("linear", env, inherits = FALSE) &&
      identical(body(fun), body(.cournot_cost_function(env$parameter, env$linear))) &&
      identical(formals(fun), formals(.cournot_cost_function(env$parameter, env$linear)))
  }, logical(1))
  if (!all(standard)) {
    return(function(q) vapply(seq_len(nrow(q)), function(i) functions[[i]](q[i, ]), numeric(1)))
  }
  parameter <- vapply(functions, function(f) environment(f)$parameter, numeric(1))
  linear <- vapply(functions, function(f) environment(f)$linear, logical(1))
  function(q) {
    mc <- parameter
    mc[linear] <- rowSums(q, na.rm = TRUE)[linear] / parameter[linear]
    mc
  }
}

.cournot_controls <- function(control, start) {
  # L-BFGS-B expresses its relative stopping criterion in machine epsilons.
  if (!is.null(control$reltol)) {
    if (is.null(control$factr)) control$factr <- control$reltol / .Machine$double.eps
    control$reltol <- NULL
  }
  defaults <- list(parscale = ifelse(start == 0, 1, abs(start)),
                   ndeps = rep(1e-6, length(start)), pgtol = 1e-6, maxit = 1000L)
  utils::modifyList(defaults, control)
}

#' @rdname TariffCournot-methods
#' @export
setMethod("calcSlopes", "TariffCournot", function(object) {
  p <- object@prices
  q <- object@quantities
  q[is.na(q)] <- 0
  active <- object@productsPre
  total <- colSums(q)
  output <- rowSums(q)
  free <- output < object@capacitiesPre
  linear <- object@demand == "linear"
  linear_cost <- object@cost == "linear"
  estimate <- !length(object@mcfunPre)
  retention <- .tariff_retention(object@tariffPre)
  net <- sweep(retention, 2L, p, "*")
  observed <- net * (1 - object@margins)
  observed[!active] <- NA_real_
  elasticity <- object@mktElast
  if (any(!is.finite(total) | total <= 0) ||
      any(!is.na(elasticity) & (!is.finite(elasticity) | elasticity >= 0))) {
    stop("Cournot calibration requires positive product totals and negative market elasticities")
  }

  # Each column is a product. Internalized marginal revenue uses the
  # retention of each commonly owned plant supplying that product.
  weighted <- crossprod(object@ownerPre, q * retention)
  exposure <- weighted / retention
  derivative <- -sweep(object@margins / exposure, 2L, p, "*")
  derivative[!active | !is.finite(derivative)] <- NA_real_
  elasticity_start <- p / (total * elasticity)
  missing <- is.na(derivative) & active
  derivative[missing] <- rep(elasticity_start, each = nrow(q))[missing]
  dp <- colMeans(derivative, na.rm = TRUE)
  if (any(!is.finite(dp) | dp >= 0)) {
    stop("Could not identify a negative Cournot demand slope for each product")
  }
  slope <- ifelse(linear, dp, dp * total / p)
  intercept <- ifelse(linear, p - dp * total, log(p) - slope * log(total))
  start <- c(intercept, slope)
  lower <- c(ifelse(linear, 0, -Inf), rep(-Inf, ncol(q)))
  upper <- c(rep(Inf, ncol(q)), -abs(slope) * sqrt(.Machine$double.eps))

  if (estimate) {
    implied <- net + sweep(weighted, 2L, dp, "*")
    implied[!active] <- NA_real_
    mc <- rowMeans(observed, na.rm = TRUE)
    absent <- is.na(mc)
    mc[absent] <- rowMeans(implied, na.rm = TRUE)[absent]
    parameter <- ifelse(linear_cost, output / mc, mc)
    if (any(!is.finite(parameter) | parameter <= 0)) {
      stop("Could not identify a positive cost parameter for each Cournot plant")
    }
    start <- c(parameter, start)
    lower <- c(parameter * sqrt(.Machine$double.eps), lower)
    upper <- c(rep(Inf, nrow(q)), upper)
  } else {
    mc <- vapply(seq_len(nrow(q)), function(i) object@mcfunPre[[i]](q[i, ]), numeric(1))
  }

  plants <- if (estimate) seq_len(nrow(q)) else integer()
  products <- length(plants) + seq_len(ncol(q))
  slopes <- products + ncol(q)
  objective <- function(theta) {
    if (estimate) {
      parameter <- theta[plants]
      mc <- ifelse(linear_cost, output / parameter, parameter)
    }
    a <- theta[products]
    b <- theta[slopes]
    price <- a + b * total
    price[!linear] <- exp(a[!linear] + b[!linear] * log(total[!linear]))
    partial <- ifelse(linear, b, price * b / total)
    mr <- sweep(retention, 2L, price, "*") + sweep(weighted, 2L, partial, "*")
    foc <- sweep(mr, 1L, mc, "/") - 1
    corner <- active & q == 0
    foc[corner] <- pmax(0, foc[corner])
    foc[!active] <- NA_real_
    residuals <- c(foc[free, , drop = FALSE], price / p - 1,
                   p / (elasticity * partial * total) - 1)
    if (estimate) residuals <- c(residuals, sweep(1 / observed, 1L, mc, "*") - 1)
    sum((10 * residuals)^2, na.rm = TRUE)
  }

  fit <- stats::optim(start, objective, method = "L-BFGS-B",
                      lower = lower, upper = upper,
                      control = .cournot_controls(object@control.slopes, start))
  if (fit$convergence != 0L || !is.finite(fit$value) || any(!is.finite(fit$par))) {
    stop(sprintf("Cournot calibration failed (code %d): %s", fit$convergence,
                 if (is.null(fit$message)) "non-finite fit" else fit$message))
  }
  if (estimate) {
    parameters <- stats::setNames(fit$par[plants], object@labels[[1L]])
    object@mcfunPre <- Map(.cournot_cost_function, parameters, linear_cost)
    if (!length(object@vcfunPre)) {
      object@vcfunPre <- Map(.cournot_cost_function, parameters, linear_cost, TRUE)
    }
  }
  if (!length(object@mcfunPost)) object@mcfunPost <- object@mcfunPre
  if (!length(object@vcfunPost)) object@vcfunPost <- object@vcfunPre
  object@intercepts <- unname(fit$par[products])
  object@slopes <- unname(fit$par[slopes])
  object
})

#' @rdname TariffCournot-methods
#' @export
setMethod(
  f= "calcQuantities",
  signature= "TariffCournot",
  definition=function(object,preMerger=TRUE,market=FALSE){

    promotion <- attr(object, "trade_promotion", exact = TRUE)
    if (preMerger && !is.null(promotion)) {
      if (market) return(sum(object@quantityPre, na.rm = TRUE))
      return(object@quantityPre)
    }

    slopes <- object@slopes
    intercepts <- object@intercepts
    quantityStart <- object@quantityStart

    if(preMerger){
      if(market) return(sum(object@quantityPre, na.rm=TRUE))
      owner <- object@ownerPre
      productMask <- object@productsPre
      cap <- object@capacitiesPre
      tariff <- object@tariffPre
      mcfun <- object@mcfunPre
    }
    else{
      if(market) return(sum(object@quantityPost, na.rm=TRUE))
      owner <- object@ownerPost
      productMask <- object@productsPost
      cap <- object@capacitiesPost
      tariff <- object@tariffPost
      mcfun <- object@mcfunPost
    }

    retention <- .tariff_retention(tariff)
    marginal_cost <- .cournot_mc_evaluator(mcfun)
    nplants <- nrow(productMask)
    nprods <- ncol(productMask)
    linearDemand <- rep(object@demand, length.out = nprods) == "linear"
    available <- which(as.vector(productMask) &
                         rep(cap > 0, times = nprods))
    if (!length(available)) {
      quantEst <- matrix(0, nrow=nplants, ncol=nprods,
                         dimnames=object@labels)
      return(quantEst)
    }

    start <- matrix(as.numeric(quantityStart), nrow=nplants, ncol=nprods)
    start[!productMask | !is.finite(start) | start < 0] <- 0
    for (i in seq_len(nplants)) {
      if (is.finite(cap[i]) && sum(start[i, ]) > cap[i] && sum(start[i, ]) > 0) {
        start[i, ] <- start[i, ] * cap[i] / sum(start[i, ])
      }
    }
    start <- as.vector(start)
    active <- available[start[available] > 0]
    if (!length(active)) active <- available
    binding <- integer()
    latest <- NULL
    latestActive <- integer()
    failed <- FALSE
    maxIterations <- max(20L, 6L * length(available))
    quantityTolerance <- 1e-9
    kktTolerance <- 1e-7

    evaluate <- function(activeQuantities) {
      quantity <- matrix(0, nrow=nplants, ncol=nprods)
      quantity[active] <- activeQuantities
      marketQuantity <- colSums(quantity)
      safeQuantity <- pmax(marketQuantity, .Machine$double.eps)
      price <- ifelse(linearDemand, intercepts + slopes * marketQuantity,
                      exp(intercepts) * safeQuantity^slopes)
      partial <- ifelse(linearDemand, slopes,
                        exp(intercepts) * slopes * safeQuantity^(slopes - 1))

      netPrice <- matrix(price, nrow=nplants, ncol=nprods, byrow=TRUE) *
        retention
      marginalRevenue <- (t(quantity * retention) * partial) %*% owner +
        t(netPrice)
      gradient <- t(marginalRevenue)
      mc <- marginal_cost(quantity)
      if (!preMerger) mc <- mc * (1 + object@mcDelta)
      gradient <- sweep(gradient, 1L, mc, "-")

      ## A log-linear inverse demand curve has unbounded marginal revenue at
      ## zero aggregate output, so a supplied plant with available capacity
      ## cannot satisfy the zero-output KKT condition there.
      if (any(!linearDemand)) {
        zeroMarket <- !linearDemand & marketQuantity <= 0
        if (any(zeroMarket)) {
          gradient[, zeroMarket] <- Inf
        }
      }
      list(quantity = quantity, gradient = gradient, mc = mc,
           price = price, marketQuantity = marketQuantity)
    }

    lastState <- NULL
    for (iteration in seq_len(maxIterations)) {
      ## A repeated active set signals a numerical cycle; return the best
      ## feasible set found and surface the solver status below.
      state <- paste0(paste(sort(active), collapse = "."), "/",
                      paste(sort(binding), collapse = "."))
      if (!is.null(lastState) && identical(state, lastState)) break
      lastState <- state

      if (!length(active)) {
        atZero <- evaluate(numeric())
        gains <- atZero$gradient[available]
        if (!any(gains > kktTolerance, na.rm = TRUE)) {
          latest <- NULL
          latestActive <- integer()
          break
        }
        active <- available[which.max(gains)]
        next
      }

      plantOf <- ((active - 1L) %% nplants) + 1L
      if (length(binding) && !any(plantOf %in% binding)) binding <- integer()
      initialQ <- start[active]
      initialQ[!is.finite(initialQ) | initialQ <= 0] <- 1e-3
      initial <- c(initialQ, rep(0, length(binding)))

      residual <- function(candidate) {
        nactive <- length(active)
        q <- candidate[seq_len(nactive)]
        evaluated <- evaluate(q)
        stationarity <- evaluated$gradient[active]
        lambda <- numeric(nplants)
        if (length(binding)) {
          lambda[binding] <- candidate[nactive + seq_along(binding)]
        }
        stationarity <- stationarity - lambda[plantOf]
        netPrice <- matrix(evaluated$price, nrow=nplants, ncol=nprods,
                           byrow=TRUE) * retention
        scale <- pmax(1, abs(evaluated$mc[plantOf]),
                      abs(netPrice[active]))
        stationarity <- stationarity / scale
        if (!length(binding)) return(stationarity)
        capacity <- rowSums(evaluated$quantity)[binding] - cap[binding]
        c(stationarity, capacity / pmax(1, abs(cap[binding])))
      }

      solved <- tryCatch(
        BB::BBsolve(initial, residual, quiet=TRUE,
                    control=object@control.equ),
        error=function(e) {
          failed <<- TRUE
          NULL
        }
      )
      if (is.null(solved) || length(solved$par) != length(initial) ||
          any(!is.finite(solved$par))) break
      latest <- solved
      latestActive <- active
      if (solved$convergence != 0) failed <- TRUE

      nactive <- length(active)
      qhat <- solved$par[seq_len(nactive)]
      if (any(qhat <= quantityTolerance)) {
        drop <- which.min(qhat)
        active <- active[-drop]
        binding <- binding[binding %in% (((active - 1L) %% nplants) + 1L)]
        next
      }

      evaluated <- evaluate(qhat)
      plantQuantity <- rowSums(evaluated$quantity)
      overflow <- which(is.finite(cap) & plantQuantity >
                          cap + 1e-8 * pmax(1, abs(cap)) &
                          !(seq_len(nplants) %in% binding))
      if (length(overflow)) {
        binding <- c(binding, overflow[which.max(plantQuantity[overflow] - cap[overflow])])
        next
      }

      if (length(binding)) {
        lambda <- solved$par[nactive + seq_along(binding)]
        if (any(lambda < -kktTolerance)) {
          binding <- binding[-which.min(lambda)]
          next
        }
      } else {
        lambda <- numeric()
      }
      lambdaByPlant <- numeric(nplants)
      if (length(binding)) lambdaByPlant[binding] <- lambda

      inactive <- setdiff(available, active)
      if (length(inactive)) {
        inactiveRows <- ((inactive - 1L) %% nplants) + 1L
        gains <- evaluated$gradient[inactive] - lambdaByPlant[inactiveRows]
        if (any(gains > kktTolerance, na.rm=TRUE)) {
          active <- c(active, inactive[which.max(gains)])
          next
        }
      }

      ## The active FOCs, inactive KKT inequalities, and plant capacity
      ## multipliers now agree to solver tolerance.
      break
    }

    quantity <- matrix(0, nrow=nplants, ncol=nprods)
    if (!is.null(latest) && length(latestActive)) {
      qhat <- latest$par[seq_along(latestActive)]
      quantity[latestActive] <- pmax(0, qhat)
    }
    quantEst <- quantity
    dimnames(quantEst) <- object@labels

    ## Never turn an unconverged root into a reported equilibrium by clipping
    ## negative output. Audit physical feasibility and KKT conditions at the
    ## actual returned quantities, including inactive products and capacities.
    active <- available
    audit <- evaluate(quantity[available])
    plantTotals <- rowSums(quantity)
    shadow <- numeric(nplants)
    for (i in seq_len(nplants)) {
      positive <- productMask[i, ] & quantity[i, ] > quantityTolerance
      if (is.finite(cap[i]) && abs(plantTotals[i] - cap[i]) <=
          1e-7 * max(1, abs(cap[i])) && any(positive)) {
        shadow[i] <- max(0, mean(audit$gradient[i, positive]))
      }
    }
    reduced <- sweep(audit$gradient, 1L, shadow, "-")
    scale <- pmax(1, abs(audit$mc),
                   abs(matrix(audit$price, nplants, nprods, byrow = TRUE) * retention))
    residual <- ifelse(quantity > quantityTolerance, abs(reduced), pmax(0, reduced)) / scale
    if (any(!is.finite(quantity)) ||
        any(plantTotals > cap + 1e-7 * pmax(1, abs(cap))) ||
        any(!is.finite(residual[available])) ||
        any(residual[available] > 1e-5)) {
      stop("'calcQuantities' failed to find a feasible Cournot equilibrium satisfying the KKT conditions")
    }

    if (failed) {
      warning("'calcQuantities' nonlinear solver may not have successfully converged.")
    }
    quantEst
  })


