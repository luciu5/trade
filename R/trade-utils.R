.normalize_tariff <- function(tariff, n, name) {
  if (!is.numeric(tariff) || !is.null(dim(tariff)) || any(is.nan(tariff))) {
    stop("'", name, "' must be a finite numeric tariff vector")
  }
  if(length(tariff) != n){
    stop("'", name, "' must be a length-k vector")
  }

  tariff[is.na(tariff)] <- 0

  if(any(!is.finite(tariff)) || any(tariff >= 1)){
    stop("'", name, "' must be finite and less than 1")
  }

  tariff
}

.normalize_tariff_matrix <- function(tariff, dims, name) {
  if (!is.numeric(tariff) || !is.matrix(tariff) ||
      !identical(dim(tariff), as.integer(dims)) || any(is.nan(tariff))) {
    stop("'", name, "' must be a numeric matrix matching the fitted quantities")
  }
  tariff[is.na(tariff)] <- 0
  if (any(!is.finite(tariff)) || any(tariff >= 1)) {
    stop("'", name, "' must be finite and less than 1")
  }
  tariff
}

.set_tariff_retention <- function(object) {
  antitrust::setRetention(object, retentionPre = .tariff_retention(object@tariffPre),
                         retentionPost = .tariff_retention(object@tariffPost))
}

## Attaching baseline policy may rescale a whole firm's payoff but cannot
## change its relative product weights without changing the fitted game.
.trade_check_baseline_retention <- function(model, retention, owner = NULL) {
  original <- antitrust::getRetention(model, preMerger = TRUE)
  if (is.null(owner)) owner <- model@ownerPre
  n <- length(retention)
  owner <- .owner_to_matrix(owner, n, "baseline ownership is not valid")
  log_ratio <- log(retention) - log(original)
  linked <- which(owner != 0, arr.ind = TRUE)
  if (nrow(linked) && any(abs(log_ratio[linked[, 1L]] -
                              log_ratio[linked[, 2L]]) > 1e-10)) {
    .trade_game_error(
      "trade_tariff_incompatible_baseline",
      paste("baseline tariffs are incompatible with the source fitted retention;",
            "calibrate a retention-aware baseline or simulate the tariff change",
            "from the existing baseline instead of attaching it during promotion")
    )
  }
  invisible(TRUE)
}

.normalize_quota <- function(quota, n, name) {
  # rep(NA, n) is logical, and historically denotes no limits.
  if (is.logical(quota) && is.null(dim(quota)) && all(is.na(quota))) {
    quota <- as.numeric(quota)
  }
  if (!is.numeric(quota) || !is.null(dim(quota)) || length(quota) != n) {
    stop("'", name, "' must be a numeric length-k vector")
  }
  if (any(is.nan(quota)) || any(quota < 0, na.rm = TRUE)) {
    stop("'", name, "' must be non-negative, with Inf representing no quota")
  }
  quota[is.na(quota)] <- Inf
  quota
}

.quota_capacity <- function(quota, quantities) {
  finite <- is.finite(quota)
  capacity <- quantities
  capacity[!finite] <- Inf
  capacity[finite] <- quota[finite] * quantities[finite]
  capacity
}

.owner_to_matrix <- function(owner, n, message) {
  if(missing(owner) || is.null(owner)){
    stop(message)
  }

  if(is.matrix(owner)){
    if(!isTRUE(all.equal(dim(owner), c(n,n)))){
      stop(message)
    }
    return(owner)
  }

  if (!is.atomic(owner) || !is.null(dim(owner)) || length(owner) != n || anyNA(owner)) {
    stop(message)
  }
  ids <- match(owner, unique(owner))
  matrix(as.numeric(outer(ids, ids, "==")), n, n)
}

.tariff_mc_delta <- function(tariffPre, tariffPost) {
  (tariffPost - tariffPre) / .tariff_retention(tariffPost)
}

# Only compare stages of the same newly constructed market. A sequential
# simulation can change demand even if the policy vectors are identical.
.trade_same_stages <- function(model) {
  if (!isTRUE(all(model@subset)) || !isTRUE(all(model@mcDelta == 0)) ||
      !identical(model@ownerPre, model@ownerPost)) return(FALSE)
  slots <- methods::slotNames(model)
  paired <- c("tariff", "quota", "capacities", "products", "bargpower",
              "mcfun", "vcfun", "mc")
  for (field in paired) {
    pre <- paste0(field, "Pre")
    if (pre %in% slots &&
        !identical(methods::slot(model, pre), methods::slot(model, paste0(field, "Post")))) {
      return(FALSE)
    }
  }
  TRUE
}

# Constructors normalize ownership before building the model. Forward missing
# controls unchanged so class defaults still govern both solvers.
.trade_calibrate_model <- function(model, control.slopes, control.equ) {
  if (!missing(control.slopes)) model@control.slopes <- control.slopes
  if (!missing(control.equ)) model@control.equ <- control.equ
  if (.trade_has_slot(model, "tariffPre") && !is(model, "TariffCournot")) {
    model <- .set_tariff_retention(model)
  }
  calcSlopes(model)
}

.trade_solve_prices <- function(model, ..., post_subset = NULL, reuse = TRUE) {
  model@mcPre <- calcMC(model, preMerger = TRUE)
  # The auction cost routine expects an additive change.
  if (is(model, "Tariff2ndLogit")) model@mcDelta <- model@mcPre * model@mcDelta
  model@mcPost <- calcMC(model, preMerger = FALSE)

  model@pricePre <- calcPrices(model, preMerger = TRUE, ...)
  model@pricePost <- if (isTRUE(reuse) && !is(model, "TariffAIDS") &&
                         !is(model, "Tariff2ndLogit") && .trade_same_stages(model)) {
    model@pricePre
  } else if (is.null(post_subset)) {
    calcPrices(model, preMerger = FALSE, ...)
  } else {
    calcPrices(model, preMerger = FALSE, subset = post_subset, ...)
  }
  model
}
