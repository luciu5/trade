#' @include TariffGameFit.R
NULL

.trade_game_unpack_counterfactual <- function(value) {
  if (!methods::is(value, "Counterfactual")) return(NULL)
  if (length(value@steps) != 1L) {
    .trade_game_error("trade_tariff_multiple_steps",
                      "internal one-step adapter requires one counterfactual step")
  }
  changes <- value@steps[[1L]]@changes
  supported <- c("ownership", "costs", "exit", "tariff", "leader", "core")
  bad <- setdiff(names(changes), supported)
  if (length(bad)) {
    .trade_game_error("trade_tariff_unsupported_counterfactual",
                      paste("unsupported counterfactual field(s):", paste(bad, collapse = ", ")))
  }
  list(
    tariffPost = changes$tariff,
    ownerPost = changes$ownership,
    mcDelta = changes$costs,
    subset = changes$exit,
    leadersPost = changes$leader,
    corePost = changes$core
  )
}

.trade_game_simulate_native <- function(state, model, owner, leaders, core,
                                        delta, subset, priceStart, retention) {
  source <- state$source_model
  if (!is.null(priceStart) && .trade_has_slot(source, "priceStart")) {
    if (length(priceStart) != length(state$labels) ||
        any(!is.finite(priceStart)) || any(priceStart <= 0)) {
      .trade_game_error("trade_tariff_invalid_price_start",
                        "'priceStart' must be finite and positive with one value per product")
    }
    source@priceStart <- as.numeric(priceStart)
  }
  if (methods::is(source, "StackelbergLogit") || methods::is(source, "StackelbergCES")) {
    coordination::stackelberg_simulate(
      source, ownerPost = owner, leadersPost = leaders,
      mcDelta = as.numeric(delta), subset = subset,
      revenueRetentionPost = as.numeric(retention)
    )
  } else {
    coordination::core_fringe_simulate(
      source, ownerPost = owner, corePost = core,
      mcDelta = as.numeric(delta), subset = subset,
      revenueRetentionPost = as.numeric(retention)
    )
  }
}

.trade_game_simulate_ordinary <- function(state, owner, delta, subset, priceStart,
                                          retention) {
  if (is.null(state$source_fit)) {
    .trade_game_error("trade_tariff_invalid_source", "ordinary tariff reuse is missing its original source fit")
  }
  ## antitrust owns cost-state interpretation and all ordinary equilibrium
  ## equations.  Passing the immutable source fit prevents cumulative tariff
  ## ratios from entering a repeated scenario.  Auction2ndLogit is the one
  ## registered ordinary model whose mcDelta is an additive physical-cost
  ## level. Retention itself supplies the effective-cost tariff adjustment.
  cost_delta <- as.numeric(delta)
  if (methods::is(state$source_model, "Auction2ndLogit")) {
    cost_delta <- as.numeric(state$cPre) * cost_delta
  }
  args <- list(state$source_fit, owner, mcDelta = cost_delta, subset = subset,
               revenueRetentionPost = as.numeric(retention))
  if (!is.null(priceStart)) args$priceStart <- priceStart
  result <- try(do.call(antitrust::simulate, args), silent = TRUE)
  if (inherits(result, "try-error")) {
    .trade_game_error("trade_tariff_simulation_failed",
                      conditionMessage(attr(result, "condition") %||%
                                       simpleError(as.character(result))))
  }
  if (methods::is(result, "AntitrustFit")) result@model else result
}

.trade_game_simulate <- function(object, tariffPost = NULL, quotaPost = NULL,
                                 ownerPost = NULL, leadersPost = NULL,
                                 corePost = NULL, mcDelta = NULL, subset = NULL,
                                 priceStart = NULL, ...) {
  if (!is.null(quotaPost)) {
    .trade_game_error("trade_tariff_unsupported_policy",
                      "TariffGameFit does not support quotaPost")
  }
  extra <- list(...)
  if (length(extra)) {
    .trade_game_error("trade_tariff_invalid_simulation",
                      paste("unsupported simulation argument(s):", paste(names(extra), collapse = ", ")))
  }
  if (methods::is(tariffPost, "Counterfactual")) {
    validate_counterfactual(object, tariffPost)
    environment_change <- any(vapply(tariffPost@steps, function(x)
      any(c("entry", "quality", "combine") %in% names(x@changes)), logical(1)))
    if (length(tariffPost@steps) > 1L || environment_change) {
      supplied <- c(if (!is.null(ownerPost)) "ownerPost",
                    if (!is.null(leadersPost)) "leadersPost",
                    if (!is.null(corePost)) "corePost",
                    if (!is.null(mcDelta)) "mcDelta",
                    if (!is.null(subset)) "subset",
                    if (!is.null(priceStart)) "priceStart")
      if (length(supplied)) {
        .trade_game_error("trade_tariff_invalid_simulation",
          paste("cannot combine a Counterfactual with:", paste(supplied, collapse = ", ")))
      }
      return(.trade_game_path(object, tariffPost))
    }
  }
  cf <- .trade_game_unpack_counterfactual(tariffPost)
  if (!is.null(cf)) {
    conflicts <- c(if (!is.null(ownerPost)) "ownerPost",
                   if (!is.null(leadersPost)) "leadersPost",
                   if (!is.null(corePost)) "corePost",
                   if (!is.null(mcDelta)) "mcDelta",
                   if (!is.null(subset)) "subset")
    if (length(conflicts)) {
      .trade_game_error("trade_tariff_invalid_simulation",
                        paste("cannot combine a Counterfactual with:", paste(conflicts, collapse = ", ")))
    }
    tariffPost <- cf$tariffPost; ownerPost <- cf$ownerPost
    mcDelta <- cf$mcDelta; subset <- cf$subset
    leadersPost <- cf$leadersPost; corePost <- cf$corePost
  }

  state <- object@tariff_state
  n <- length(state$labels)
  tau <- .trade_game_normalize_tariff(
    if (is.null(tariffPost)) state$tariffPost else tariffPost,
    n, state$labels, "tariffPost"
  )
  subset <- if (is.null(subset)) state$subsetPost else subset
  if (!is.logical(subset) || length(subset) != n || anyNA(subset) || !any(subset)) {
    if (is.numeric(subset) || is.character(subset)) {
      subset <- .counterfactual_subset(subset, n, state$labels)
    } else {
      .trade_game_error("trade_tariff_invalid_subset",
                        "'subset' must retain at least one product")
    }
  }
  owner <- .trade_game_normalize_owner(ownerPost, state$ownerPost, state$labels, subset)
  owner_changed <- !identical(owner, state$ownerPost)
  delta_physical <- .trade_game_normalize_delta(
    if (is.null(mcDelta)) state$mcDeltaPhysical else mcDelta,
    n, state$labels
  )
  ## The native second-score mechanism has no dominant portfolio-selection
  ## rule under different retentions within one bidder. Other games use
  ## product-level retained-profit equations in the upstream simulators.
  if (identical(object@spec$conduct, "auction2nd")) {
    .trade_game_uniform_tariff(tau[subset], owner[subset], "auction post-policy")
  }

  native_fit <- .trade_game_native_fit(object)
  is_stack <- .trade_game_is_stack(object)
  is_core <- .trade_game_is_core(object)
  if (!native_fit && (!is.null(leadersPost) || !is.null(corePost))) {
    .trade_game_error("trade_tariff_invalid_roles",
                      "leadersPost/corePost are only meaningful for native coordination games")
  }
  if (native_fit && is_stack && !is.null(corePost)) {
    .trade_game_error("trade_tariff_invalid_roles",
                      "corePost is only meaningful for CoreFringe games")
  }
  if (native_fit && is_core && !is.null(leadersPost)) {
    .trade_game_error("trade_tariff_invalid_roles",
                      "leadersPost is only meaningful for Stackelberg games")
  }
  roles_pre <- state$leadersPre
  cores_pre <- state$corePre
  leaders <- if (is.null(leadersPost)) {
    if (owner_changed && is_stack) {
      .trade_game_error("trade_tariff_roles_required",
                        "leadersPost must be supplied when ownership changes")
    }
    state$leadersPost
  } else as.character(leadersPost)
  core <- if (is.null(corePost)) {
    if (owner_changed && is_core) {
      .trade_game_error("trade_tariff_roles_required",
                        "corePost must be supplied when ownership changes")
    }
    state$corePost
  } else as.character(corePost)
  if (native_fit) {
    valid_firms <- unique(owner[subset])
    if (length(leaders) && anyDuplicated(leaders)) {
      .trade_game_error("trade_tariff_invalid_roles",
                        "leadersPost must contain unique firm IDs")
    }
    if (length(core) && anyDuplicated(core)) {
      .trade_game_error("trade_tariff_invalid_roles",
                        "corePost must contain unique firm IDs")
    }
    if (length(leaders) && any(!leaders %in% valid_firms)) {
      .trade_game_error("trade_tariff_invalid_roles",
                        "leadersPost contains a firm absent from active post ownership")
    }
    if (length(core) && any(!core %in% valid_firms)) {
      .trade_game_error("trade_tariff_invalid_roles",
                        "corePost contains a firm absent from active post ownership")
    }
  }

  cpost <- state$cPre * (1 + delta_physical)
  rpost <- .tariff_retention(tau)
  kpost <- .tariff_effective_cost(cpost, tau)
  if (any(!is.finite(cpost) | cpost <= 0) || any(!is.finite(kpost) | kpost <= 0)) {
    .trade_game_error("trade_tariff_invalid_cost_state",
                      "post physical and effective costs must be finite and positive")
  }
  delta_effective <- kpost / state$kappaPre - 1

  unchanged <- !isTRUE(state$environment_changed) && identical(tau, state$tariffPost) &&
    identical(owner, state$ownerPost) && identical(subset, state$subsetPost) &&
    identical(leaders, state$leadersPost) &&
    identical(core, state$corePost) &&
    all(abs(kpost - state$kappaPost) <= 1e-12)
  result_model <- if (unchanged) {
    object@model
  } else if (native_fit) {
    .trade_game_simulate_native(state, object@model, owner, leaders, core,
                                delta_effective, subset, priceStart, rpost)
  } else {
    .trade_game_simulate_ordinary(state, owner, delta_physical, subset, priceStart,
                                  rpost)
  }
  ## Public simulators may reconstruct a new model and drop package-neutral
  ## provenance attributes.  Carry the immutable source model's attributes
  ## forward when available; wrapper attributes are copied separately below.
  if (!unchanged) {
    result_model <- .trade_promotion_copy_attributes(state$source_model, result_model)
    result_model <- antitrust::setRetention(result_model,
      retentionPre = state$retentionPre, retentionPost = rpost)
  }

  result_state <- state
  result_state$tariffPost <- tau
  result_state$retentionPost <- rpost
  result_state$kappaPost <- stats::setNames(kpost, state$labels)
  result_state$effective_cost_post <- result_state$kappaPost
  result_state$cPost <- stats::setNames(cpost, state$labels)
  result_state$physical_cost_post <- result_state$cPost
  result_state$ownerPost <- owner
  result_state$leadersPost <- leaders
  result_state$corePost <- core
  result_state$subsetPost <- subset
  result_state$mcDeltaPhysical <- delta_physical
  result_state$mcDeltaEffective <- delta_effective
  result_state$promotion_solves <- 0L
  result_state$environment_changed <- FALSE
  .trade_game_new_fit(object, result_model, result_state, object@spec,
                      route = if (unchanged) "tariff_reuse_unchanged" else "tariff_reuse_simulate",
                      source_fit = object@source_fit)
}

#' @rdname trade-architecture
#' @export
setMethod("simulate", "TariffGameFit", function(object, tariffPost = NULL,
                                                   quotaPost = NULL, ownerPost = NULL,
                                                   leadersPost = NULL, corePost = NULL,
                                                   mcDelta = NULL, subset = NULL,
                                                   priceStart = NULL, ...) {
  .trade_game_simulate(object, tariffPost = tariffPost, quotaPost = quotaPost,
                       ownerPost = ownerPost, leadersPost = leadersPost,
                       corePost = corePost, mcDelta = mcDelta, subset = subset,
                       priceStart = priceStart, ...)
})

#' @rdname trade-architecture
#' @export
setMethod("validate_counterfactual", "TariffGameFit",
          function(object, counterfactual) {
            .trade_game_validate_path(object, counterfactual)
            invisible(counterfactual)
          })

#' @rdname trade-architecture
#' @export
setMethod("simulate_steps", "TariffGameFit",
          function(object, last_result, steps, ...) {
            list(results = .trade_game_steps(last_result, steps))
          })

#' @rdname trade-architecture
#' @export
setMethod("respecify", "TariffGameFit", function(object, demand = NULL,
                                                   conduct = NULL, variant = NULL,
                                                   ...) {
  .trade_game_error(
    "trade_tariff_unsupported_lifecycle",
    "respecify() is unsupported for TariffGameFit; promote the immutable source fit under a new specification"
  )
})
