#' @include TariffGameFit.R
NULL

.trade_game_copy_attributes <- function(source, target) {
  source_attributes <- attributes(source)
  ignored <- c(methods::slotNames(source), "class")
  for (name in setdiff(names(source_attributes), ignored)) {
    attr(target, name) <- source_attributes[[name]]
  }
  target
}

.trade_game_baseline_model <- function(model) {
  out <- model
  n <- .trade_game_n(out)
  ## Native coordination roles and ordinary antitrust ownership use different
  ## representations; each is copied only when its slot exists.
  for (pair in list(c("firmOwnerPre", "firmOwnerPost"),
                    c("ownerPre", "ownerPost"),
                    c("leadersPre", "leadersPost"),
                    c("corePre", "corePost"),
                    c("pricePre", "pricePost"),
                    c("mcPre", "mcPost"))) {
    if (.trade_has_slot(out, pair[[1L]]) && .trade_has_slot(out, pair[[2L]])) {
      methods::slot(out, pair[[2L]]) <- methods::slot(out, pair[[1L]])
    }
  }
  if (.trade_has_slot(out, "mcDelta")) out@mcDelta <- rep(0, n)
  if (.trade_has_slot(out, "subset")) out@subset <- rep(TRUE, n)
  out
}

.trade_game_source_costs <- function(model) {
  value <- try(antitrust::calcMC(model, preMerger = TRUE), silent = TRUE)
  if (inherits(value, "try-error")) {
    .trade_game_error("trade_tariff_invalid_cost_state",
                      "the fitted game does not expose effective baseline costs through calcMC()")
  }
  value <- as.numeric(value)
  n <- .trade_game_n(model)
  if (length(value) != n || any(!is.finite(value)) || any(value <= 0)) {
    .trade_game_error("trade_tariff_invalid_cost_state",
                      "effective baseline costs must be finite and positive")
  }
  value
}

.trade_game_validate_output <- function(model) {
  output <- .trade_slot(model, "output", TRUE)
  if (length(output) != 1L || !isTRUE(output)) {
    .trade_game_error("trade_tariff_unsupported_market_side",
                      "tariff reuse is initially supported only for output-market games")
  }
}

.trade_game_parse_contract <- function(arguments, tau, native = FALSE) {
  supplied <- names(arguments)
  if (length(arguments) &&
      (is.null(supplied) || any(is.na(supplied)) || any(!nzchar(supplied)) ||
       anyDuplicated(supplied))) {
    .trade_game_error("trade_tariff_invalid_contract",
                      "tariff reuse arguments must be named")
  }
  allowed <- c("tariffPre", "cost_basis", "margin_basis", "entrant_tariff")
  bad <- setdiff(supplied, allowed)
  if (length(bad)) {
    .trade_game_error("trade_tariff_invalid_contract",
                      paste("unsupported tariff reuse argument(s):", paste(bad, collapse = ", ")))
  }
  zero <- all(abs(tau) <= 1e-14)
  cost_basis <- arguments$cost_basis
  margin_basis <- arguments$margin_basis
  if (is.null(cost_basis)) cost_basis <- if (zero) "effective" else NA_character_
  if (is.null(margin_basis)) margin_basis <- if (zero) "net_revenue" else NA_character_
  if (length(cost_basis) != 1L || is.na(cost_basis) ||
      !identical(as.character(cost_basis), "effective")) {
    .trade_game_error("trade_tariff_unsupported_cost_basis",
                      "tariff reuse currently supports cost_basis = 'effective' only; physical costs are unsupported")
  }
  if (length(margin_basis) != 1L || is.na(margin_basis)) {
    .trade_game_error("trade_tariff_missing_margin_basis",
                      "a nonzero baseline tariff requires explicit margin_basis = 'net_revenue'")
  }
  if (!identical(as.character(margin_basis), "net_revenue")) {
    .trade_game_error("trade_tariff_incompatible_basis",
                      "tariff reuse requires margin_basis = 'net_revenue'")
  }
  list(cost_basis = "effective", margin_basis = "net_revenue")
}

.trade_game_contract_requested <- function(arguments) {
  any(c("cost_basis", "margin_basis", "entrant_tariff") %in% names(arguments))
}

.trade_game_spec_native <- function(model) {
  demand <- .trade_game_demand(model)
  conduct <- if (methods::is(model, "StackelbergLogit") ||
                 methods::is(model, "StackelbergCES")) {
    "stackelberg"
  } else {
    "core_fringe"
  }
  model_spec(demand, conduct, variant = "standard", policy = "tariff")
}

.trade_game_spec_ordinary <- function(object) {
  source <- object@spec
  if (!is.list(source) || any(!c("demand", "conduct", "variant") %in% names(source))) {
    .trade_game_error("trade_tariff_unsupported_model",
                      "the AntitrustFit does not contain a normalized model specification")
  }
  source <- try(antitrust::model_spec(source$demand, source$conduct,
                                      variant = source$variant), silent = TRUE)
  if (inherits(source, "try-error")) {
    .trade_game_error("trade_tariff_unsupported_model",
                      "tariff reuse requires a registered AntitrustFit model specification")
  }
  auction <- identical(source$demand, "logit") &&
    identical(source$conduct, "auction2nd") &&
    identical(source$variant, "standard")
  ordinary <- source$demand %in% c("logit", "ces") &&
    source$conduct %in% c("bertrand", "cournot", "moncom") &&
    source$variant %in% c("standard", "alm")
  if (!ordinary && !auction) {
    .trade_game_error("trade_tariff_unsupported_model",
                      "tariff reuse supports ordinary output Logit/CES Bertrand, Cournot, or MonCom fits plus standard output Logit second-score auction fits")
  }
  source_registry <- try(antitrust::supportedModels(), silent = TRUE)
  source_key <- paste(source$demand, source$conduct, source$variant, sep = "::")
  if (inherits(source_registry, "try-error") ||
      !is.data.frame(source_registry) ||
      !all(c("demand", "conduct", "variant", "class") %in%
           names(source_registry))) {
    .trade_game_error("trade_tariff_unsupported_model",
                      "cannot verify the AntitrustFit class against antitrust::supportedModels()")
  }
  source_match <- paste(source_registry$demand, source_registry$conduct,
                        source_registry$variant, sep = "::") == source_key
  registered_classes <- unique(source_registry$class[source_match])
  if (!length(registered_classes) ||
      !class(object@model)[[1L]] %in% registered_classes) {
    .trade_game_error(
      "trade_tariff_unsupported_model",
      paste0("source model class '", class(object@model)[[1L]],
             "' does not match antitrust::supportedModels() for '",
             source_key, "'")
    )
  }
  model_spec(source$demand, source$conduct, variant = source$variant,
             policy = "tariff")
}

.trade_game_state <- function(model, tariff, kappa, source_model,
                              source_fit = NULL, spec = NULL) {
  n <- length(kappa)
  labels <- .trade_game_labels(model, n)
  recorded <- if (!is.null(source_fit)) source_fit@observed$ownerPre
  owner <- .trade_game_owner(source_model, recorded = recorded)
  roles <- .trade_game_roles(source_model, TRUE)
  if (length(owner) != n) {
    .trade_game_error("trade_tariff_invalid_ownership",
                      "baseline ownership must contain one ID per product")
  }
  cpre <- .tariff_physical_cost(kappa, tariff)
  if (any(!is.finite(cpre) | cpre <= 0)) {
    .trade_game_error("trade_tariff_invalid_cost_state",
                      "recovered physical baseline costs must be finite and positive")
  }
  stats::setNames(cpre, labels) -> cpre
  stats::setNames(kappa, labels) -> kappa
  list(
    tariff_convention = "consumer_price_fraction",
    tariffPre = tariff,
    tariffPost = tariff,
    retentionPre = .tariff_retention(tariff),
    retentionPost = .tariff_retention(tariff),
    cost_basis = "effective",
    margin_basis = "net_revenue",
    kappaPre = kappa,
    kappaPost = kappa,
    effective_cost_pre = kappa,
    effective_cost_post = kappa,
    cPre = cpre,
    cPost = cpre,
    physical_cost_pre = cpre,
    physical_cost_post = cpre,
    ownerPre = owner,
    ownerPost = owner,
    leadersPre = roles$leaders,
    leadersPost = roles$leaders,
    corePre = roles$core,
    corePost = roles$core,
    subsetPre = rep(TRUE, n),
    subsetPost = rep(TRUE, n),
    labels = labels,
    source_fit = source_fit,
    source_model = source_model,
    source_model_class = class(source_model)[[1L]],
    source_spec = if (is.null(spec)) NULL else spec,
    promotion_solves = 0L
  )
}

.trade_game_new_fit <- function(source_object, source_model, state, spec,
                                route = "tariff_reuse", source_fit = NULL) {
  observed <- if (!is.null(source_fit) && is.list(source_fit@observed)) {
    source_fit@observed
  } else list()
  observed$prices <- .trade_game_prices(source_model, TRUE)
  observed$shares <- .trade_slot(source_model, "shares")
  observed$ownerPre <- state$ownerPre
  observed$labels <- state$labels
  observed$tariffPre <- state$tariffPre
  observed$tariffPost <- state$tariffPost
  diagnostics <- if (!is.null(source_fit) && is.list(source_fit@diagnostics)) {
    source_fit@diagnostics
  } else list()
  diagnostics$route <- route
  diagnostics$source <- if (is.null(source_fit)) "coordination" else "antitrust"
  diagnostics$tariff_reuse <- state
  diagnostics$tariff_reuse$source_model <- NULL
  diagnostics$tariff_reuse$source_fit <- NULL
  parameters <- if (!is.null(source_fit)) source_fit@parameters else .trade_parameters(source_model)
  result <- new("TariffGameFit", spec = spec, model = source_model,
                parameters = parameters, observed = observed,
                diagnostics = diagnostics, tariff_state = state,
                source_fit = source_fit)
  ## Posterior draw plans and other package-neutral provenance may be attached
  ## to either the native model or an ordinary AntitrustFit.  Keep those
  ## attributes on the wrapper as well as on its copied model.
  if (!is.null(source_object)) {
    source_attributes <- attributes(source_object)
    ignored <- c(methods::slotNames(source_object), "class")
    for (name in setdiff(names(source_attributes), ignored)) {
      attr(result, name) <- source_attributes[[name]]
    }
  }
  result
}

.trade_game_promote <- function(object, policy, arguments, native = .trade_game_native(object)) {
  if (!identical(.normalize_trade_policy(policy), "tariff")) {
    .trade_game_error("trade_tariff_unsupported_policy",
                      "TariffGameFit supports policy = 'tariff' only")
  }
  entrant_tariff <- .trade_game_entrant_tariff(arguments$entrant_tariff %||% 0)
  model <- if (native) object else object@model
  .trade_game_validate_output(model)
  n <- .trade_game_n(model)
  labels <- .trade_game_labels(model, n)
  tau <- .trade_game_normalize_tariff(arguments$tariffPre, n, labels)
  if (methods::is(model, "Auction2ndLogit") ||
      methods::is(model, "Auction2ndBLP")) {
    .trade_game_uniform_tariff(tau, .trade_game_owner(model), "auction baseline")
  }
  baseline_owner <- model@ownerPre
  if (methods::is(model, "MonComLogit") || methods::is(model, "MonComCES")) {
    baseline_owner <- diag(n)
  }
  if (.trade_game_is_core(model)) {
    fringe <- !model@firmOwnerPre %in% model@corePre
    baseline_owner[fringe, ] <- 0
    baseline_owner[, fringe] <- 0
    diag(baseline_owner) <- 1
  }
  .trade_check_baseline_retention(model, .tariff_retention(tau), baseline_owner)
  .trade_game_parse_contract(arguments, tau, native = native)
  source_diagnostics <- if (native) NULL else object@diagnostics
  if (any(abs(tau) > 1e-14)) {
    for (diagnostics in list(source_diagnostics, .trade_slot(model, "diagnostics"))) {
      if (!is.list(diagnostics)) next
      for (field in c("margin_basis", "margin_semantics", "cost_basis", "cost_semantics")) {
        recorded <- diagnostics[[field, exact = TRUE]]
        expected <- if (startsWith(field, "margin")) "net_revenue" else "effective"
        if (!is.null(recorded) && !identical(as.character(recorded), expected)) {
          .trade_game_error("trade_tariff_incompatible_basis",
                            paste("the source fit records incompatible", field))
        }
      }
    }
  }
  kappa <- .trade_game_source_costs(model)
  source_model <- .trade_game_baseline_model(model)
  source_model <- antitrust::setRetention(source_model,
                                          retentionPre = .tariff_retention(tau),
                                          retentionPost = .tariff_retention(tau))
  if (!native) {
    source_model@mcPre <- source_model@mcPost <- kappa
    source_model <- antitrust::initialize_cost_state(source_model)
  }
  spec <- if (native) .trade_game_spec_native(model) else .trade_game_spec_ordinary(object)
  source_fit <- if (native) NULL else object
  if (!is.null(source_fit)) source_fit@model <- source_model
  state <- .trade_game_state(model, tau, kappa, source_model, source_fit, spec)
  state$entrant_tariff <- entrant_tariff
  wrapped_model <- source_model
  wrapped_model <- antitrust::setRetention(wrapped_model,
    retentionPre = .tariff_retention(tau), retentionPost = .tariff_retention(tau))
  .trade_game_new_fit(if (native) model else object, wrapped_model, state, spec,
                      route = "tariff_reuse_promote", source_fit = source_fit)
}

.trade_game_promote_antitrust_fit <- function(object, policy = "tariff",
                                              arguments = list()) {
  .trade_game_promote(object, policy = policy, arguments = arguments,
                      native = FALSE)
}

#' @rdname as_trade_fit
#' @export
setMethod("as_trade_fit", "StackelbergLogit", function(object, policy = "tariff", ...) {
  .trade_game_promote(object, policy, list(...), native = TRUE)
})

#' @rdname as_trade_fit
#' @export
setMethod("as_trade_fit", "StackelbergCES", function(object, policy = "tariff", ...) {
  .trade_game_promote(object, policy, list(...), native = TRUE)
})

#' @rdname as_trade_fit
#' @export
setMethod("as_trade_fit", "CoreFringeLogit", function(object, policy = "tariff", ...) {
  .trade_game_promote(object, policy, list(...), native = TRUE)
})

#' @rdname as_trade_fit
#' @export
setMethod("as_trade_fit", "CoreFringeCES", function(object, policy = "tariff", ...) {
  .trade_game_promote(object, policy, list(...), native = TRUE)
})
