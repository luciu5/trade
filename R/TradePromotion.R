# Promotion of a fitted antitrust model into a policy-aware trade model.
#
# This file intentionally does not call calibrate(), specify(), calcSlopes(),
# or an equilibrium solver.  The source AntitrustFit is already the fitted
# structural state; promotion adds only the registered trade policy state.

#' Promote a fitted antitrust model into a trade model
#'
#' \code{as_trade_fit()} adds a tariff or quota to a compatible fitted
#' market from \pkg{antitrust}. Role games from \pkg{coordination} support tariffs only.
#' The original demand, costs and ownership are preserved without refitting
#' or solving a new equilibrium.
#'
#' @param object A fitted \code{AntitrustFit}, a supported Stackelberg or core-fringe object, or a \code{StructuralFit} for the
#'   fallback error method.
#' @param policy The registered trade policy family, currently \code{"tariff"}
#'   or \code{"quota"}.
#' @param ... Baseline policy and optional \code{route}. Supported output
#'   games default to \code{"accounting"}. Use \code{"standard"} to retain
#'   the historical wrapper where available. Supplying a basis or an
#'   entrant tariff requests accounting. Tariff models accept \code{tariffPre},
#'   defaulting to zero; the Logit quota model accepts \code{quotaPre},
#'   defaulting to \code{Inf} (unconstrained). The post-policy state is
#'   initialized to the same value. The accounting route also accepts
#'   \code{entrant_tariff}, a finite scalar below one (default zero), for new
#'   products that do not declare their own tariff.
#' @return A \code{\link{TariffGameFit}} for accounting or a \code{TradeFit}
#' for standard promotion, including quotas.
#' @details
#' For ordinary fits the demand, conduct and variant must match entries in
#' both packages' \code{supportedModels()} registries, under the requested
#' trade policy. Source parameters, fitted model slots, integration state,
#' ownership, and baseline equilibrium are preserved. Post-policy slots are
#' initialized to the source baseline; use \code{simulate()} to solve a
#' subsequent policy change.
#'
#' Tariffs use a product vector except for Linear and LogLin Cournot models,
#' which require a plant-by-product matrix matching the fitted quantities.
#' A numeric scalar expands to the required dimensions. Product tariffs must
#' be finite and less than one, including matrix tariffs. Finite negative tariffs
#' represent subsidies. Missing tariff
#' entries become zero.
#'
#' Quotas are non-negative multiples of fitted baseline output. Missing quota
#' entries become \code{Inf}. A quota below one is incompatible with the
#' copied baseline for a product with positive fitted output and is rejected.
#' Unsupported or irrelevant policy arguments are rejected.
#'
#' Output Logit and CES Bertrand, Cournot and monopolistic competition
#' games, standard output Logit second-score auctions and supported
#' coordination games use accounting by default. This allows ownership
#' and tariff changes in the same proposal. Costs must be positive and
#' firms must own their products outright. Auctions require uniform
#' retention within each active bidder. Invalid inputs are rejected
#' without changing routes. Check \code{\link{supportedModels}} for coverage.
#'
#' With zero initial tariffs, call \code{as_trade_fit(fit)}. With nonzero
#' initial tariffs, accounting requires \code{cost_basis = "effective"} and
#' \code{margin_basis = "net_revenue"}. Relative to saved source retention,
#' baseline retention may change only by a constant within each active
#' strategic firm. A tariff is a fraction of the buyer price.
#' For differentiated Bertrand games, \code{calcMC()} on a standard tariff
#' simulation gives effective costs. On the accounting route it gives
#' physical costs. Use \code{tariff_accounts()} to see both. Convert statutory
#' duties once with \code{tariff_rate()} before supplying policy values.
#'
#' Both routes support \code{calcPriceDelta()} on the simulated result.
#' Only accounting supports ownership changes, \code{\link{tariff_accounts}}
#' and \code{\link{tariff_welfare}}. Use the standard route for the original
#' policy wrappers, including their quality changes where supported.
#' For quotas use \code{policy = "quota"} on the original fitted market.
#' A post-policy limit of 0.8 permits sales of 80 percent of baseline output.
#' @examples
#' b <- antitrust::beer
#' imports <- b$product %in% c("OTHER-LITE", "OTHER-REG")
#' fit <- with(b, antitrust::calibrate("logit", "bertrand", prices = prices,
#'   shares = shares, margins = margins, ownerPre = ownerPre,
#'   labels = product, insideSize = 100))
#' duty <- as_trade_fit(fit)
#' tau <- tariff_rate(.25)
#' taxed <- simulate(duty, tariffPost = tau * imports)
#' 100 * calcPriceDelta(taxed)
#' # Compare the same tariff with and without Miller acquiring BUD.
#' merged <- simulate(duty, counterfactual(ownership = c(BUD = "MILLER"),
#'                                        tariff = tau * imports))
#' calcPrices(merged, FALSE) - calcPrices(taxed, FALSE)
#' @export
#' @importClassesFrom antitrust AntitrustFit StructuralFit
setGeneric(
  "as_trade_fit",
  function(object, policy = "tariff", ...) {
    standardGeneric("as_trade_fit")
  }
)

.trade_promotion_source_spec <- function(object, policy) {
  source <- object@spec
  required <- c("demand", "conduct", "variant")
  if (!is.list(source) || any(!required %in% names(source))) {
    stop("the AntitrustFit does not contain a normalized model specification")
  }

  ## Normalize through antitrust first.  This also prevents a hand-created fit
  ## with an unsupported source combination from entering the adapter.
  source_normalized <- try(
    antitrust::model_spec(source$demand, source$conduct, source$variant),
    silent = TRUE
  )
  if (inherits(source_normalized, "try-error")) {
    source_error <- attr(source_normalized, "condition")
    source_error <- if (is.null(source_error)) {
      as.character(source_normalized)
    } else {
      conditionMessage(source_error)
    }
    stop("cannot promote an AntitrustFit with source specification '",
         paste(source$demand, source$conduct, source$variant, sep = " / "),
         "': ", source_error)
  }

  source_registry <- try(antitrust::supportedModels(), silent = TRUE)
  source_key <- paste(source_normalized$demand, source_normalized$conduct,
                      source_normalized$variant, sep = "::")
  source_match <- if (inherits(source_registry, "try-error") ||
                      !is.data.frame(source_registry)) {
    logical()
  } else {
    paste(source_registry$demand, source_registry$conduct,
          source_registry$variant, sep = "::") == source_key
  }
  if (!length(source_match) || !any(source_match)) {
    stop("source model '", source_key,
         "' is not present in antitrust::supportedModels()")
  }
  target <- try(
    model_spec(source_normalized$demand, source_normalized$conduct,
               variant = source_normalized$variant, policy = policy),
    silent = TRUE
  )
  if (inherits(target, "try-error")) {
    stop("trade has no registered implementation for source model '",
         source_key, "' under policy '", policy, "'")
  }

  ## The source registry is authoritative about the class implementing the
  ## normalized source specification.  Check this only after target lookup so
  ## an unsupported trade route reports the eligibility failure first.
  source_class <- class(object@model)[[1L]]
  registered_classes <- unique(source_registry$class[source_match])
  if (!source_class %in% registered_classes) {
    stop("source model class '", source_class, "' does not match the registered antitrust class '",
         paste(registered_classes, collapse = "' or '"), "' for specification '",
         source_key, "'")
  }
  target
}

.trade_promotion_policy_state <- function(arguments, handler, model) {
  if (identical(handler, "tariff_reuse")) {
    stop("this promotion-only model requires the tariff reuse contract: supply " ,
         "cost_basis = 'effective' and margin_basis = 'net_revenue'")
  }
  allowed <- switch(handler,
    tariff_vector = "tariffPre",
    tariff_matrix = "tariffPre",
    quota_vector = "quotaPre",
    stop("unknown promotion handler '", handler, "' in the trade registry")
  )
  supplied <- names(arguments)
  if (length(arguments) && (is.null(supplied) || any(!nzchar(supplied)))) {
    stop("promotion policy arguments must be named")
  }
  if (length(supplied) && anyDuplicated(supplied)) {
    stop("promotion policy arguments may not be supplied more than once")
  }
  unsupported <- setdiff(supplied, allowed)
  if (length(unsupported)) {
    stop("policy argument(s) ", paste(unsupported, collapse = ", "),
         " are not meaningful for this registered trade model; expected '",
         allowed, "'")
  }

  if (handler == "tariff_matrix") {
    if (!.trade_has_slot(model, "quantities") ||
        !is.matrix(model@quantities)) {
      stop("tariff promotion for the registered Cournot model requires a fitted plant-by-product quantity matrix")
    }
    dims <- dim(model@quantities)
    value <- arguments[[allowed]]
    if (is.null(value)) {
      value <- matrix(0, nrow = dims[[1L]], ncol = dims[[2L]])
    } else if (is.null(dim(value)) && length(value) == 1L) {
      value <- matrix(value, nrow = dims[[1L]], ncol = dims[[2L]])
    }
    if (!is.matrix(value) || !isTRUE(all.equal(dim(value), dims))) {
      stop("'tariffPre' must be a matrix with dimensions ", dims[[1L]],
           " x ", dims[[2L]], " for this registered Cournot model")
    }
    if (!is.numeric(value)) {
      stop("'tariffPre' must be a finite numeric tariff matrix")
    }
    value <- .normalize_tariff_matrix(value, dims, "tariffPre")
    return(list(name = allowed, pre = value, post = value,
                dimensions = dims, quantities = model@quantities))
  }

  n <- if (.trade_has_slot(model, "shares")) {
    length(model@shares)
  } else if (.trade_has_slot(model, "prices")) {
    length(model@prices)
  } else {
    0L
  }
  if (!n) stop("the fitted source model does not expose a product dimension")
  value <- arguments[[allowed]]
  default <- if (handler == "quota_vector") Inf else 0
  if (is.null(value)) value <- rep(default, n)
  ## A scalar with an explicit dim attribute is a malformed matrix input,
  ## rather than a scalar policy.  Check this before rep(), which strips dims.
  if (is.null(dim(value)) && length(value) == 1L && n > 1L) {
    value <- rep(value, n)
  }
  if (handler != "quota_vector" &&
      (!is.numeric(value) || !is.null(dim(value)) || length(value) != n)) {
    stop("'", allowed, "' must be a numeric length-k vector")
  }
  if (handler == "quota_vector") {
    value <- .normalize_quota(value, n, "quotaPre")
  } else {
    value <- .normalize_tariff(value, n, "tariffPre")
  }
  list(name = allowed, pre = value, post = value,
       dimensions = n, quantities = NULL)
}

.trade_promotion_quantities <- function(object, model) {
  quantities <- NULL
  ## This reads the source model's stored pre-policy output.  For Logit it is
  ## algebraic; it does not run a policy or equilibrium solve.
  calculated <- try(antitrust::calcQuantities(model, preMerger = TRUE),
                    silent = TRUE)
  if (!inherits(calculated, "try-error") && is.numeric(calculated) &&
      !is.matrix(calculated) && all(is.finite(calculated))) {
    quantities <- calculated
  }
  if (is.null(quantities) || !is.numeric(quantities) ||
      length(quantities) != length(model@shares) ||
      any(!is.finite(quantities))) {
    stop("quota promotion requires finite quantities from antitrust::calcQuantities(model, preMerger = TRUE)")
  }
  ## Keep labels attached to fitted quantities so derived quota capacities
  ## retain the source model's product identity.
  quantities
}

.trade_promotion_copy_attributes <- function(source, target) {
  ## Leave S4 slots and the target class unchanged.  Preserve package-independent attributes
  ## attached by antitrust, especially antitrust_cost_state and BLP metadata.
  source_attributes <- attributes(source)
  ignored <- c(methods::slotNames(source), "class")
  custom <- setdiff(names(source_attributes), ignored)
  for (name in custom) attr(target, name) <- source_attributes[[name]]
  target
}

.trade_promotion_wrapper_parms <- function(object, model, target_class) {
  if (!"parmsStart" %in% methods::slotNames(target_class) ||
      "parmsStart" %in% methods::slotNames(model)) {
    return(NULL)
  }
  parameters <- object@parameters
  slopes <- .trade_slot(model, "slopes")
  first <- NULL
  if (identical(object@spec$demand, "ces") && is.list(slopes)) {
    first <- slopes$gamma
  } else if (is.list(slopes)) {
    first <- slopes$alpha
  }
  if (is.null(first) && is.list(parameters)) {
    first <- parameters[[if (identical(object@spec$demand, "ces")) "gamma" else "alpha"]]
  }
  first <- if (is.numeric(first) && length(first)) as.numeric(first[[1L]]) else 0
  ## parmsStart is an optimizer-start slot required by ALM wrapper validity;
  ## it is not used as a fitted structural primitive after promotion.
  c(first, 0)
}

.trade_promotion_model <- function(object, target, policy_state) {
  source_model <- object@model
  source_for_copy <- source_model
  if (is.null(attr(source_for_copy, "antitrust_cost_state", exact = TRUE)) &&
      exists("initialize_cost_state", asNamespace("antitrust"), inherits = FALSE)) {
    source_for_copy <- antitrust::initialize_cost_state(source_for_copy)
  }

  target_class <- .trade_registry_entry(target)$class
  if (!methods::isClass(target_class)) {
    stop("registered trade class '", target_class, "' is unavailable")
  }
  target_slots <- methods::slotNames(target_class)
  source_slots <- methods::slotNames(source_for_copy)
  values <- lapply(intersect(target_slots, source_slots), function(name) {
    methods::slot(source_for_copy, name)
  })
  names(values) <- intersect(target_slots, source_slots)

  wrapper_parms <- .trade_promotion_wrapper_parms(object, source_for_copy,
                                                   target_class)
  if (!is.null(wrapper_parms)) values$parmsStart <- wrapper_parms

  if (policy_state$name == "tariffPre") {
    values$tariffPre <- policy_state$pre
    values$tariffPost <- policy_state$post
  } else {
    quantities <- .trade_promotion_quantities(object, source_for_copy)
    ## A binding pre-policy quota would make the copied source output
    ## infeasible.  Promotion never solves that counterfactual, so reject only
    ## positive-output products whose supplied quota is below one; a zero
    ## quantity remains feasible at a zero quota.
    if (any(policy_state$pre < 1 & quantities > 0)) {
      stop("'quotaPre' cannot be below 1 for products with positive fitted output: the source baseline would violate the supplied quota")
    }
    capacities <- .quota_capacity(policy_state$pre, quantities)
    values$quotaPre <- policy_state$pre
    values$quotaPost <- policy_state$post
    values$capacitiesPre <- capacities
    values$capacitiesPost <- capacities
  }

  ## Every post-state slot in the source object represents the same fitted
  ## baseline at promotion time.  Policy simulation is the only later step
  ## allowed to change these fields.
  for (name in c("ownerPost", "mcPost", "bargpowerPost",
                 "capacitiesPost", "productsPost", "mcfunPost", "vcfunPost",
                 "dmcfunPost", "quantityPost", "pricePost")) {
    pre_name <- sub("Post$", "Pre", name)
    if (pre_name %in% names(values) && name %in% target_slots) {
      values[[name]] <- values[[pre_name]]
    }
  }
  if ("mcDelta" %in% names(values)) {
    values$mcDelta <- rep(0, length(values$mcDelta))
  }
  if ("priceDelta" %in% names(values)) {
    values$priceDelta <- rep(0, length(values$priceDelta))
  }

  target_model <- do.call(methods::new, c(list(Class = target_class), values))
  target_model <- .trade_promotion_copy_attributes(source_for_copy,
                                                    target_model)
  if (policy_state$name == "tariffPre") {
    if (methods::is(target_model, "TariffCournot")) {
      target_model <- .trade_promoted_cournot_costs(target_model)
    } else {
      if (!identical(target$conduct, "moncom")) {
        .trade_check_baseline_retention(source_for_copy, .tariff_retention(policy_state$pre))
      }
      target_model <- .set_tariff_retention(target_model)
      ## Promotion reinterprets the fitted effective baseline, without changing
      ## any fitted choices or costs. Rebase its physical-cost bookkeeping.
      target_model@mcPre <- source_model@mcPre
      target_model@mcPost <- source_model@mcPre
      target_model <- antitrust::initialize_cost_state(target_model)
    }
  }
  quantities <- policy_state$quantities
  if (is.null(quantities) && identical(policy_state$name, "quotaPre")) {
    quantities <- .trade_promotion_quantities(object, source_for_copy)
  }
  marker <- list(
    policy = target$policy,
    source_spec = object@spec,
    target_spec = target,
    tariffPre = if (identical(policy_state$name, "tariffPre")) {
      policy_state$pre
    } else NULL,
    quotaPre = if (identical(policy_state$name, "quotaPre")) {
      policy_state$pre
    } else NULL,
    quantities = quantities,
    source_ownerPre = .trade_slot(source_for_copy, "ownerPre")
  )
  if (methods::is(target_model, "TariffCournot")) marker$cost_basis <- "physical"
  attr(target_model, "trade_promotion") <- marker
  methods::validObject(target_model)
  target_model
}

## A firm-uniform baseline tariff rescales effective source costs into
## physical costs without changing any fitted choices. Apply the same
## conversion to MC and VC; otherwise equilibrium and profit accounts disagree.
.trade_promoted_cournot_costs <- function(model) {
  retention <- .tariff_retention(model@tariffPre)
  n <- nrow(retention)
  owner <- .owner_to_matrix(model@ownerPre, n, "baseline plant ownership is invalid")
  active <- model@productsPre
  scale <- numeric(n)
  for (i in seq_len(n)) {
    own <- which(owner[i, ] != 0)
    values <- retention[own, , drop = FALSE][active[own, , drop = FALSE]]
    if (!length(values)) values <- 1
    if (max(abs(log(values) - log(values[1L]))) > 1e-10) {
      .trade_game_error("trade_tariff_incompatible_baseline",
        paste("baseline Cournot tariffs must be uniform across each source firm's",
              "active plants and products; calibrate a tariff baseline explicitly"))
    }
    scale[i] <- values[1L]
  }
  rescale <- function(fun, factor) {
    if (factor == 1) return(fun)
    force(fun); force(factor)
    function(q, ...) factor * fun(q, ...)
  }
  for (field in c("mcfunPre", "vcfunPre")) {
    functions <- methods::slot(model, field)
    converted <- Map(rescale, functions, scale)
    names(converted) <- names(functions)
    methods::slot(model, field) <- converted
    methods::slot(model, sub("Pre$", "Post", field)) <- converted
  }
  ## Cournot's structural primitives are cost functions. Keep empty legacy
  ## cost slots empty; no demand, cost-recovery, or equilibrium API is called.
  model@mcPre <- model@mcPre * scale
  model@mcPost <- model@mcPre
  model
}

.trade_promotion_observed <- function(object, model, policy_state) {
  observed <- if (is.list(object@observed)) object@observed else list()
  copy_if_missing <- function(name, value) {
    if (is.null(observed[[name]]) && !is.null(value)) observed[[name]] <<- value
  }
  copy_if_missing("prices", .trade_slot(model, "pricePre"))
  copy_if_missing("shares", .trade_slot(model, "shares"))
  copy_if_missing("ownerPre", .trade_slot(model, "ownerPre"))
  for (name in c("labels", "priceOutside", "priceStart", "output",
                 "insideSize", "mktSize")) {
    copy_if_missing(name, .trade_slot(model, name))
  }
  if (identical(policy_state$name, "quotaPre") &&
      is.null(observed$quantities)) {
    observed$quantities <- .trade_promotion_quantities(object, model)
  }
  observed[[policy_state$name]] <- policy_state$pre
  observed[[sub("Pre$", "Post", policy_state$name)]] <- policy_state$post
  observed
}

.trade_promote_antitrust_fit <- function(object, target, arguments) {
  entry <- .trade_registry_entry(target)
  if (!isTRUE(entry$promote) || is.null(entry$promotion_handler)) {
    stop("trade model '", target$id,
         "' has no registered AntitrustFit promotion route")
  }
  policy_state <- .trade_promotion_policy_state(arguments,
                                                 entry$promotion_handler,
                                                 object@model)
  if (identical(target$conduct, "auction2nd")) {
    .trade_game_uniform_tariff(policy_state$pre,
      .trade_game_owner(object@model), "auction baseline")
  }
  model <- .trade_promotion_model(object, target, policy_state)
  observed <- .trade_promotion_observed(object, model, policy_state)

  diagnostics <- object@diagnostics
  if (!is.list(diagnostics)) diagnostics <- list()
  source_calibration <- diagnostics$calibration_args
  source_specification <- diagnostics$specification_args
  diagnostics$calibration_args <- NULL
  diagnostics$specification_args <- NULL
  diagnostics$route <- "promote"
  diagnostics$source <- "antitrust"
  diagnostics$legacy_class <- class(model)[[1L]]
  diagnostics$source_calibration_args <- source_calibration
  diagnostics$source_specification_args <- source_specification
  diagnostics$promotion <- list(
    source_fit_class = class(object)[[1L]],
    source_model_class = class(object@model)[[1L]],
    source_spec = object@spec,
    target_spec = target,
    policy = target$policy,
    policy_argument = policy_state$name,
    policy_state = policy_state$pre,
    handler = entry$promotion_handler,
    copied = c("fitted model slots", "structural parameters", "observed baseline",
               "custom model attributes", "conduct-specific primitives"),
    transformed = if (target$policy == "quota") {
      c("quota capacities = quotaPre * fitted quantities",
        "quota policy slots")
    } else if (entry$promotion_handler == "tariff_matrix") {
      c("plant-by-product tariff policy state")
    } else {
      c("product tariff policy state")
    },
    recalibrated = FALSE,
    solved_baseline = FALSE
  )

  new("TradeFit", spec = target, model = model,
      parameters = object@parameters, observed = observed,
      diagnostics = diagnostics)
}

.trade_route <- function(object, policy, arguments, native) {
  contract <- .trade_game_contract_requested(arguments)
  route <- NULL
  if ("route" %in% names(arguments)) {
    route <- arguments[["route"]]
    if (sum(names(arguments) == "route") != 1L ||
        !is.character(route) || length(route) != 1L ||
        !route %in% c("standard", "accounting")) {
      stop("Supply 'route' once as 'standard' or 'accounting'.")
    }
    arguments[["route"]] <- NULL
  }
  if (identical(route, "standard")) {
    if (native) stop("Native role games require route = 'accounting'.")
    if (contract) stop("Cost basis, margin basis and entrant tariff require route = 'accounting'.")
  }
  policy <- .normalize_trade_policy(policy)
  if (native || contract || identical(route, "accounting")) {
    return(.trade_game_promote(object, policy, arguments, native = native))
  }

  # Choose by model support before interpreting the policy. An invalid
  # accounting assumption must never silently select a different cost basis.
  target <- .trade_promotion_source_spec(object, policy)
  if (is.null(route) && .trade_registry_entry(target)$accounting &&
      isTRUE(.trade_slot(object@model, "output", TRUE))) {
    return(.trade_game_promote(object, policy, arguments, native = FALSE, spec = target))
  }
  .trade_promote_antitrust_fit(object, target, arguments)
}

#' @rdname as_trade_fit
#' @export
setMethod(
  "as_trade_fit", "AntitrustFit",
  function(object, policy = "tariff", ...) {
    .trade_route(object, policy, list(...), native = FALSE)
  }
)

#' @rdname as_trade_fit
#' @export
setMethod(
  "as_trade_fit", "StructuralFit",
  function(object, policy = "tariff", ...) {
    stop("no AntitrustFit promotion route exists for StructuralFit class '",
         class(object)[[1L]], "'")
  }
)
