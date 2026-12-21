# Consumer-price tariff reuse for fitted output games.
#
# This adapter is deliberately separate from the historical Tariff* classes.
# A TariffGameFit retains the fitted effective-cost game and keeps production
# costs in an explicit policy state.  Promotion only copies state; all later
# equilibrium work is delegated to the public coordination or antitrust
# simulator.

#' Tariff reuse fit
#'
#' A `TariffGameFit` is a `TradeFit` wrapper for a fitted output-market game
#' whose saved marginal costs are effective costs.  The wrapper records the
#' consumer-price tariff fraction, recovered physical costs, and the immutable
#' source fit used for subsequent scenarios. Direct scenario arguments retain
#' their baseline-relative cost-shock convention. `Counterfactual` objects
#' built with `add_step()` instead advance the solved market between steps;
#' physical proportional shocks compound, tariffs are absolute levels, and
#' exits persist. Multi-step results are `CounterfactualPath` objects and can
#' be resumed with `simulate(path, counterfactual(...))`. Pass an existing
#' proposal to `add_step()` to append all of its steps. A proposal's `label`
#' can be used to retrieve the solved step with `result_at()`.
#'
#' Entry reuses antitrust's implemented concrete-model transitions. Entrant
#' costs are physical production costs. Tariff precedence is a simultaneous
#' `tariff` field, then `entrant(..., tariff = value)`, then the fit's
#' `entrant_tariff` default (zero unless explicitly supplied). Existing product
#' labels and positions remain stable. Supply a full ownership vector or
#' update selected active products by name, for example
#' `counterfactual(ownership = c(Prod2 = "A"))`. Omitted owners retain their
#' current firm IDs. A complete vector includes inactive products and is
#' matched by label when named. Each entrant starts as a new firm and can
#' receive a named ownership or quality change on the same step.
#' Quality changes compound and persist until changed again. Native
#' coordination games do not support quality changes.
#' Pre-step entrant output is zero. Native Stackelberg and CoreFringe games
#' support paths but require explicit `leader` or `core` IDs when ownership
#' changes and do not support entry. Standard Logit auctions retain the
#' restriction of uniform active retention within each bidding firm.
#'
#' @export
#' @importClassesFrom antitrust StructuralFit
#' @importClassesFrom coordination StackelbergLogit StackelbergCES CoreFringeLogit CoreFringeCES
setClass(
  "TariffGameFit",
  contains = "TradeFit",
  representation = representation(
    tariff_state = "list",
    source_fit = "ANY"
  ),
  prototype = prototype(tariff_state = list(), source_fit = NULL)
)

.trade_game_error <- function(type, message) {
  condition <- simpleError(message)
  class(condition) <- c(type, "trade_tariff_error", class(condition))
  stop(condition)
}

.trade_game_validate_ownership_matrix <- function(object, preMerger = TRUE) {
  field <- if (preMerger) "ownerPre" else "ownerPost"
  value <- .trade_slot(object, field)
  if (is.null(value) || !is.matrix(value)) return(invisible(TRUE))
  ## antitrust ownership matrices are product-by-product block matrices.  A
  ## fractional or non-block matrix changes the ordinary game's incentives;
  ## converting it to firm IDs here would silently change that game.
  if (nrow(value) != ncol(value) || any(!is.finite(value)) ||
      any(abs(value - round(value)) > 1e-10) ||
      any(!value %in% c(0, 1))) {
    .trade_game_error(
      "trade_tariff_unsupported_ownership",
      "tariff reuse requires a binary full-firm ownership matrix"
    )
  }
  binary <- value > 0.5
  if (!all(diag(binary)) || !isTRUE(all(binary == t(binary)))) {
    .trade_game_error(
      "trade_tariff_unsupported_ownership",
      "tariff reuse requires a symmetric block ownership matrix"
    )
  }
  ## A block ownership matrix is an equivalence relation.  Equal rows identify
  ## candidate firms; each row must contain exactly that firm's number of
  ## products.  With the symmetry and diagonal checks above, this is an O(k^2)
  ## block check and avoids a cubic transitivity scan.
  row_key <- apply(binary, 1L, paste, collapse = ":")
  group <- match(row_key, unique(row_key))
  sizes <- tabulate(group, nbins = max(group))
  if (any(rowSums(binary) != sizes[group])) {
    .trade_game_error(
      "trade_tariff_unsupported_ownership",
      "tariff reuse requires a block ownership matrix with full-firm ownership"
    )
  }
  invisible(TRUE)
}

.trade_game_native <- function(object) {
  methods::is(object, "StackelbergLogit") ||
    methods::is(object, "StackelbergCES") ||
    methods::is(object, "CoreFringeLogit") ||
    methods::is(object, "CoreFringeCES")
}

.trade_game_native_fit <- function(object) {
  if (methods::is(object, "TariffGameFit")) {
    return(.trade_game_native(object@tariff_state$source_model))
  }
  .trade_game_native(object)
}

.trade_game_is_stack <- function(object) {
  source <- if (methods::is(object, "TariffGameFit")) {
    object@tariff_state$source_model
  } else object
  methods::is(source, "StackelbergLogit") || methods::is(source, "StackelbergCES")
}

.trade_game_is_core <- function(object) {
  source <- if (methods::is(object, "TariffGameFit")) {
    object@tariff_state$source_model
  } else object
  methods::is(source, "CoreFringeLogit") || methods::is(source, "CoreFringeCES")
}

.trade_game_native_class <- function(object) {
  if (methods::is(object, "StackelbergLogit")) return("StackelbergLogit")
  if (methods::is(object, "StackelbergCES")) return("StackelbergCES")
  if (methods::is(object, "CoreFringeLogit")) return("CoreFringeLogit")
  if (methods::is(object, "CoreFringeCES")) return("CoreFringeCES")
  NULL
}

.trade_game_demand <- function(object) {
  if (methods::is(object, "CES")) "ces" else "logit"
}

.trade_game_n <- function(object) {
  for (name in c("shares", "prices", "labels")) {
    value <- .trade_slot(object, name)
    if (!is.null(value)) return(length(value))
  }
  .trade_game_error("trade_tariff_invalid_model",
                    "the fitted game does not expose a product dimension")
}

.trade_game_labels <- function(object, n = .trade_game_n(object)) {
  labels <- .trade_slot(object, "labels")
  if (is.null(labels)) labels <- names(.trade_slot(object, "prices"))
  if (is.null(labels) || length(labels) != n || anyNA(labels) ||
      any(!nzchar(as.character(labels)))) labels <- paste0("Prod", seq_len(n))
  labels <- as.character(labels)
  if (anyDuplicated(labels)) {
    .trade_game_error("trade_tariff_invalid_model",
                      "product labels must be unique for tariff reuse")
  }
  labels
}

.trade_game_prices <- function(object, preMerger = TRUE) {
  name <- if (preMerger) "pricePre" else "pricePost"
  value <- .trade_slot(object, name)
  if (is.null(value) || !length(value)) value <- .trade_slot(object, "prices")
  as.numeric(value)
}

.trade_game_owner <- function(object, preMerger = TRUE, recorded = NULL) {
  field <- if (preMerger) "firmOwnerPre" else "firmOwnerPost"
  value <- .trade_slot(object, field)
  if (!is.null(value)) return(as.character(value))
  .trade_game_validate_ownership_matrix(object, preMerger)
  field <- if (preMerger) "ownerPre" else "ownerPost"
  value <- .trade_slot(object, field)
  if (is.null(value)) {
    .trade_game_error("trade_tariff_invalid_model",
                      "the fitted game does not expose product ownership")
  }
  if (!is.matrix(value)) return(as.character(value))

  ## Preserve the fitted firm IDs if they describe the same ownership blocks.
  if (is.atomic(recorded) && is.null(dim(recorded)) && length(recorded) == nrow(value) &&
      !anyNA(recorded) && all(nzchar(recorded)) &&
      isTRUE(all(value == outer(recorded, recorded, "==")))) {
    return(as.character(recorded))
  }
  as.character(antitrust::ownerToVec(object, preMerger = preMerger))
}

.trade_game_roles <- function(object, preMerger = TRUE) {
  leaders <- .trade_slot(object, if (preMerger) "leadersPre" else "leadersPost")
  core <- .trade_slot(object, if (preMerger) "corePre" else "corePost")
  list(
    leaders = if (is.null(leaders)) character() else as.character(leaders),
    core = if (is.null(core)) character() else as.character(core)
  )
}
