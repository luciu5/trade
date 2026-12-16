#' @include TariffGameFit.R
NULL

.trade_game_normalize_tariff <- function(value, n, labels, name = "tariffPre") {
  if (is.null(value)) value <- 0
  if (is.matrix(value) || is.array(value) || is.list(value) || !is.numeric(value)) {
    .trade_game_error("trade_tariff_invalid_policy",
                      paste0("'", name, "' must be a finite numeric scalar or length-k vector"))
  }
  value_names <- names(value)
  if (!is.null(value_names) && length(value_names)) {
    if (length(value) != n || any(is.na(value_names)) || any(!nzchar(value_names)) ||
        anyDuplicated(value_names) || any(!value_names %in% labels)) {
      .trade_game_error("trade_tariff_invalid_policy",
                        paste0("named '", name,
                               "' values must name every product exactly once"))
    }
    value <- as.numeric(value[match(labels, value_names)])
  } else if (length(value) == 1L) {
    value <- rep(value, n)
  }
  if (length(value) != n || any(!is.finite(value)) || any(value >= 1)) {
    .trade_game_error("trade_tariff_invalid_policy",
                      paste0("'", name, "' must be finite and less than one"))
  }
  stats::setNames(as.numeric(value), labels)
}

.trade_game_normalize_delta <- function(value, n, labels) {
  if (is.null(value)) return(stats::setNames(rep(0, n), labels))
  if (is.matrix(value) || is.array(value) || is.list(value) || !is.numeric(value)) {
    .trade_game_error("trade_tariff_invalid_cost_shock",
                      "'mcDelta' must be a finite physical proportional cost shock")
  }
  value_names <- names(value)
  if (!is.null(value_names) && length(value_names)) {
    if (any(is.na(value_names)) || any(!nzchar(value_names)) ||
        anyDuplicated(value_names) || any(!value_names %in% labels)) {
      .trade_game_error("trade_tariff_invalid_cost_shock",
                        "named 'mcDelta' values must use unique product labels")
    }
    out <- stats::setNames(rep(0, n), labels)
    out[value_names] <- value
    value <- out
  } else if (length(value) == 1L) {
    value <- rep(value, n)
  }
  if (length(value) != n || any(!is.finite(value)) || any(value <= -1)) {
    .trade_game_error("trade_tariff_invalid_cost_shock",
                      "'mcDelta' must be finite and greater than -1")
  }
  stats::setNames(as.numeric(value), labels)
}

.trade_game_normalize_owner <- function(value, current, labels, active) {
  if (is.null(value)) return(as.character(current))
  products <- names(value)
  if (!is.atomic(value) || !is.null(dim(value)) || !length(value) ||
      (is.null(products) && length(value) != length(labels))) {
    .trade_game_error("trade_tariff_invalid_ownership",
      "'ownerPost' must be a full firm-ID vector or a named partial update")
  }
  value <- as.character(value)
  if (anyNA(value) || any(!nzchar(value))) {
    .trade_game_error("trade_tariff_invalid_ownership",
      "'ownerPost' must contain non-empty firm IDs")
  }
  if (is.null(products)) return(value)
  if (anyNA(products) || any(!nzchar(products)) || anyDuplicated(products) ||
      any(!products %in% labels)) {
    .trade_game_error("trade_tariff_invalid_ownership",
      "named ownership must use unique current product labels")
  }
  positions <- match(products, labels)
  if (length(positions) < length(labels) && any(!active[positions])) {
    .trade_game_error("trade_tariff_invalid_ownership",
      "partial ownership references inactive product(s)")
  }
  owner <- as.character(current)
  owner[positions] <- value
  owner
}

.trade_game_uniform_tariff <- function(tariff, owner, when = "post-policy") {
  for (firm in unique(owner)) {
    values <- .tariff_retention(tariff[owner == firm])
    relative_spread <- if (length(values)) {
      (max(values) - min(values)) / max(values)
    } else 0
    if (length(values) && relative_spread > 1e-10) {
      .trade_game_error(
        "trade_tariff_heterogeneous",
        paste0("the ", when, " tariff is heterogeneous within firm '", firm,
               "'; native second-score auctions require firm-uniform retention; ",
               "mixed-tariff bidding portfolios require a separate equilibrium extension")
      )
    }
  }
  invisible(TRUE)
}
