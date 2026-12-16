## Trade's Counterfactual/CounterfactualStep/CounterfactualPath/Entrant
## infrastructure reuses antitrust's exported S4 classes and generics
## (`add_step()`, `final_result()`, `result_at()`) directly via
## `import(antitrust)`; only the trade-specific capability validation and
## exit-subset handling live here. Historical TradeFit models reject entry;
## the explicit TariffGameFit route assigns entrant tariffs using its policy
## default, entrant extras, or a simultaneous tariff field.

#' Define a post-calibration trade-policy counterfactual
#'
#' `counterfactual()` stores only supplied changes to the economic
#' environment, bundled as the single `CounterfactualStep` of a
#' `Counterfactual`. Demand, conduct, and model variants are deliberately
#' not counterfactual fields; use `update()` or `respecify()` for those
#' changes. Use `add_step()` to append further, sequential steps, including
#' steps from a previously constructed proposal.
#'
#' @param ownership For a `TariffGameFit`, a full vector of firm IDs or a
#'   named update for selected active products. Legacy trade fits do not
#'   support ownership changes.
#' @param costs Cost changes, unsupported unless registered.
#' @param exit Products to remove, or a logical active-product vector.
#' @param capacity Capacity changes, unsupported unless registered.
#' @param tariff A post-counterfactual tariff vector.
#' @param quota A post-counterfactual quota vector.
#' @param bargaining Bargaining-parameter changes, unsupported unless registered.
#' @param leader Leader changes, unsupported unless registered.
#' @param products Product-structure changes, unsupported unless registered.
#' @param quality A named numeric vector of proportional attractiveness
#' changes keyed by product label. Logit adds `log1p(quality)` to the
#' utility; CES multiplies its positive mean-value weight by `1 + quality`.
#' Verified for every registered trade model whose legacy class wraps a
#' Logit/CES-family
#'   antitrust demand system (moncom, tariff Bertrand/Cournot, second-score
#'   auction, bargaining, and LogitCap-descended quota); unsupported for
#'   AIDS and linear/loglin Cournot tariff models, which have no `meanval`.
#' @param entry An entrant specification. Entry is available through the
#'   explicit `TariffGameFit` route for its implemented ordinary output models;
#'   historical `TradeFit`, quota, and native coordination entry remain
#'   unsupported. Entrant extra `tariff` overrides the fit's `entrant_tariff`
#'   default, and a simultaneous `tariff` field overrides both.
#' @param core Core-firm IDs for native CoreFringe tariff games.
#' @param ... Optional `label` for display and lookup by `result_at()`,
#'   passed to antitrust. Model specification fields are rejected.
#' @return A `Counterfactual` object with exactly one `CounterfactualStep`.
#' @md
#' @examples
#' source_fit <- antitrust::specify("logit", "bertrand", prices = c(2, 2.2, 2.4),
#'   ownerPre = c("A", "B", "C"), insideSize = 100,
#'   parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2)))
#' fit <- as_trade_fit(source_fit, cost_basis = "effective", margin_basis = "net_revenue")
#' proposal <- counterfactual(tariff = c(.20, 0, 0), label = "Tariff")
#' calcPrices(simulate(fit, proposal), preMerger = FALSE)
#' @export
counterfactual <- function(ownership = NULL, costs = NULL, exit = NULL,
                           capacity = NULL, tariff = NULL, quota = NULL,
                           bargaining = NULL, leader = NULL, products = NULL,
                           quality = NULL, entry = NULL, core = NULL, ...) {
    ## Counterfactual objects and add_step() are shared neutral infrastructure
    ## owned by antitrust.  Trade policy restrictions are checked only when a
    ## TradeFit reaches simulate(), where the active policy/model is known.
    antitrust::counterfactual(
        ownership = ownership, costs = costs, exit = exit,
        capacity = capacity, tariff = tariff, quota = quota,
        bargaining = bargaining, leader = leader, products = products,
        quality = quality, entry = entry, core = core, ...
    )
}

#' Combine non-conflicting counterfactual changes into one simultaneous step
#'
#' `combine_counterfactuals()` merges the single steps of several one-step
#' `Counterfactual` objects into one simultaneous `CounterfactualStep`,
#' erroring if any field is supplied with conflicting values. Combining
#' multi-step `Counterfactual` objects is ambiguous and is rejected
#' explicitly; use `add_step()` to sequence changes instead. Supplied step
#' labels are combined by antitrust.
#'
#' @param ... `Counterfactual` objects, each with exactly one step.
#' @return A one-step `Counterfactual`.
#' @md
#' @examples
#' source_fit <- antitrust::specify("logit", "bertrand", prices = c(2, 2.2, 2.4),
#'   ownerPre = c("A", "B", "C"), insideSize = 100,
#'   parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2)))
#' fit <- as_trade_fit(source_fit, cost_basis = "effective", margin_basis = "net_revenue")
#' tariff <- counterfactual(tariff = c(.20, 0, 0))
#' efficiency <- counterfactual(costs = c(Prod1 = -.05))
#' result <- simulate(fit, combine_counterfactuals(tariff, efficiency))
#' tariff_accounts(result)[, c("product", "tau", "physical_cost")]
#' @export
combine_counterfactuals <- function(...) {
    antitrust::combine_counterfactuals(...)
}

.counterfactual_subset <- function(exit, n, labels = NULL) {
    if (is.null(exit)) return(rep(TRUE, n))
    if (is.logical(exit)) {
        if (length(exit) != n) stop("'exit' must be a length-k logical vector")
        return(exit)
    }
    if (is.character(exit)) {
        if (is.null(labels) || any(!exit %in% labels)) {
            stop("character 'exit' values must match fitted product labels")
        }
        exit <- match(exit, labels)
    }
    if (!is.numeric(exit) || anyNA(exit) || any(exit < 1) ||
        any(exit > n) || any(exit != as.integer(exit))) {
        stop("'exit' must contain valid product indices or labels")
    }
    active <- rep(TRUE, n)
    active[as.integer(exit)] <- FALSE
    active
}

## Every trade tariff/quota class that wraps a Logit/CES-family antitrust
## demand system has been calibrated and quality-shocked directly to
## confirm the post-shock FOC residual is at machine precision: bare
## Logit/CES moncom (TariffMonComLogit/CES), LogitALM/CESALM-descended
## tariff Bertrand (TariffLogit/CES), Logit(ALM)Cournot-descended tariff
## Cournot (TariffLogitCournot/ALM), second-score auction
## (Tariff2ndLogit), bargaining (TariffBargainingLogit/CES), and
## LogitCap-descended quota (QuotaLogit). Trade has no nested-demand
## registry entries, so that family (in scope on the antitrust side)
## simply does not arise here.
.quality_supported_trade_classes <- c(
    "TariffMonComLogit", "TariffMonComCES",
    "TariffLogit", "TariffCES",
    "TariffLogitCournot", "TariffLogitCournotALM",
    "Tariff2ndLogit",
    "TariffBargainingLogit", "TariffBargainingCES",
    "QuotaLogit"
)

.validate_counterfactual_step <- function(step, spec) {
    capabilities <- .trade_counterfactual_capabilities(spec)
    unsupported <- names(step@changes)[!vapply(names(step@changes), function(name) {
        isTRUE(capabilities[[name]])
    }, logical(1))]
    if (length(unsupported)) {
        stop("model '", spec$id, "' does not support counterfactual field(s): ",
             paste(unsupported, collapse = ", "))
    }
    invisible(step)
}

.validate_counterfactual <- function(cf, spec) {
    for (step in cf@steps) .validate_counterfactual_step(step, spec)
    invisible(cf)
}

.resolve_named_shock <- function(values, labels, subset, field_name, default = 0) {
    if (is.null(names(values)) || any(!nzchar(names(values)))) {
        stop("'", field_name, "' must be a named vector (product label = value) once the market has changed dimension via exit")
    }
    if (anyDuplicated(names(values))) {
        stop("'", field_name, "' contains duplicate product labels")
    }
    unknown <- setdiff(names(values), labels)
    if (length(unknown)) {
        stop("'", field_name, "' references unknown product label(s): ",
             paste(unknown, collapse = ", "))
    }
    active_labels <- labels[subset]
    excluded <- setdiff(names(values), active_labels)
    if (length(excluded)) {
        stop("'", field_name, "' references product(s) that are not active (exited): ",
             paste(excluded, collapse = ", "))
    }
    full <- stats::setNames(rep(default, length(labels)), labels)
    full[names(values)] <- values
    full
}

.apply_quality <- function(model, quality) {
    if (!(class(model)[[1L]] %in% .quality_supported_trade_classes)) {
        stop("'quality' is only supported for trade models of exact class ",
             paste(.quality_supported_trade_classes, collapse = ", "),
             "; this fit is class '", class(model)[[1L]], "'")
    }
    labels <- .trade_slot(model, "labels")
    subset <- .trade_slot(model, "subset", rep(TRUE, length(labels)))
    unknown <- setdiff(names(quality), labels)
    if (length(unknown)) {
        stop("'quality' references unknown product label(s): ", paste(unknown, collapse = ", "))
    }
    active_labels <- labels[subset]
    excluded <- setdiff(names(quality), active_labels)
    if (length(excluded)) {
        stop("'quality' references product(s) that are not active (exited): ",
             paste(excluded, collapse = ", "))
    }
    if (any(!is.finite(quality) | quality <= -1)) {
        stop("'quality' values must be finite and greater than -1")
    }
    meanval <- model@slopes$meanval
    idx <- match(names(quality), labels)
    if (methods::is(model, "CES")) {
        ## CES mean values are positive demand weights, so retain the
        ## multiplicative proportional convention.
        meanval[idx] <- meanval[idx] * (1 + quality)
    } else if (methods::is(model, "Logit")) {
        ## Logit mean values are utilities: a proportional choice-weight
        ## shock is an additive log(1 + quality) shift.
        meanval[idx] <- meanval[idx] + log1p(quality)
    } else {
        stop("'quality' is unsupported for this trade demand model")
    }
    model@slopes$meanval <- meanval
    model
}

.counterfactual_attach <- function(result, fit, cf) {
    # Entry and quality change the common demand primitives. A baseline
    # check must evaluate the original market, before those changes.
    if (any(c("entry", "quality") %in% names(cf@steps[[1L]]@changes)))
        attr(result, "equilibrium_baseline") <- fit@model
    attr(result, "counterfactual") <- list(
        model_spec = fit@spec,
        fields = cf
    )
    result
}
