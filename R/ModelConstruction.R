#' Construct a model using the shared antitrust generics
#'
#' Use \code{trade::model_spec()} to choose the model. Pass named inputs to
#' \code{\link[antitrust]{calibrate_model}} or \code{\link[antitrust]{specify_model}}.
#' The specification fixes the policy. Use \code{\link{supportedModels}}
#' to check whether the model accepts structural parameters. Supply the
#' inputs documented in \code{\link{calibrate}} or \code{\link{specify}}.
#' @name calibrate_model
#' @aliases specify_model
#' @importFrom antitrust calibrate_model specify_model
#' @export calibrate_model specify_model
NULL

#' @export
calibrate_model.trade_model_spec <- function(spec, ...) {
    calibrate(demand = spec, ...)
}

#' @export
specify_model.trade_model_spec <- function(spec, ...) {
    specify(demand = spec, ...)
}
