#'@title Initialize Methods
#'@description Initialize methods for the \code{TariffBertrand} and \code{TariffCournot} classes
#' @param .Object an instance of class \code{TariffBertrand} or \code{TariffCournot}
#' @param ... arguments to pass to initialize
#' @name initialize-methods
#'@include QuotaClasses.R
NULL

# Retain upstream validity checks, suppressing only merger-specific warnings.
.initialize_trade <- function(.Object, ...) {
  withCallingHandlers({
    .Object <- callNextMethod()
    validObject(.Object)
    .Object
  }, warning = function(w) {
    msg <- conditionMessage(w)
    if (grepl("'ownerPost' and 'ownerPre' are the same", msg, fixed = TRUE) ||
        grepl("positive values of 'mcDelta' imply an INCREASE in marginal costs",
              msg, fixed = TRUE)) {
      invokeRestart("muffleWarning")
    }
  })
}

#' @rdname initialize-methods
#' @export
setMethod("initialize", "TariffBertrand", .initialize_trade)

#' @rdname initialize-methods
#' @export
setMethod("initialize", "QuotaBertrand", .initialize_trade)

#' @rdname initialize-methods
#' @export
setMethod("initialize", "TariffLogitCournotModels", .initialize_trade)

#' @rdname initialize-methods
#' @export
setMethod("initialize", "TariffCournot", .initialize_trade)
