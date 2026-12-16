#' @title Deprecated graphical interface
#' @description Use \code{competitiontoolbox::ct_shiny()} to launch the
#'   separately installed graphical interface.
#' @name trade_shiny-deprecated
#' @seealso \code{\link{trade-deprecated}}
#' @keywords internal
NULL

#' @rdname trade-deprecated
#' @param ... Ignored. Retained for compatibility with older scripts.
#' @return \code{trade_shiny()} issues a deprecation warning and returns
#'   its message invisibly.
#' @section \code{trade_shiny}:
#' Use \code{competitiontoolbox::ct_shiny()} to launch the interface.
#' @export
trade_shiny <- function(...) {
  .Deprecated("competitiontoolbox::ct_shiny")
}
