#' @title Retired Shiny launcher
#' @description This function issues a deprecation warning and returns invisibly.
#' @details Install the separate competitiontoolbox package and call
#'   \code{competitiontoolbox::ct_shiny()} to launch the interface.
#' @name trade_shiny-deprecated
#' @seealso \code{\link{trade-deprecated}}
#' @keywords internal
NULL

#' @rdname trade-deprecated
#' @section \code{trade_shiny}:
#' For \code{trade_shiny}, use \code{competitiontoolbox::ct_shiny()}.
#' @export
trade_shiny <- function() {
  .Deprecated("competitiontoolbox::ct_shiny")
  invisible(NULL)
}
