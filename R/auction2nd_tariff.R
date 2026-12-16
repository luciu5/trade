#'Tariff Simulation With A Second Score Procurement Auction Game
#'
#' Simulate the effect of tariffs when firms play a second score procurement auction game and consumer demand is Logit.
#'
#' @param demand A character vector indicating which demand system to use. Currently allows logit (default).
#' @param prices  A length k vector product prices.
#' @param quantities A length k vector of product quantities.
#' @param margins A length k vector of product margins. All margins must be in \strong{levels} (not w.r.t to price), or NA.
#' @param owner Required. EITHER a vector of length k whose values indicate which firm produced a product before the tariff OR a k x k matrix of pre-tariff ownership shares.
#' @param diversions  A k x k matrix of diversion ratios with diagonal elements equal to -1. Default is missing, in which case diversion according to revenue share is assumed.
#' @param mktElast A negative number equal to the industry baseline price elasticity. Default is NA .
#' @param tariffPre  A vector of length k where each element equals the \strong{current} \emph{ad valorem} tariff
#' (expressed as a proportion of the consumer price) imposed on each product. Default is 0, which assumes no tariff.
#' @param tariffPost  A vector of length k where each element equals the \strong{new}  \emph{ad valorem} tariff
#' (expressed as a proportion of the consumer price) imposed on each product. Default is 0, which assumes no tariff.
#' @param parmStart A vector of starting values for demand calibration.
#' @param priceStart A vector of length k whose elements equal initial guesses
#'  for prices. When omitted, valid baseline `prices` are used.
#' @param control.slopes A list of  \code{\link[stats]{optim}}  control parameters passed to the calibration routine optimizer (typically the \code{calcSlopes} method).
#' @param control.equ A list of  \code{\link[BB]{BBsolve}} control parameters passed to the non-linear equation solver (typically the \code{calcPrices} method).
#' @param labels A k-length vector of labels.
#' @param ... Additional options to feed to the \code{\link[BB]{BBsolve}} optimizer used to solve for equilibrium prices.
#'
#' @details
#'
#' Let k denote the number of products produced by all firms.
#' Using price, and quantity, information for all products
#'in each market, as well as margin information for at least
#' one product in each market, \code{auction2nd_tariff} is able to
#' recover the slopes and intercepts of a Logit demand system.
#' These parameters are then used to simulate the price
#' effects of an \emph{ad valorem} tariff under the assumption that the firms are playing a
#' 2nd score auction.
#'
#' Native one-offer-per-firm bidding and product-choice rules are preserved.
#' Tariffs must be uniform within each firm's active product portfolio.
#' Mixed-tariff portfolios are rejected pending a separate bidding-equilibrium
#' extension; tariffs may differ across firms.
#'
#' @seealso \code{\link{bertrand_tariff}} to simulate the effects of a tariff under a Bertrand pricing game and \code{\link{monopolistic_competition_tariff}} to simulate the effects of a tariff under monopolistic competition.
#'
#' @return \code{auction2nd_tariff} returns an instance of class \code{\linkS4class{Tariff2ndLogit}}
#' @references Simon P. Anderson, Andre de Palma, Brent Kreider, Tax incidence in differentiated product oligopoly,
#' Journal of Public Economics, Volume 81, Issue 2, 2001, Pages 173-192.
#' @examples
#' b <- antitrust::beer
#' # Treat the two OTHER categories as imports under a statutory 25 percent duty.
#' tau <- .20 * (b$product %in% c("OTHER-LITE", "OTHER-REG"))
#' # Illustrate win frequencies and conditional dollar margins using beer inputs.
#' result <- with(b, auction2nd_tariff(demand = "logit", prices = prices,
#'   quantities = 100 * shares, margins = margins * prices, owner = ownerPre,
#'   tariffPost = tau, labels = product))
#' 100 * calcPriceDelta(result, levels = FALSE)
#' @include ps-methods.R summary-methods.R
#' @export


auction2nd_tariff <- function(
  demand = c("logit"),
  prices,quantities,margins,
  owner=NULL,
  mktElast = NA_real_,
  diversions,
  tariffPre=rep(0,length(quantities)),
  tariffPost=rep(0,length(quantities)),
  priceStart,
  parmStart,
  control.slopes,
  control.equ,
  labels=paste("Prod",1:length(quantities),sep=""),
  ...){

  demand <- match.arg(demand)
  nprods <- length(quantities)
  tariffPre <- .normalize_tariff(tariffPre, nprods, "tariffPre")
  tariffPost <- .normalize_tariff(tariffPost, nprods, "tariffPost")
  owner <- .owner_to_matrix(owner, nprods,
                            "'owner' must be supplied as a length-k vector or k x k ownership matrix")

  shares <- quantities / sum(quantities)
  if (missing(parmStart)) {
    nm <- which(!is.na(margins))[1]
    parmStart <- c(-1 / (margins[nm] * prices[nm] * (1 - shares[nm])), .1)
  }
  if (missing(priceStart)) priceStart <- prices
  if (missing(diversions)) {
    diversions <- tcrossprod(1 / (1 - shares), shares)
    diag(diversions) <- -1
  }

  result <- new("Tariff2ndLogit", prices = prices, shares = shares,
                margins = margins, weights = rep(1, nprods),
                ownerPre = owner, ownerPost = owner, mktElast = mktElast,
                mcDelta = rep(0, nprods), subset = rep(TRUE, nprods),
                priceOutside = 0, priceStart = priceStart, diversion = diversions,
                shareInside = sum(shares), parmsStart = parmStart,
                tariffPre = tariffPre, tariffPost = tariffPost,
                insideSize = sum(quantities, na.rm = TRUE), labels = labels)
  result <- .trade_calibrate_model(result, control.slopes, control.equ)
  .trade_solve_prices(result, reuse = FALSE)
}
