#'@title S4 classes to model quotas
#'@description Extend classes from the \pkg{antitrust} package to accommodate quotas.
#'@slot quotaPre For QuotaCournot, a matrix containing  \strong{current} plant-level (rows) AND product-level (columns) quotas.
#'Default is a matrix of 0s.  For all other classes,  a vector containing \strong{current} product-level  quotas.
#'Quotas are expressed as a proportion of baseline output.
#'Default is a vector of Infs.
#'@slot quotaPost For QuotaCournot, a matrix containing  \strong{new} plant-level (rows) AND product-level (columns) quotas.
#'Default is a matrix of Infs.  For all other classes,   a vector containing \strong{new} product-level  quotas.
#'quotas are expressed as a proportion of baseline output.
#'Default is a vector of Infss.
#'@name Quota-classes

NULL

.validate_stored_quota <- function(pre, post) {
  if (!is.numeric(pre) || !is.numeric(post) || anyNA(pre) || anyNA(post) ||
      any(pre < 0) || any(post < 0)) {
    stop("Stored quotas must be non-negative, with Inf representing no quota")
  }
  TRUE
}

#'@rdname Quota-classes
#' @export
setClass("QuotaCournot", contains = "Cournot",
         representation=representation(
                        quotaPre       = "matrix",
                        quotaPost       = "matrix"),
         validity = function(object){


           if(!isTRUE(all.equal(dim(object@quotaPre), dim(object@quantities))) ||
              !isTRUE(all.equal(dim(object@quotaPost), dim(object@quantities)))
           ){
           stop("'quotaPre' and 'quotaPost' must have the same dimensions as 'quantities'")
           }
           .validate_stored_quota(object@quotaPre, object@quotaPost)
         })

#'@rdname Quota-classes
#' @export
setClass("QuotaLogit", contains = "LogitCapALM",
         representation=representation(
           quotaPre       = "numeric",
           quotaPost       = "numeric"),
         validity = function(object){

           n <- length(object@shares)
           if (!is.null(dim(object@quotaPre)) || !is.null(dim(object@quotaPost)) ||
               length(object@quotaPre) != n || length(object@quotaPost) != n) {
             stop("Quota lengths must match the number of products")
           }
           .validate_stored_quota(object@quotaPre, object@quotaPost)
         })



#'@rdname Quota-classes
#' @export
setClassUnion("QuotaBertrand", c("QuotaLogit"))


