#'@title S4 classes to model quotas
#'@description Extend classes from the \pkg{antitrust} package to accommodate quotas.
#'@slot quotaPre Baseline quotas as multiples of baseline output. Use a plant-by-product matrix for QuotaCournot and a product vector otherwise. Inf means no quota and zero prohibits output.
#'@slot quotaPost Post-policy quotas in the same units and shape as quotaPre. Inf means no quota.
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


