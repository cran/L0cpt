#' @title Extract the fitted coefficients of beta
#' @description Extracts the coefficients of the estimated beta under the constraint of a given number
#' of change points.
#' @param object The output of L0cptfix
#' @param ... ignore
#' @method coef L0cptfix
#' @return The non-zero coefficient values of the vector beta in the process.
#' @examples
#' n = 500
#' sigma = 0.7
#' tau = c(0.1, 0.25, 0.3, 0.4, 0.7, 0.85, 0.95)
#' h = c(-1, 5, 3, 0, -1, 2, 0, -1)
#' seed = 50
#' blocksdata = SimuBlocks(n, sigma, seed, tau, h)
#'
#' k = 7
#' first = 0
#' last = 1
#' blocksdatafit_fix = L0cpt.fix(blocksdata$y, k, first, last)
#' coef(blocksdatafit_fix)
#'
#' @export
coef.L0cptfix <- function(object, ...){
  beta0 <- object$betak
  betatrue <- beta0[beta0 != 0]
  return(list(coefficient = betatrue))
}

#' @title Extract the optimal coefficients of beta
#' @description Extracts the coefficients of the estimated beta under the optimal change points.
#' @param object The output of L0cptopt
#' @param ... ignore
#' @method coef L0cptopt
#' @return The non-zero coefficient values of the vector beta in the process.
#'
#' @examples
#' n = 500
#' sigma = 0.7
#' tau = c(0.1, 0.25, 0.3, 0.4, 0.7, 0.85, 0.95)
#' h = c(-1, 5, 3, 0, -1, 2, 0, -1)
#' seed = 50
#' blocksdata = SimuBlocks(n, sigma, seed, tau, h)
#'
#' kmax = 15
#' first = 0
#' last = 1
#' blocksdatafit_opt = L0cpt.opt(blocksdata$y, kmax, first, last, "bic")
#' coef(blocksdatafit_opt)
#'
#' @export
coef.L0cptopt <- function(object, ...){
  beta0 <- object$betaopt
  betatrue <- beta0[beta0 != 0]
  return(list(coefficient = betatrue))
}
