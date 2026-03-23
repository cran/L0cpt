#' @title The L0 change-point detection method with optimal change points
#' @description Fit the input data points to a piecewise constant trend with optimal change points.
#' @param y The input data points
#' @param kmax The maximum number of change points
#' @param first The value ranges from 0 to 1. Represent the minimum percentile point where a change point may occur. If 'first' = 0.01, it means that change points cannot appear in the first 1\% of the data points. If 'first' = 0, there is no constraint on the position of the change point.
#' @param last The value ranges from 0 to 1. Represent the maximum percentile point where a change point may occur. If 'last' = 0.99, it means that change points cannot appear in the last 1\% of the data points. If 'last' = 1, there is no constraint on the position of the change point.
#' @param penalty 'sic' or 'bic' penalty
#' @param M The maximum number of exchange change-points in the splicing method. In the vast majority of cases, \eqn{M=5} is sufficient. If very high precision is desired, \eqn{M=\frac{kmax}{3}} or \eqn{\frac{kmax}{4}} can be considered.
#' @return
#' An S3 object of type "L0cptopt". A list containing the fitted trend results:
#' \item{y}{The input data points}
#' \item{betaopt}{The fitted \eqn{\hat{\boldsymbol{\beta}}} coefficients with optimal change points }
#' \item{yopt}{The fitted trend with optimal change points}
#' \item{Aopt}{The set of position indicators of the fitted change points with optimal change points}
#' \item{kopt}{Optimal number of change points}
#' \item{ic}{'\code{sic}' or '\code{bic}' penalty.}
#' \item{kmax}{The maximum number of change points.}
#'
#' @details
#' Let the fitted trend be denoted as \eqn{\hat{\boldsymbol{y}}}, then \deqn{\text{sic} = n \times \log(\frac{1}{n}\|\boldsymbol{y}-\hat{\boldsymbol{y}}\|_2^2)+2\log(\log(n)) \times \log(n) \times \text{df}(\hat{\boldsymbol{y}})} and \deqn{\text{bic} = n \times \log(\frac{1}{n}\|\boldsymbol{y}-\hat{\boldsymbol{y}}\|_2^2)+2\times \log(n) \times \text{df}(\hat{\boldsymbol{y}}).}
#' The term \eqn{\text{df}(\hat{\boldsymbol{y}})} represents the degrees of freedom for the estimated trend, where \eqn{\text{df}(\hat{\boldsymbol{y}})=k+1}. Here, \eqn{k} refers to the number of change points in the estimated trend.
#'
#' @examples
#' tau = c(0.1, 0.3, 0.4, 0.7, 0.85)
#' h = c(-1, 5, 3, 0, -1, 2)
#' BlocksData <- SimuBlocks(n = 500, sigma = 0.2, seed = 50, tau = tau ,h = h)
#' res <- L0cpt.opt(y=BlocksData$y, kmax=20, first=0.01, last=1, penalty="bic", M=5)
#' print(res$Aopt)
#' print(BlocksData$setA)
#' plot(BlocksData$x, BlocksData$y, xlab="", ylab="")
#' lines(BlocksData$x, BlocksData$y0, col = "red")
#' lines(BlocksData$x, res$yopt, col = "lightgreen")
#'
#' @export
L0cpt.opt <- function(y=y, kmax=kmax, first=0, last=1, penalty="bic", M=5){
  q = 0
  M = min(M, floor(kmax/4))
  if ( !(penalty %in% c("bic","sic")) ){
    stop("The specified penalty is not supported")
  }
  if( first<0 | last>1 ){
    stop("
The maximum possible range for the change points should be within [0,1]")
  }
  if( length(y) <= kmax+q+1 ){
    stop("The number of data points should be greater than the number of change points")
  }
  res <- InverseL0TF(y=y, kmax=kmax, first=first, last=last, M=M)
  if(penalty == "bic"){
    kopt = which.min(res$bic)
  }
  if(penalty == "sic"){
    kopt = which.min(res$sic)
  }
  betaopt = res$beta.all[,kopt]
  Aopt = sort(res$A.all[[kopt]])
  yopt = res$y.all[,kopt]
  G = list(y=y,
           betaopt=betaopt,yopt=yopt,Aopt=Aopt,kopt=kopt,
           ic=penalty,
           kmax = kmax)
  class(G) <- "L0cptopt"
  return(G)
}
