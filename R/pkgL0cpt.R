#' @_PACKAGE
#'
#' @name L0cpt-package
#' @title A package for L0 constrained change point approximation
#' @description
#' L0 penalty is useful for change point detection, commonly referred to as L0 penalized
#' and L0 constraint problems. The L0 penalized problem which applies the hyperparameter \eqn{\lambda},
#' is illustrated below:
#' \deqn{\underset{1=t_0<t_1<\cdots<t_K<t_{K+1}=n+1}{\arg\min} \sum_{k=1}^{K+1} \sum_{i=t_{k-1}}^{t_k-1}\left(y_i-\bar{y}_{(t_{k-1}:t_k-1)}\right)^2 + \lambda K}
#' In practice, rather than selecting \eqn{\lambda} within an appropriate range, the number of change points
#' (a positive integer \eqn{\boldsymbol{s}}) is more feasible and convenient in the L0 constraint model:
#' \deqn{\underset{1=t_0<t_1<\cdots<t_{\hat{K}}<t_{\hat{K}+1}=n+1}{\min} \sum_{k=1}^{\hat{K}+1} \sum_{i=t_{k-1}}^{t_k-1}\left(y_i-\bar{y}_{(t_{k-1}:t_k-1)}\right)^2, \quad \text{subject to } \hat{K} = \boldsymbol{s}}
#' For such L0 constraint problems, we employ a splicing-based approach to design algorithms for
#' processing. This package has the following five main methods:
#' \describe{
#' \item{\strong{With fixed change points }}{\eqn{\quad}Fit a piecewise constant estimated trend
#' with a given number of change points.}
#' \item{\strong{With optimal change points }}{\eqn{\quad}Fit a piecewise constant estimated trend
#' with a maximum number of change points, and select the optimal estimated trend using appropriate
#' information criteria.}
#' \item{\strong{Simulated data }}{\eqn{\quad}Generate piecewise constant data.}
#' \item{\strong{Print/coef }}{\eqn{\quad}Print a summary of the change point detection and trend
#' estimation results.}
#' \item{\strong{Plot }}{\eqn{\quad}Plot a summary of the trend estimation results.}
#' }
#' @details
#' \itemize{
#' \item{Due to the connection between L0 constraint problems and L0 penalty problems, and considering
#' that the sparsity of change points is is more meaningful in practical applications than the selection
#' of the hyperparameter \eqn{\lambda}. We focus on the constraint that reflects our aim to achieve the
#' estimated trend and change-point estimator with a given number of change points.}
#' }
#' @references
#' Harchaoui Z and Lévy-Leduc C. Multiple change-point estimation with a total variation penalty.
#' Journal of the American Statistical Association (2010).
#'
#' Qian J and Su L. Shrinkage estimation of regression models with multiple structural.
#' Econometric Theory (2016).
NULL
