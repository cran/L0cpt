#' @title Print L0cptfix object
#' @description Outputs the detected change point detection results.
#' @param x The output of L0cptfix
#' @param ... ignore
#' @method print L0cptfix
#' @details
#' For clarity of presentation, we retain only four decimal places for the fitted change point
#' positions normalized to the interval [0, 1].
#'
#' @return Prints a summary of the fitted change points in "L0cptfix" object.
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
#' print(blocksdatafit_fix)
#'
#' @export
print.L0cptfix <- function(x, ...){
  cpts <- x$Ak
  if(length(cpts)>0){
    cat(paste0('Change points have been identified at the indicators {', paste(cpts, collapse = ', ') , '}.'))
    cat('\n')
    cat('\n')
    cat(paste0('The fitted change point positions normalized to the [0, 1] interval are {',
               paste(round(cpts/length(x$y),4), collapse = ', ') , '}.'))
    cat('\n')
    cat('\n')
    cat(paste0('The total number of detected change points is ',length(cpts), ', as defined by the user.'))
  }else{
    cat(paste('Please enter a positive integer parameter k greater than 0 as the number of
              change points to detect and refit using the function L0cpt.fix.'))
  }
}

#' @title Print L0cptopt object
#' @description Outputs the optimal change point detection results.
#' @param x The output of L0cptopt
#' @param ... ignore
#' @method print L0cptopt
#' @details
#' For clarity of presentation, we retain only four decimal places for the fitted change point
#' positions normalized to the interval [0, 1].
#'
#' @return Prints a summary of the fitted change points in "L0cptopt" object.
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
#' print(blocksdatafit_opt)
#'
#' @export
print.L0cptopt <- function(x, ...){
  cpts <- x$Aopt
  IC <- x$ic
  if(length(cpts)>0){
    cat(paste0('Change points have been identified at the indicators {', paste(cpts, collapse = ','), '}.'))
    cat('\n')
    cat('\n')
    cat(paste0('The optimal change point positions normalized to the [0, 1] interval are {',
               paste(round(cpts/length(x$y),4), collapse = ', ') , '}.'))
    cat('\n')
    cat('\n')
    cat(paste0('The optimal number of detected change points is ', length(cpts) , ', as defined by the ', IC ,
               ' information criterion.'))
    cat('\n')
    cat('\n')
    cat(paste0('The maximum number of detected change points is ', x$kmax , ', as defined by the user.'))
  }else{
    cat(paste('Please enter a positive integer parameter kmax greater than 0 as the maximum number of
              change points to detect and refit using the function L0cpt.opt.'))
  }
}
