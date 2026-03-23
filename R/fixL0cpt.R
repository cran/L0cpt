Splicing <- function(A=A,I=I,k=k,y=y,q=q,U=U,first=first,last=last,M=M){
  n = length(y)
  All = 1:n
  S = 1:(q+1)
  AS = (q+2):n
  low = ceiling(first*n)
  high = floor(last*n)
  AS0 = intersect(low:high,AS)

  eps1 = rep(0,n)
  eps2 = rep(0,n)
  Al = sort(union(S,A),decreasing = FALSE)
  beta = rep(0,n)
  beta[Al] = solMat(n=n,q=q,A=Al)%*%U[Al]
  yhat = ybeta(beta=beta,q=q)
  D = Dy(y=yhat,q=q,U=U)/n
  H = Harray(n,sort(A),q)
  eps1 = ((beta)^2)*H
  eps2 = D^2/H
  L = sum((y-yhat)^2)
  for(j in 1:min(M, floor(k/4))){
    A0 = as.vector(A[order(eps1[A],decreasing = F)[1:j]])
    I00 = intersect(I,AS0)
    I0 = as.vector(I00[order(eps2[I00],decreasing = T)[1:j]])
    Anew = c(setdiff(A,A0),I0)
    Inew = c(setdiff(I,I0),A0)
    Alnew = sort(union(Anew,S),decreasing = FALSE)
    betanew = rep(0,n)
    betanew[Alnew] = solMat(n=n,q=q,A=Alnew)%*%U[Alnew]
    yhatnew = ybeta(beta=betanew,q=q)
    Lnew = sum((y-yhatnew)^2)
    if(L-Lnew>0){
      A = Anew
      I = Inew
      beta = betanew
      L = Lnew
      yhat = ybeta(beta=beta,q=q)
      D = Dy(y=yhat,q=q,U=U)/n
      H = Harray(n,sort(A),q)
      eps1 = ((beta)^2)*H
      eps2 = D^2/H
    }
  }
  return(list(A=A,I=I,beta=beta))
}

InvL0TFk <- function(A0=A0,y=y,q=q,k=k,U=U,first=first,last=last,M=M,max.step=50){
  n = length(y)
  All = 1:n
  S = 1:(q+1)
  AS = (q+2):n
  I0 = setdiff(AS,A0)
  for(j in 1:max.step){
    m = Splicing(A=A0,I=I0,k=k,y=y,q=q,U=U,first=first,last=last,M=M)
    A = m$A
    I = m$I
    beta = m$beta
    if(identical(A,A0) & identical(I,I0)){
      break
    }else{
      A0 = A
      I0 = I
    }
  }
  yhat = ybeta(beta=beta,q=q)
  Ahat = sort(A,decreasing = FALSE)
  return(list(betak=beta,yk=yhat,Ak=Ahat))
}

InverseL0TF <- function(y=y,kmax=kmax,first=0,last=1,M=M){
  q = 0
  n = length(y)
  All = 1:n
  S = 1:(q+1)
  AS = (q+2):n
  low = ceiling(first*n)
  high = floor(last*n)
  AS0 = intersect(low:high,AS)
  A0 = NULL
  I0 = setdiff(AS,A0)

  beta.all = NULL
  y.all = NULL
  A.all = list()
  mse = as.numeric(kmax)
  sic = as.numeric(kmax)
  eps = as.numeric(n)
  if(q == 0){
    U = rev(cumsum(rev(y)))
  }
  Al = sort(union(S,A0),decreasing = FALSE)
  beta = rep(0,n)
  beta[Al] = solMat(n=n,q=q,A=Al)%*%U[Al]
  D = Dy(y=ybeta(beta=beta,q=q),q=q,U=U)/n
  H = Harray(n,sort(A0),q)
  eps = D^2/H
  I00 = intersect(I0,AS0)
  A0 = union(A0,I00[which.max(eps[I00])])
  for(j in 1:kmax){
    result = InvL0TFk(A0=A0,y=y,q=q,k=j,U=U,first=first,last=last,M=M)
    beta.all = cbind(beta.all,result$betak)
    y.all = cbind(y.all,result$yk)
    A0 = result$Ak
    I0 = setdiff(AS,A0)
    A.all[[j]] = A0 - 1
    D = Dy(y=as.vector(y.all[,j]),q=q,U=U)/n
    H = Harray(n,sort(A0),q)
    eps = D^2/H
    I00 = intersect(I0,AS0)
    A0 = union(A0,I00[which.max(eps[I00])])
  }
  mse = colMeans((y-y.all)^2)
  df = 1:kmax + q + 1
  sic = n*log(mse) + 2*log(log(n))*log(n)*df
  bic = n*log(mse) + 2*log(n)*df
  return(list(beta.all=beta.all,y.all=y.all,A.all=A.all,
              sic=sic,bic=bic,mse=mse))
}


#' @title The L0 change-point detection method with fixed change points
#' @description Fit the input data points to a piecewise constant trend with a given number of change points.
#' @param y The input data points
#' @param k The given number of change points
#' @param first The value ranges from 0 to 1. Represent the minimum percentile point where a change point may occur. If 'first' = 0.01, it means that change points cannot appear in the first 1\% of the data points. If 'first' = 0, there is no constraint on the position of the change point.
#' @param last The value ranges from 0 to 1. Represent the maximum percentile point where a change point may occur. If 'last' = 0.99, it means that change points cannot appear in the last 1\% of the data points. If 'last' = 1, there is no constraint on the position of the change point.
#' @param M The maximum number of exchange change-points in the splicing method. In the vast majority of cases, \eqn{M=5} is sufficient. If very high precision is desired, \eqn{M=\frac{k}{3}} or \eqn{\frac{k}{4}} can be considered.
#' @return
#' An S3 object of type "L0cptfix". A list containing the fitted trend results:
#' \item{y}{The input data points}
#' \item{betak}{The fitted \eqn{\hat{\boldsymbol{\beta}}} coefficients with the number of change points being \eqn{k} }
#' \item{yk}{The fitted trend with the number of change points being \eqn{k}}
#' \item{Ak}{The set of position indicators of the fitted change points with the number of change points being \eqn{k}}
#' @examples
#' tau = c(0.1, 0.3, 0.4, 0.7, 0.85)
#' h = c(-1, 5, 3, 0, -1, 2)
#' BlocksData <- SimuBlocks(n = 350, sigma = 0.2, seed = 50, tau = tau ,h = h)
#' res <- L0cpt.fix(y=BlocksData$y, k=5, first=0.01, last=1, M=5)
#' print(res$Ak)
#' print(BlocksData$setA)
#' plot(BlocksData$x, BlocksData$y, xlab="", ylab="")
#' lines(BlocksData$x, BlocksData$y0, col = "red")
#' lines(BlocksData$x, res$yk, col = "lightgreen")
#'
#' @seealso \code{\link{L0cpt.opt}}
#' @export
L0cpt.fix <- function(y=y, k=k, first=0, last=1, M=5){
  q = 0
  M = min(M, floor(k/4))
  if( first<0 | last>1 ){
    stop("
The maximum possible range for the change points should be within [0,1]")
  }
  if( length(y) <= k+q+1 ){
    stop("The number of data points should be greater than the number of change points")
  }
  res <- InverseL0TF(y=y, kmax=k, first=first, last=last, M=M)
  betak = res$beta.all[,k]
  Ak = sort(res$A.all[[k]])
  yk = res$y.all[,k]
  G = list(y=y,
           betak=betak,yk=yk,Ak=Ak)
  class(G) <- "L0cptfix"
  return(G)
}
