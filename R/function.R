
solMat <- function(n, q, A){
  if ( !(q %in% c(0,1)) ){
    stop("The specified order is not supported")
  }
  if( min(A)<1 | max(A)>n ){
    stop("
The maximum possible range for the set indicators should be within {1,2,...,n}")
  }
  k = length(A)
  m = as.numeric(k)
  m = n + 1 - A
  phi = matrix(0, k, k)
  if(q == 0){
    if(k == 1){
      phi[1,1] = 1/m[1]
      return(phi)
    }
    if(k == 2){
      phi[1,1] = m[2]
      phi[1,2] = -m[2]
      phi[2,1] = -m[2]
      phi[2,2] = m[1]
      phi = phi/(m[2]*(m[1]-m[2]))
      return(phi)
    }
    for(i in 1:k){
      if(i == 1){
        phi[1,1] = 1/(m[1]-m[2])
        phi[1,2] = -1/(m[1]-m[2])
        next
      }
      if(i == k){
        phi[k,(k-1)] = -1/(m[(k-1)]-m[k])
        phi[k,k] = 1/(m[(k-1)]-m[k])+1/m[k]
        break
      }
      phi[i,(i-1)] = -1/(m[(i-1)]-m[i])
      phi[i,i] = 1/(m[(i-1)]-m[i])+1/(m[i]-m[(i+1)])
      phi[i,(i+1)] = -1/(m[i]-m[(i+1)])
    }
    return(phi)
  }
  if (q == 1) {
    for (j in 1:k) {
      for (i in j:k) {
        if (j == i) {
          phi[i, j] <- m[j] * (m[j] + 1) * (2 * m[j] + 1) / 6
        } else {
          phi[i, j] <- m[i] * (m[i] + 1) * (3 * m[j] - m[i] + 1) / 6
        }
      }
    }
    phi <- phi + t(phi) - diag(diag(phi))
    phi <- solve(phi)
    return(phi)
  }
}


ybeta <- function(beta=beta,q=q){
  if(q == 0){
    return(cumsum(beta))
  }
  if(q == 1){
    return(cumsum(cumsum(beta)))
  }
}

Dy <- function(y=y,q=q,U=U){
  if(q == 0){
    D = U-rev(cumsum(rev(y)))
    return(D)
  }
  if(q == 1){
    D = U-rev(cumsum(cumsum(rev(y))))
    return(D)
  }
}

Harray <- function(n, A, q) {
  Hres = numeric(n)
  m = length(A)
  if(m == 0){
    A0 = c(1,n+1)
  }else{
    A0 = c(1,A,n+1)
  }
  for(i in 1:(m+1)){
    if(i == 1){
      Hres[A0[1]] = 1
    }else{
      Hres[A0[i]] = (A0[i+1]-A0[i])*(A0[i]-A0[i-1])/(A0[i+1]-A0[i-1])
    }
    for (j in (A0[i]+1):(A0[i+1]-1)) {
      Hres[j] = (j - A0[i])*(A0[i+1] - j)/(A0[i+1]-A0[i])
    }
  }
  return(Hres)
}
