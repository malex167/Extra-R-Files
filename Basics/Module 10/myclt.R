myclt=function(n,iter) # sample size n
{
  y <- runif(n*iter,0,1) # random sample
  data <- matrix(y,nr=n,nc=iter,byrow=TRUE) # Hold the data
  sm=apply(data,2,sum) # apply sum to columns
  hist(sm) # Histogram of the Sums
  sm
}

w=myclt(n=2,iter=10000) 
