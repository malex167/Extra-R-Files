LLN <- function(iter, p = 1/2, wind = 1000){
  graphics.off() # kill graphics
  L <- vector(mode = "numeric", length = iter) # set up a vector in memory
  LH <- L # (define another vector) Build on History vector
  
  for(i in 1:iter){
    L[i] <- sum(rbinom(n = i,size = 1, prob = p))
  }
  LH <- rbinom(iter, size = 1, prob = p)
  pest <- L/(1:iter) 
  pesth <- cumsum(LH)/(1:iter) # Make one history and see its parts
  deltan <- L - (1:iter)*p # L residuals
  m <- max(abs(deltan)) # Find the biggest residual
  
  windows();plot(pest,#MAC use quartz() instead of windows()
                 type = "b",
                 ylim = c(0,1),
                 xlab = "n",
                 main = expression(bar(x) == frac(sum(x[i],i == 1,n),n)))
  
  abline(h = p, lwd = 2, col = "Blue")
  
  windows();plot(pesth,
                 type = "b",
                 ylim = c(0,1),
                 xlab = "n",
                 ylab = "Estmate of p given history",
                 main = expression(bar(x) == frac(sum(x[i],i == 1,n),n)))
  
  
  abline(h = p, lwd = 2, col = "Blue")
  
  windows();plot(1:iter,
                 abs(deltan), 
                 type = "b", 
                 ylim = c(0,m*1.10),
                 xlab = "n",
                 ylab = "Size of success estimate - expected value",
                 main = expression(abs(sum(x[i], i == 1, n)-n*p)))
  abline(h = 0, lwd = 2, col = "Blue")
  
  bins <-  floor(iter/wind)
  windsig <- vector(mode = "numeric", length = bins)
  windmean <- windsig
  for(j in 1:bins){
    windsig[j] <- sd(pest[(1:wind) + wind*(j-1)])
    windmean[j] <- mean(abs(deltan)[(1:wind) + wind*(j-1)])
  }
  
  col <-  ifelse(diff(windmean) > 0, "Green", "Red")
  col <- c("Blue",col)
  windows()
  plot(1:bins*wind,
       windsig,
       type = "b",
       pch = 21, # plotting character 21 has a hole in the point
       cex = 2,
       bg = "yellow", # fill the hole with background color
       main = "Window standard deviation")
  
  windows()
  plot(1:bins*wind,
       windmean,
       type = "b",
       pch = 21,
       cex = 2,
       bg = col, 
       main = "Window mean of residual sizes")
  
  list(pest = pest,pesth = pesth, deltan = deltan, windsig = windsig)
}

out <- LLN(5000,p = 1/2, wind = 50)
