#Question 1

library(foreach)
library(doParallel)

calculator <- function() {
  
  samp <- rexp(10,1)
  m <- mean(samp)
  v <- var(samp)
  
  return(c(m, v))
}

result <- foreach(i = 1:100, .combine = rbind) %do% {calculator()}

#Question 2

B <- 1000

#serial

median_bootstap <- function(data,b = 1000) {
  bmedians <- c()
  
  for(i in 1:b) {
    bsample <- sample(data, length(data), replace = TRUE)
    bmedian <- median(bsample)
    bmedians <- c(bmedians, bmedian)
  }
  
  return(bmedians)
}

system.time({median_bootstap(galaxies, B)})

#parallel

c1 <- makeCluster(2)
registerDoParallel(c1)

system.time({
  
foreach(i = 1:B, .combine = c, .packages = 'MASS') %dopar% {
  
  bootsample <- sample(galaxies, length(galaxies), replace = TRUE)
  median(bootsample)
  
}
  
})

stopCluster(c1)

#Question 3

c2 <- makeCluster(2)
registerDoParallel(c2)

foreach(i = 1:B, .combine = rbind) %dopar% {
  
  exp_sample <- rexp(50, 1)
  bootsample <- sample(exp_sample, length(exp_sample), replace = TRUE)
  q1 <- quantile(exp_sample, probs = c(0.025))
  q2 <- quantile(exp_sample, probs = c(0.975))
  
  (1 > q1) & (1 < q2)
  
}

stopCluster(c2)

#Question 4

set.seed(1234)

c3 <- makeCluster(2)
registerDoParallel(c3)

foreach(r = irnorm(5, count = 3), .combine = rbind) %dopar% {max(r)}

stopCluster(c3)

#Question 5

X <- rbind(rnorm(5), rnorm(5), rnorm(5))

c4 <- makeCluster(2)
registerDoParallel(c4)

system.time({
  Sys.sleep(1)
parApply(c4, X = X, MARGIN = 1, FUN = max)
})

stopCluster(c4)

c5 <- makeCluster(2)
registerDoParallel(c5)

system.time({
  Sys.sleep(1)
foreach(r = irnorm(5, count = 3), .combine = cbind) %dopar% {max(r)}
})

stopCluster(c5)

system.time({
  Sys.sleep(1)
replicate(3, max(rnorm(5)))
})

