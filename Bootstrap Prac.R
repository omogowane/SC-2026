library(MASS)

gal <- galaxies

hist(galaxies, breaks = 20)

tobs <- median(gal)

B <- 10000

tboot <- c()

for (i in 1:B) {
  samp <- sample(gal, length(gal), replace = T)
  med <- median(samp)
  tboot <- c(tboot, med)
}

bias_estimate <- mean(tboot) - tobs

sd_tboot <- sd(tboot)

hist(tboot)

a <- 0.05

q1 <- quantile(tboot, probs = c(a/2))

q2 <- quantile(tboot, probs = c(1 - (a/2)))

bq1<- 2*(tobs) - quantile(tboot, probs = 1 - (a/2))

bq2 <- 2*(tobs) - quantile(tboot, probs = a/2)

tobs2 <- mean(gal)

tboot2 <- c()

for (i in 1:B) {
  samp <- sample(gal, length(gal), replace = T)
  mean_samp <- mean(samp)
  tboot2 <- c(tboot2, mean_samp)
}