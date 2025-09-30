library(readxl)
library(tidyverse)
library(dplyr)
library(invgamma)
depressed_data <- read_excel("C:\\Users\\cjmsp\\Desktop\\Stat 251\\projectdata.xlsx")
set.seed(101)

depressed <- depressed_data |>
  dplyr::select(depressed2, weightdif) |>
  filter(depressed2 == 1) |>
  na.omit()
length(depressed$weightdif)
depresseddif <- depressed$weightdif

notdepressed <- depressed_data |>
  dplyr::select(depressed2, weightdif) |>
  filter(depressed2 == 0) |>
  na.omit()
length(notdepressed$weightdif)
notdepresseddif <- notdepressed$weightdif

mean(depresseddif)
sd(depresseddif)
plot(density(depresseddif), xlim=c(-50, 50), main='Depressed Individuals
     Weight Change',
     xlab='Weight Change f(y|mu,sigma^2)', col='royalblue2')



mean(notdepresseddif)
sd(notdepresseddif)
plot(density(notdepresseddif), xlim=c(-50, 50), main='Non-Depressed Individuals
     Weight Change',
     xlab='Weight Change f(y|mu,sigma^2)', col='firebrick2')
# Priors for mu depressed
# M <- -5
# V <- 5^2
plot(density(rnorm))


# IG for sigma^2 depressed
# a 15
# b 500
plot(0:100, dinvgamma(0:100, 15, rate= 500), type='l')

# Priors for mu notdepressed
# m <- 5
# v <- 5^2

# IG for sigma^2 depressed
# a 15
# b 500


gibbs <- function(data, m=-5,v=5^2,a=15,b=500,M=10000, burn=1000){
  # m <- 0
  # v <-10000
  # a <- 1
  # b<- 1
  
  ybar <- mean(data)
  n <- length(data)
  
  mu <- numeric()
  sigma2 <- numeric()
  
  #initial values randomly generated
  mu[1] <- rnorm(1, ybar, 10)
  sigma2[1] <- rnorm(1, var(data), 100)
  
  
  for(i in 2:M) {
    #update sigma2
    astar <- a + .5*n
    bstar <- b + .5*sum((data-mu[i-1])^2)
    sigma2[i] <- rinvgamma(1, shape=astar, rate=bstar)
    
    #update mu
    mstar <- (n*ybar/sigma2[i] + m/v)/(n/sigma2[i]+1/v)
    vstar <- 1/(n/sigma2[i] + 1/v)
    mu[i] <- rnorm(1, mstar, sqrt(vstar))
  }
  
  cbind(mu, sigma2)[-c(1:burn),]
  
}
depressedpost <- gibbs(depresseddif, m=-5,v=5^2,a=15,b=500,M=10000, burn=1000)
plot(depressedpost[,1], type='l')
plot(depressedpost[,2], type='l')
acf(depressedpost[,1])
acf(depressedpost[,2])


mean(depressedpost[,1] <0)

notdepressedpost <- gibbs(notdepresseddif, m=5, v=5^2, a=15, b=500, M= 10000, burn=1000)
plot(notdepressedpost[,1], type='l')
plot(notdepressedpost[,2], type='l')
acf(notdepressedpost[,1])
acf(notdepressedpost[,2])

mean(notdepressedpost[,2])
mean(notdepressedpost[,1])

quantile(depressedpost[,1], c(.025, .975))
quantile(depressedpost[,2], c(.025, .975))
quantile(notdepressedpost[,1], c(.025, .975))
quantile(notdepressedpost[,2], c(.025, .975))

dif <- depressedpost[,1]- notdepressedpost[,1]
mean(dif)
quantile(dif, c(.025, .975))

ratiovar <- depressedpost[,2]/notdepressedpost[,2]
mean(ratiovar)
quantile(ratiovar, c(.025, .975))

dep.pred <- rnorm(1000, depressedpost[,1], sqrt(depressedpost[,2]))
plot(density(dep.pred))

notdep.pred <- rnorm(1000, notdepressedpost[,1], sqrt(notdepressedpost[,2]))
plot(density(notdep.pred))