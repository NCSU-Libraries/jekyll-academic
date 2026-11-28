rm(list=ls(all=T))
par(mar=c(3.5,3.5,1,4.5),mgp=c(2.4,0.8,0)) 

#################################################################################################
#################################################################################################

## Metropolis (independent proposal)

## sample from θ | x ∼ N (0, 1) using the Metropolis algorithm with proposal distribution q(φ)= Cau(φ | 0,1)
# sample from N (mu.p, sig.p^2 ) with the proposal Cau(0, loc.q)

ind_metropolis <- function(theta0=1, n=100, loc.q=1, mu.p=0, sig.p=1){
  # starting value theta_0 = start
  # run for n iterations
  # set up vector theta[] for the samples
  theta <- rep(NA,n)
  theta[1] <- theta0
  # count the number of accepted proposals
  accept <- 0
  #Main loop
  for (t in 2:n) {
    #pick a candidate value theta* from Cau(0, loc.q)
    theta.star <- rcauchy(1, 0, loc.q)
    #generate a random number between 0 and 1:
    u <- runif(1)
    # calculate acceptance probability:
    r <- (dnorm(theta.star,mu.p,sig.p)*dcauchy(theta[t-1],0,loc.q)) / (dnorm(theta[t-1],mu.p,sig.p) *dcauchy(theta.star,0,loc.q) )
    a <- min(r,1)
    #if u<a we accept the proposal; otherwise we reject
    if (u<a) {
      #accept
      accept <- accept+1
      theta[t] <- theta.star
    }
    else {
      #reject
      theta[t] <- theta[t-1]
    }
    #end loop
  }
  return(list("sample"=theta,"acc_ratio"=accept/n))
}  


# post1 <- ind_metropolis(1, n=10000, loc.q=0.5, mu.p=0, sig.p=1)
post1 <- ind_metropolis(10, 20000, loc.q=5, mu.p=10, sig.p=10)


post1_sample <- post1$sample
post1_ar <- post1$acc_ratio
post1_ar

plot(post1_sample,type="l")

post1_sample <- post1_sample[seq(1,10000,by=50)]

acf(post1$sample)

post1 <- ind_metropolis(start=10, n=50000, loc.q=5, mu.p=10, sig.p=10)

xs <- seq(-40,50,length=1000)
hist(post1_sample[-seq(1,1000)],breaks = 50,col="beige",freq=F,main="Metropolis sample")
lines(xs,dnorm(xs,10,10),lwd=2,col="darkviolet")



#################################################################################################
#################################################################################################

## independent Metropolis estimate mixture probability

m <- 15000 #length of chain
xt <- numeric(m)
# a <- 1 #parameter of Beta(a,b) proposal dist.
# b <- 1 #parameter of Beta(a,b) proposal dist.
a <- 5 #parameter of Beta(a,b) proposal dist.
b <- 2 #parameter of Beta(a,b) proposal dist.
p <- .8 #mixing parameter
n <- 1000 #sample size
mu <- c(0, 5) #parameters of the normal densities
sigma <- c(1, 1)
# generate the observed sample
i <- sample(1:2, size=n, replace=TRUE, prob=c(p, 1-p))
x <- rnorm(n, mu[i], sigma[i])

par(mfrow=c(1,2))
plot(x)
hist(x,breaks = 50,col="beige",freq=F,main="sample")
par(mfrow=c(1,1))

# generate the independence sampler chain
u <- runif(m)
y <- rbeta(m, a, b)
#proposal distribution
xt[1] <- .5
for (i in 2:m) {
  fy <- y[i] * dnorm(x, mu[1], sigma[1]) +
    (1-y[i]) * dnorm(x, mu[2], sigma[2])
  fx <- xt[i-1] * dnorm(x, mu[1], sigma[1]) +
    (1-xt[i-1]) * dnorm(x, mu[2], sigma[2])
  r <- prod(fy / fx) *
    (xt[i-1]^(a-1) * (1-xt[i-1])^(b-1)) /
    (y[i]^(a-1) * (1-y[i])^(b-1))
  if (u[i] <= r) xt[i] <- y[i] else
    xt[i] <- xt[i-1]
}
par(mfrow=c(1,3))
plot(xt, type="l", ylab="p")
hist(xt[101:m], main="", xlab="p", prob=TRUE)
# par(mfrow=c(1,1))
print(mean(xt[101:m]))
#
burnin <- 1000
xtb <- xt[(burnin+1):m]
plot(cumsum(xtb)/seq(1,length(xtb)),type="l",lwd=2,ylab="RAV")
abline(h=p,col="red")
par(mfrow=c(1,1))

#################################################################################################
#################################################################################################


## Simon Shaw lectures notes (MA40189: Topics in Bayesian statistics, 2012, Bath University)
## sample from θ | x ∼ N (0, 1) using the Metropolis algorithm with proposal distribution q(φ | θ)= N (θ, σ^2 )

## RW-MH (symmetric proposal)
# sample from N(mu.p, sig.p 2 ) with the proposal N(theta[t-1], sig.q 2 )

rw_mh = function(start=1, n=100, sig.q=1, mu.p=0, sig.p=1){
  #starting value theta_0 = start
  #run for n iterations
  #set up vector theta[] for the samples
  theta=rep(NA,n)
  theta[1]=start
  #count the number of accepted proposals
  accept=0
  #Main loop
  for (t in 2:n) {
    #pick a candidate value theta* from N(theta[t-1], sig.q)
    theta.star = rnorm(1, theta[t-1], sqrt(sig.q))
    #generate a random number between 0 and 1:
    u = runif(1)
    # calculate acceptance probability:
    r = (dnorm(theta.star,mu.p,sig.p)) / (dnorm(theta[t-1],mu.p,sig.p) )
    a=min(r,1)
    #if u<a we accept the proposal; otherwise we reject
    if (u<a) {
      #accept
      accept=accept+1
      theta[t] = theta.star
    }
    else {
      #reject
      theta[t] = theta[t-1]
    }
    #end loop
  }
  return(list("sample"=theta,"acc_ratio"=accept/n))
}  


# post1 <- rw_mh(start=1, n=10000, sig.q=1, mu.p=0, sig.p=1)
post1 <- rw_mh(start=1, n=10000, sig.q=1, mu.p=0, sig.p=1)

post1_sample <- post1$sample
post1_ar <- post1$acc_ratio
post1_ar

plot(post1_sample,type="l")

acf(post1$sample)

xs <- seq(-4,4,length=1000)
hist(post1_sample,breaks = 50,col="beige",freq=F,main="Metropolis sample")
lines(xs,dnorm(xs,0,1,),lwd=2,col="darkviolet")

#################################################################################################
#################################################################################################
## RWMH 2
## target distribution Student t with ν degrees of freedom, using the proposal Normal(X_t , σ^2) 

rw.Metropolis <- function(n, sigma, x0, N) {
  x <- numeric(N)
  x[1] <- x0
  u <- runif(N)
  k <- 0
  for (i in 2:N) {
    y <- rnorm(1, x[i-1], sigma)
    if (u[i] <= (dt(y, n) / dt(x[i-1], n)))
      x[i] <- y else {
        x[i] <- x[i-1]
        k <- k + 1
      }
  }
  return(list(x=x, k=k))
}

n <- 4 #degrees of freedom for target Student t dist
N <- 20000
sigma <- c(.05, .5, 2, 16)
x0 <- 25
rw1 <- rw.Metropolis(n, sigma[1], x0, N)
rw2 <- rw.Metropolis(n, sigma[2], x0, N)
rw3 <- rw.Metropolis(n, sigma[3], x0, N)
rw4 <- rw.Metropolis(n, sigma[4], x0, N)

# acceptance rates
print(c(1-rw1$k/N, 1-rw2$k/N, 1-rw3$k/N, 1-rw4$k/N))

par(mfrow=c(2,2))
plot(rw1$x[501:N],type="l",ylab="x",main=c(expression( sigma==0.05)))
plot(rw2$x[501:N],type="l",ylab="x",main=c(expression( sigma==0.5)))
plot(rw3$x[501:N],type="l",ylab="x",main=c(expression( sigma==2)))
plot(rw4$x[501:N],type="l",ylab="x",main=c(expression( sigma==16)))
par(mfrow=c(1,1))

a <- c(.05, seq(.1, .9, .1), .95)
Q <- qt(a, n)
rw <- cbind(rw1$x, rw2$x, rw3$x, rw4$x)
mc <- rw[501:N, ] #burn-in period
Qrw <- apply(mc, 2, function(x) quantile(x, a))
print(round(cbind(Q, Qrw), 3))

apply((Q-Qrw)^2, 2, sum)

#################################################################################################
#################################################################################################

## use R package normMixMH: Metropolis-Hastings algorithm to draw a sample from a univariate
## target distribution that is a mixture of two normal distributions using an 
## independent normal candidate density or a random walk normal candidate density. 

library("Bolstad2")
## Set up the normal mixture
theta0 <- c(-1,1)
theta1 <- c(12,5)
p <- 0.4

xs <- seq(-100,100,length.out=5000)

## Sample from an independent N(0,3^2) candidate density
candidate <- c(0, 1)
MCMCsampleInd <- normMixMH(theta0, theta1, p, candidate,type = "rw",steps=500000)

par(mfrow=c(1,3))
hist(MCMCsampleInd, col="goldenrod3",border = "blue",breaks=50,freq=F)
lines(xs,p*dnorm(xs,theta0[1],theta0[2])+(1-p)*dnorm(xs,theta1[1],theta1[2]),lwd=2,col="black")
plot(MCMCsampleInd,type="l")
acf(MCMCsampleInd)
par(mfrow=c(1,1))

par(mfrow=c(1,2))
acf(MCMCsampleInd)
acf(MCMCsampleInd[seq(1,50000,by=1000)])
par(mfrow=c(1,1))

hist(MCMCsampleInd[seq(1,500000,by=100)], col="goldenrod3",border = "blue",breaks=50,freq=F)
lines(xs,p*dnorm(xs,theta0[1],theta0[2])+(1-p)*dnorm(xs,theta1[1],theta1[2]),lwd=2,col="black")

## If we wish to use the alternative random walk N(0, 0.5^2)
## candidate density
candidate <- c(0, 5)
MCMCsampleRW <- normMixMH(theta0, theta1, p, candidate, type = 'rw')

#################################################################################################
#################################################################################################

