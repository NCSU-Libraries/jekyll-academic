rm(list=ls(all=T))
par(mar=c(3.5,3.5,1.5,1.5),mgp=c(2.4,0.8,0)) 

#################################################################################################
library("MASS")
library("emdbook")
library("pracma")
#################################################################################################

x <- rnorm(500, 170,8)
hist(x,xlim=c(120,230),xlab='Height (cm)',freq=F,main='',col='goldenrod3',ylim=c(0,0.06))
points(x,rep(0,length(x)),pch=11)
xs <- seq(120,230,length=1000)
lines(xs,dnorm(xs,170,8),col='darkviolet',lwd=3)
lines(xs,dnorm(xs,200,6.5),col='darkred',lwd=3)
lines(xs,dnorm(xs,145,13),col='navyblue',lwd=3)

#################################################################################################

## EXPONENTIAL DISTRIBUTION

#the observed sample
y <- rexp(100,1)
hist(y)
mlogL <- function(theta=1) {
  # minus log-likelihood of exp. density, rate 1/theta
  return( - (length(y) * log(theta) - theta * sum(y)))
}

library(stats4)
fit <- mle(mlogL)
summary(fit)

mle(mlogL, start=list(theta=1))
mle(mlogL, start=list(theta=mean(y)))

##############################################################################################
##############################################################################################

## CAUCHY FAMILY
mu <- 10; sigma <- 2
xvals <- seq(1,19,length=120)
cvals <- dcauchy(xvals,mu,sigma)
gvals <- dnorm(xvals, mu, sigma)
plot(xvals,cvals,col="blue",type='o',cex=0.5,pch=19,xlab='',ylab='Density',main='Normal vs Cauchy densities',ylim=c(0,0.2))
points(xvals,gvals,col="goldenrod3",cex=0.5,pch=19,type='o')
legend("topright",legend = c(expression(N(mu,sigma^2),Cau(mu,sigma))),pch=c(19,19),lty=c(1,1),col=c("blue","goldenrod3"))


x <- rcauchy(1000,10,2)
hist(x,col="beige",freq = F)
lines(xvals,cvals,col="blue",lwd=2)
median(x)
0.5*(quantile(x,0.75)-quantile(x,0.25))

mloglik <- function(mu, x) {
  return(sum(log(1 + (x - mu)^2)))
}

x <- rcauchy(1000,10,2)
mu.start <- median(x)
mu.start
# Non-Linear Minimization
out <- nlm(mloglik, mu.start, x = x)
mu.hat <- out$estimate
mu.hat

####### Estimator distribution and MSE estimation #######
nsim <- 10000
n <- 1000
mu <- 10
mu.mle <- numeric(nsim)
mu.hat <- numeric(nsim)
for (i in 1:nsim) {
  x <- rcauchy(n, location = mu, scale=1)
  mu.start <- median(x)
  out <- nlm(mloglik, mu.start, x = x)
  mu.mle[i] <- out$estimate
  mu.hat[i] <- mu.start
}
mean((mu.mle - mu)^2) # MLE RMSE estimation
mean((mu.hat - mu)^2) # median est. RMSE estimation

are <- mean((mu.mle - mu)^2) / mean((mu.hat - mu)^2)
are # are < 1 ---> mle is better

##############################
plot(density(mu.mle),col="blue",lwd=3,xlab = "x",main="Distribution of estimators")
lines(density(mu.hat),col="red",lwd=3,lty=3)
abline(v=mu,lty=2)
points(mean(mu.mle),0,col="blue",pch=17,cex=1.5)
points(mean(mu.hat),0,col="red",pch=15,cex=0.75)
legend("topright",c("MLE","median"),lty=c(1,3),lwd=c(3,3),col=c("blue","red"))
##############################


AREest <- function(nsim,n,mu,sigma){
  mu.mle <- numeric(nsim)
  mu.hat <- numeric(nsim)
  for (i in 1:nsim) {
    x <- rcauchy(n, location = mu, scale=sigma)
    mu.start <- median(x)
    out <- nlm(mloglik, mu.start, x = x)
    mu.mle[i] <- out$estimate
    mu.hat[i] <- mu.start
  }
  mean((mu.mle - mu)^2) # MLE RMSE estimation
  mean((mu.hat - mu)^2) # median est. RMSE estimation
  #
  are <- mean((mu.mle - mu)^2) / mean((mu.hat - mu)^2)
  return(are)
}

sample_vals <- c(500,1000,2000,3000,4000,5000)
ares <- numeric(length(sample_vals))
for (i in 1:length(sample_vals)){
  print(paste0("Iteration: " , i))
  ares[i] <- AREest(5000,sample_vals[i],10,1)
}

plot(sample_vals,ares,xlab="Sample size",ylab="asymptotic relative efficiency",main="ARE est. wrt sample size",type="o",lwd=2,pch=15,col="purple")

##########
mloglik2d <- function(theta, x) {
    sum(-dcauchy(x, location = theta[1], scale = theta[2], log = TRUE))
}

set.seed(4325)
x <- rcauchy(100,10,1)
theta.start <- c(median(x), IQR(x)/2)
theta.start

out <- nlm(mloglik2d, theta.start, x = x)
theta.hat <- out$estimate
theta.hat

sampleEst2d <- function(nsim,n,mu,sigma){
  theta.mle <- matrix(numeric(2*nsim),ncol=2)
  theta.hat <- matrix(numeric(2*nsim),ncol=2)
  for (i in 1:nsim) {
    if (i %% 1000 == 0) print(paste0("Iteration: " , i))
    x <- rcauchy(n, location = mu, scale=sigma)
    mu.start <- c(median(x),0.5*IQR(x))
    out <- nlm(mloglik2d, mu.start, x = x)
    theta.mle[i,] <- out$estimate
    theta.hat[i,] <- mu.start
  }
  #
  return(data.frame("mle"=theta.mle,"empirical"=theta.hat))
}

samlpleEsts <- sampleEst2d(nsim=2000,n=100,mu=0,sigma=1)

library(RColorBrewer)
rf <- colorRampPalette(rev(brewer.pal(11,'Spectral')))
r <- rf(32)
k <- kde2d(samlpleEsts$mle.1, samlpleEsts$mle.2,n=150)
l <- kde2d(samlpleEsts$empirical.1,samlpleEsts$empirical.2,n=150)
par(mfrow=c(1,2))
image(k, col=r,main="MLE",xlab=expression(theta[1]),ylab=expression(theta[2]))
image(l, col=r,main="Empirical est.",xlab=expression(theta[1]),ylab=expression(theta[2]))
par(mfrow=c(1,1))

#####################
# calculate observed Fisher information evaluated at the MLE
n <- 100
x <- rcauchy(n,10,1)
out <- nlm(mloglik2d, theta.start, x = x, hessian = TRUE)
theta.hat <- out$estimate
fish <- out$hessian
fish
solve(fish)

# Inverse Fisher information gives the asymptotic variance matrix of the MLE.
# From it, we can construct asymptotic confidence intervals.

conf.level <- 0.95
crit <- qnorm((1 + conf.level)/2)
inv.fish <- solve(fish)
theta.hat[1] + c(-1, 1) * crit * sqrt(inv.fish[1, 1])
theta.hat[2] + c(-1, 1) * crit * sqrt(inv.fish[2, 2])

### standard errors (!!!!!!!)
1 / sqrt(diag(fish)) # Wrong Thing
sqrt(diag(solve(fish))) # Right Thing 

# Expected Fisher Information evaluated at the MLE (also an appr.)
mu <- theta.hat[1]
sigma <- theta.hat[2]
grad1 <- function(x) 2 * (x - mu)/(sigma^2 + (x - mu)^2)
grad2 <- function(x) (1/sigma - 2 * sigma/(sigma^2 + (x - mu)^2))
fish.exact <- matrix(NA, 2, 2)
fish.exact[1, 1] <- integrate(function(x) grad1(x)^2 * dcauchy(x, mu, sigma), -Inf, Inf)$value
fish.exact[2, 2] <- integrate(function(x) grad2(x)^2 * dcauchy(x, mu, sigma), -Inf, Inf)$value
fish.exact[1, 2] <- integrate(function(x) grad1(x) * grad2(x) * dcauchy(x, mu, sigma), -Inf, Inf)$value
fish.exact[2, 1] <- fish.exact[1, 2]
round(n * fish.exact, 10)
fish

#####################

##############################################################################################
##############################################################################################

## GAMMA (shape, rate)

m <- 20000
est <- matrix(0, m, 2)
n <- 200
r <- 5
lambda <- 2

obj <- function(lambda, xbar, logx.bar) {
  digamma(lambda * xbar) - logx.bar - log(lambda)
}

for (i in 1:m) {
  x <- rgamma(n, shape=r, rate=lambda)
  xbar <- mean(x)
  u <- uniroot(obj, lower = .001, upper = 10e5,
               xbar = xbar, logx.bar = mean(log(x)))
  lambda.hat <- u$root
  r.hat <- xbar * lambda.hat
  est[i, ] <- c(r.hat, lambda.hat)
}
ML <- colMeans(est)
ML

par(mfrow=c(1,2))
hist(est[, 1], breaks=50, freq=FALSE,
     xlab="r", main="",col="goldenrod3",border="goldenrod3")
points(ML[1], 0, cex=1.5, pch=20)
hist(est[, 2], breaks=50, freq=FALSE,
     xlab=bquote(lambda), main="",col="goldenrod3",border="goldenrod3")
points(ML[2], 0, cex=1.5, pch=20)
par(mfrow=c(1,1))


LL <- function(theta, sx, slogx, n) {
  r <- theta[1]
  lambda <- theta[2]
  loglik <- n * r * log(lambda) + (r - 1) * slogx -lambda * sx - n * log(gamma(r))
  return(-loglik)
}

n <- 200
r <- 0.23;
lambda <- 5.35;
x <- rgamma(n, shape=r, rate=lambda)
optim(c(1,1), LL, sx=sum(x), slogx=sum(log(x)), n=n)

mlests <- replicate(m, expr = {
  x <- rgamma(n, shape = r, rate = lambda)
  optim(c(1,1), LL, sx=sum(x), slogx=sum(log(x)), n=n)$par
})
ML <- colMeans(t(mlests))
ML
dim(mlests)


par(mfrow=c(1,2))
hist(mlests[1,], breaks=50, freq=FALSE,
     xlab="r", main="",col="purple",border="purple")
points(ML[1], 0, cex=1.5, pch=20)
hist(mlests[2, ], breaks=50, freq=FALSE,
     xlab=bquote(lambda), main="",col="purple",border="purple")
points(ML[2], 0, cex=1.5, pch=20)
par(mfrow=c(1,1))


xval <- seq(0.21,0.24,length=500); yval <- seq(5.3,5.6,length=500)
zvals <- matrix(rep(1,length(xval)*length(yval)), nrow =  length(xval))
for (i in 1:length(xval)){
  for (j in 1:length(yval)){
    zvals[i,j] <- -LL(c(xval[i],yval[j]), sx=sum(x), slogx=sum(log(x)), n=n)
  }
}
image(xval,yval,zvals)
contour(xval,yval,zvals,add=T)
points(ML[1],ML[2],pch=19)

apply(mlests,1,var)
1/(n*(trigamma(ML[1])-1))
1/(n*ML[1]*(trigamma(ML[1])-1))*ML[2]^2*trigamma(ML[1])

##############################################################################################
##############################################################################################

## GAMMA MIXTURE
LL <- function(lambda, y) {
  lambda3 <- 1 - sum(lambda)
  f1 <- dgamma(y, shape=1/2, rate=1/(2*lambda[1]))
  f2 <- dgamma(y, shape=1/2, rate=1/(2*lambda[2]))
  f3 <- dgamma(y, shape=1/2, rate=1/(2*lambda3))
  f <- f1/3 + f2/3 + f3/3
  #density of mixture
  #returning -loglikelihood
  return(-sum(log(f)))
}

set.seed(543)
m <- 10000
lambda <- c(.7, .1, .2) #rate is 1/(2 lambda)
lam <- sample(lambda, size = 2000, replace = TRUE)
y <- rgamma(m, shape = .5, rate = 1/(2*lam))
opt <- optim(c(.5,.3), LL, y=y)
theta <- c(opt$par, 1 - sum(opt$par))
opt
theta


xval <- yval <- seq(0.1,0.8,length=75)
zvals <- matrix(rep(1,length(xval)*length(yval)), nrow =  length(xval))
for (i in 1:length(xval)){
  for (j in 1:length(yval)){
    zvals[i,j] <- -LL(c(xval[i],yval[j]), y)
  }
}
image(zvals)
contour(xval,yval,zvals,add=T)
points(theta[1],theta[2],pch=19)
##############################################################################################
LL <- function(lambda, y) {
  f1 <- dgamma(y, shape=1/2, rate=1/(2*lambda[1]))
  f2 <- dgamma(y, shape=1/2, rate=1/(2*lambda[2]))
  f <- f1/2 + f2/2
  #density of mixture
  #returning -loglikelihood
  return(-sum(log(f)))
}

set.seed(543)
m <- 1000
lambda <- c(.7, .1) #rate is 1/(2 lambda)
lam <- sample(lambda, size = 2000, replace = TRUE)
y <- rgamma(m, shape = .5, rate = 1/(2*lam))
opt <- optim(c(.5,.3), LL, y=y)
theta <- opt$par
opt
theta


xval <- yval <- seq(0.1,0.8,length=75)
zvals <- matrix(rep(1,length(xval)*length(yval)), nrow =  length(xval))
for (i in 1:length(xval)){
  for (j in 1:length(yval)){
    zvals[i,j] <- -LL(c(xval[i],yval[j]), y)
  }
}
image(zvals)
contour(xval,yval,zvals,add=T)
points(theta[1],theta[2],pch=19)

##############################################################################################
