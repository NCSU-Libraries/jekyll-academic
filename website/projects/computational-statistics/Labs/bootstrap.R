rm(list=ls(all=T))
par(mar=c(3.5,3.5,1.5,1.5),mgp=c(2.4,0.8,0)) 

library("usingR")
library("nptest")

#################################################################################################

x <-c(8.26, 6.33, 10.4, 5.27, 5.35, 5.61, 6.12, 6.19, 5.2,
      7.01, 8.74, 7.78, 7.02, 6, 6.5, 5.8, 5.12, 7.41, 6.52, 6.21,
      12.28, 5.6, 5.38, 6.6, 8.74)
hist(x)
## Bootstrap computation: compute the coefficient of variation cv = s / \bar{x}
CV <- function(x) sqrt(var(x))/mean(x)
CV(x)

# To generate a single bootstrap sample from this data vector, we use the command
sample(x,replace=T)

# compute the CV using a single bootstrap sample
CV(sample(x,replace=T))

# generate 1000 bootstrap samples and assign the CV for bootstrap sample i
boot <-numeric(1000)
for (i in 1:1000) boot[i] <- CV(sample(x,replace=T))

# mean and variance of this collection of bootstrap samples 
mean(boot)
var(boot)

hist(boot,main="Histogram of bootstrap means")

# the estimate of the bias is given by the difference between the
# mean of the bootstrap values and the initial estimate
bias <- mean(boot) - CV(x)
bias

CV(x) - bias
# Assuming normality, the approximate 95% confidence interval is given by
CV(x) - bias - 1.96*sqrt(var(boot))
CV(x) - bias + 1.96*sqrt(var(boot))
# Efron’s confident limit
quantile(boot,0.975)
quantile(boot,0.025)

hist(boot,main="Histogram of bootstrap means")
abline(v=quantile(boot,0.975,lwd=2))
abline(v=quantile(boot,0.025,lwd=2))
##############################
# CODE FROM http://users.stat.umn.edu/~helwig/notes/npboot-notes.html
##############################

#Suppose that the parameter is the population mean θ=E(X), and the statistic is the sample mean θ^=s(x)=1n∑ni=1xi
#If the data generating distribution is Gaussian, i.e., X∼N(θ,σ2)
#, then the sampling distribution is Gaussian, i.e., θ^∼N(θ,σ2/n)

## loop through different n values
par(mfrow = c(2, 2), mar = c(4, 4, 2, 2))
for(n in c(5, 10, 25, 50)){
  
  # generate 10000 means calculated from N(0,1) data
  set.seed(1)
  x <- replicate(10000, mean(rnorm(n)))
  
  # plot histogram 
  hist(x, freq = FALSE, main = paste0("n = ", n), breaks = 20)
  
  # add sampling distribution
  xseq <- seq(-1, 1, length.out = 1000)
  lines(xseq, dnorm(xseq, sd = 1 / sqrt(n)))
  
}

## loop through different n values
par(mfrow = c(2, 2), mar = c(4, 4, 2, 2))
for(n in c(5, 10, 25, 50)){
  
  # generate 10000 medians calculated from uniform data
  set.seed(1)
  x <- replicate(10000, median(runif(n, min = -sqrt(3), max = sqrt(3))))
  
  # plot histogram 
  hist(x, freq = FALSE, main = paste0("n = ", n), breaks = 20)
  
  # add sampling distribution
  xseq <- seq(-2, 2, length.out = 1000)
  asymp.se <- 1 / sqrt(4 * n * dunif(0, min = -sqrt(3), max = sqrt(3))^2)
  lines(xseq, dnorm(xseq, sd = asymp.se))
  
}

# need for nonparametric bootstrap: unknown sampling distribution, knowledge required 
# for the unknown data generating mechanisms, validity of large sample approximations 

set.seed(1)
par(mfrow = c(2,2), mar = c(4, 4, 2, 2))
n <- c(50, 100, 500, 1000)
xseq <- seq(-4, 4, length.out = 100)
for(j in 1:4){
  x <- rnorm(n[j])
  plot(ecdf(x), main = paste("n = ",n[j]))
  lines(xseq, pnorm(xseq), col = "blue")
}

set.seed(1)
par(mfrow = c(2,2), mar = c(4, 4, 2, 2))
n <- c(50, 100, 500, 1000)
xseq <- seq(-2, 2, length.out = 100)
for(j in 1:4){
  x <- runif(n[j], min = -sqrt(3), max = sqrt(3))
  plot(ecdf(x), main = paste("n = ",n[j]))
  lines(xseq, punif(xseq, min = -sqrt(3), max = sqrt(3)), col = "blue")
}

## The np.boot function (in the nptest package) can be used to implement the nonparametric bootstrap.
# load 'nptest' R package

set.seed(1)
n <- 100
x <- rnorm(n)

# nonparametric bootstrap
npbs <- np.boot(x = x, statistic = median, R = 10000)
npbs

median(x)                          # t0

sd(npbs$boot.dist)                 # SE

mean(npbs$boot.dist) - npbs$t0     # Bias


# bootstrap distribution
par(mfrow=c(1,1))
hist(npbs$boot.dist, xlab = "Statistic", main = "Bootstrap Distribution")
box()
abline(v = npbs$t0, lty = 2, col = "red")
legend("topleft", "t0", lty = 2, col = "red", bty = "n")


# generate 100 standard normal observations
set.seed(1)
n <- 100
x <- rnorm(n)

# nonparametric bootstrap (using ... to enter 'probs' argument)
npbs <- np.boot(x = x, statistic = quantile, 
                probs = c(0.25, 0.5, 0.75))
npbs

quantile(x, probs = c(0.25, 0.5, 0.75))     # t0

##        25%        50%        75% 
## -0.4942425  0.1139092  0.6915454
apply(npbs$boot.dist, 2, sd)                # SE


# bootstrap distribution
par(mfrow = c(1,3))
for(j in 1:3){
  hist(npbs$boot.dist[,j], xlab = "Statistic", 
       main = paste0("Bootstrap Distribution", ": Q", j))
  box()
  abline(v = npbs$t0[j], lty = 2, col = "red")
  legend("topright", paste0("t0[",j,"]"), lty = 2, col = "red", bty = "n")
}

###########  correlation as the parameter/statistic of interest.

# correlation matrix square root (with rho = 0.5)
rho <- 0.5
val <- c(sqrt(1 + rho), sqrt(1 - rho))
corsqrt <- matrix(c(val[1], -val[2], val), 2, 2) / sqrt(2)

# generate 100 bivariate observations (with rho = 0.5)
n <- 100
set.seed(1)
data <- cbind(rnorm(n), rnorm(n)) %*% corsqrt

# define statistic function
statfun <- function(x, data) cor(data[x,1], data[x,2])

# nonparametric bootstrap
npbs <- np.boot(x = 1:n, statistic = statfun, data = data)
npbs

par(mfrow=c(1,1))
# bootstrap distribution
hist(npbs$boot.dist, xlab = "Statistic", main = "Bootstrap Distribution")
box()
abline(v = npbs$t0, lty = 2, col = "red")
legend("topleft", "t0", lty = 2, col = "red", bty = "n")

########### variances and covariance as parameters/statistics of interest. 


# correlation matrix square root (with rho = 0.5)
rho <- 0.5
val <- c(sqrt(1 + rho), sqrt(1 - rho))
corsqrt <- matrix(c(val[1], -val[2], val), 2, 2) / sqrt(2)

# generate 100 bivariate observations (with rho = 0.5)
n <- 100
set.seed(1)
data <- cbind(rnorm(n), rnorm(n)) %*% corsqrt

# define statistic function
statfun <- function(x, data) {
  cmat <- cov(data[x,])
  ltri <- lower.tri(cmat, diag = TRUE)
  cvec <- cmat[ltri]
  names(cvec) <- c("var(x1)", "cov(x1,x2)", "var(x2)")
  cvec
}

# nonparametric bootstrap
npbs <- np.boot(x = 1:n, statistic = statfun, data = data)
npbs

# check t0, SE, and bias
statfun(1:n, data)                          # t0

apply(npbs$boot.dist, 2, sd)                # SE

colMeans(npbs$boot.dist) - npbs$t0          # Bias

# check cov

npbs$cov

cov(npbs$boot.dist)

# bootstrap distribution
labs <- c(expression(paste("Bootstrap Distribution: ", sigma[1]^2)),
          expression(paste("Bootstrap Distribution: ", sigma[12])),
          expression(paste("Bootstrap Distribution: ", sigma[2]^2)))
par(mfrow = c(1,3))
for(j in 1:3){
  hist(npbs$boot.dist[,j], xlab = "Statistic", main = labs[j]) 
  box()
  abline(v = npbs$t0[j], lty = 2, col = "red")
  legend("topright", paste0("t0[",j,"]"), lty = 2, col = "red", bty = "n")
}


#############################################################

### regression bootstrap cases 
### (ATTENTION: (x_i,y_i) pairs are observed for n individuals taken at random from a population)

# generate 100 observations
n <- 100
set.seed(1)
x <- seq(0, 1, length.out = n)
y <- 1 + 2 * x + rnorm(n)
data <- data.frame(x = x, y = y)

# define statistic function
statfun <- function(x, data) {
  xmat <- cbind(1, data$x[x])
  xinv <- solve(crossprod(xmat)) %*% t(xmat)
  coef <- as.numeric(xinv %*% data$y[x])
  names(coef) <- c("(Intercept)", "x")
  coef
}

# nonparametric bootstrap
npbs <- np.boot(x = 1:n, statistic = statfun, data = data)
npbs

### simple linear regression: bootstrap residuals

# generate 100 observations
n <- 100
set.seed(1)
x <- seq(0, 1, length.out = n)
y <- x + rnorm(n)

# prepare data
xmat <- cbind(1, x) # design matrix
xinv <- solve(crossprod(xmat)) %*% t(xmat) # (X'X)^(-1)*X'
fit <- xmat %*% xinv %*% y
data <- list(fit = fit, resid = y - fit, xinv = xinv, x = x)

# define statistic function
statfun <- function(x, data) {
  ynew <- data$fit + data$resid[x] # y = X b + e = X * (X'X)^(-1)*X'*y + e
  coef <- as.numeric(data$xinv %*% ynew) # bhat = (X'X)^(-1)*X'*y
  names(coef) <- c("(Intercept)", "x")
  coef
}

# define jackknife function
jackfun <- function(x, data){
  ynew <- data$fit[x] + data$resid[x]
  xmat <- cbind(1, data$x[x])
  xinv <- solve(crossprod(xmat)) %*% t(xmat)
  coef <- as.numeric(xinv %*% ynew)
  names(coef) <- c("(Intercept)", "x")
  coef
}

# nonparametric bootstrap
npbs <- np.boot(x = 1:n, R=500, statistic = statfun, data = data, 
                jackknife = jackfun)
npbs

# Variants of residual resampling needed for generalized
# linear models, survival data and so forth are all constructed essentially
# by looking for the exchangeable aspects of the model, estimating them, and then
# resampling them. Similar ideas also apply to time series models such as ARMA processes. 

#Predicting on new data
new.data = seq(min(x), max(x), by = 0.05)
sample.model <- lm(y ~ x, data = data.frame(x=x,y=y))
summary(sample.model)

# > npbs$t0
# (Intercept)           x 
# 0.1312147   0.9553454 
# > sample.model$coefficients
# (Intercept)           x 
# 0.1312147   0.9553454 

conf_interval <-  predict(
    sample.model,
    newdata = data.frame(x = new.data),
    interval = "confidence",
    level = 0.95)

par(mfrow=c(1,1))
plot(y ~ x, col = "navyblue", xlab = "x", ylab = "y", main = "Compare regressions",pch=20)
apply(npbs$boot.dist, 1, abline, col = rgb(1, 0, 0, 0.03))
lines(new.data, conf_interval[, 2], col = "black", lty = 3, lwd=3)
lines(new.data, conf_interval[, 3], col = "black", lty = 3, lwd=3)
abline(npbs$t0[1],npbs$t0[2],col = "green",lty = 4, lwd=3)
legend("topleft",
       legend = c("Bootstrap", 'Sample'),
       col = c("red",'green'),
       lty = c(1,4),
       cex = 0.8)

########################################################################

### AR(1) estimation

n <- 120
x <- numeric(n)
x0 <- 1.5
x[1] <- 0.75*x0+rnorm(1,0,sd=1e-01)
for (i in 2:n) x[i] <- 0.75*x[i-1]+rnorm(1,0,sd=5e-01)

plot(x,type="l")

pacf(x)

fit <- ar(x, aic = TRUE, order.max = 1, method = "mle")
fit

fit$ar
se <- sqrt(fit$asy.var.coef)
se

n <- length(x)
Bsamples <- 1000
bphis <- numeric(Bsamples)
bdata <- c()
# numeric(n)
bdata[1] <- x[1]
for (i in 1:Bsamples){
  if (i %% 100 == 0) print(paste0("Bootstrap samples = ",i))
  berrors <- sample(fit$resid[2:n],n-1,replace = T)
  for (j in 2:n){
    bdata[j] <- fit$ar * bdata[j-1] + berrors[j-1]
  }
  bfit <- ar(bdata, order.max = 2, method = "mle")
  bphis[i,1:2] <- bfit$ar
}

hist(bphis,breaks = 14)
sd(bphis)
mean(bphis)
fit$ar
########################################################################



