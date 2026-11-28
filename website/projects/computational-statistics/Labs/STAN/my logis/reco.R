library("data.table")
library("plot3D")
library("graphics")
library("ggplot2")
library("gridExtra")
library("RColorBrewer")
library("colorRamps")
library("diptest")
library("pracma")
##
library("rgl")
library("knitr")
library("rglwidget")
# library("matrixStats")
##
library("dplyr")
library("readxl")
##
library("utils")
library("zoo")
##
library("tidyverse")
library("nleqslv")
##
library("rstan")
library("gdata")
library("bayesplot")
##
rm(list=ls(all=T))
setwd("/home/kkaloudis/Documents/Mathematics/PostDoc Napoli/Literature/Misc/STAN/my logis")
#############################################################################

logis <- function(theta,x){
  return(1-theta*x^2)
}

lorbit <- function(n,thetatrue,x0,nvar){
  orbit <- numeric(n)
  if (nvar == 0){
    orbit[1] <- logis(thetatrue, x0)
    for (i in 2:n){
      orbit[i] <- logis(thetatrue, orbit[i-1])
    }
  } else if (nvar > 0){
    orbit[1] <- logis(thetatrue, x0) + rnorm(1,0,sqrt(nvar))
    for (i in 2:n){
      orbit[i] <- logis(thetatrue, orbit[i-1]) + rnorm(1,0,sqrt(nvar))
    }
  }
  return(orbit)  
}
#############################################################################

x0 <- 0.5
n <- 250
thetatrue <- 1.71
nvar <- 1e-03
orbitdet <- lorbit(n,thetatrue,x0,0)
orbitnoi <- lorbit(n,thetatrue,x0,nvar)

par(mfrow=c(1,1),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
plot(orbitdet,type="l",xlab="n",ylab=expression(x[n]))
lines(orbitnoi,col="red")
#############################################################################
stanc("mylogis.stan")
stan_data <- list(N = n, x = orbitnoi)
###########################################
fit <- stan(file = "mylogis.stan", data = stan_data, warmup = 500, iter = 5000, chains = 4, cores = 2, thin = 2)
fit
##
posterior <- extract(fit)
str(posterior)
par(mfrow=c(1,3),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
hist(posterior$theta,col = "beige",freq = F,xlab="theta",main="")
abline(v=thetatrue,col="red",lwd=2)
hist(posterior$x0,col = "beige",freq = F,xlab=expression(x[0]),main="")
abline(v=x0,col="red",lwd=2)
hist(posterior$sigma,col = "beige",freq = F,xlab=expression(sigma),main="")
abline(v=sqrt(nvar),col="red",lwd=2)
##
traceplot(fit)
##
stan_dens(fit)
##
stan_hist(fit)
##
par(mfrow=c(1,1),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
plot(density(posterior$x0), main = "Initial condition posterior KDE",xlab=expression(x[0]))
points(x0,0, pch=17)

#############################################################################
stanc("mylogis_pred.stan")
npred <- 30
x0 <- 0.5
n <- 500
thetatrue <- 1.71
nvar <- 1e-05
orbitnoi <- lorbit(n+npred,thetatrue,x0,nvar)
par(mfrow=c(1,1),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
plot(orbitnoi,type="l",xlab="n",ylab=expression(x[n]))

stan_data <- list(N = n, x = orbitnoi[1:n], N_new=npred)
###########################################
fit <- stan(file = "mylogis_pred.stan", data = stan_data, warmup = 500, iter = 2500, chains = 4, cores = 2, thin = 2)
fit
posterior <- extract(fit)
str(posterior)
par(mfrow=c(1,3),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
hist(posterior$theta,col = "beige",freq = F,xlab="theta",main="")
abline(v=thetatrue,col="red",lwd=2)
hist(posterior$x0,col = "beige",freq = F,xlab=expression(x[0]),main="")
abline(v=x0,col="red",lwd=2)
hist(posterior$sigma,col = "beige",freq = F,xlab=expression(sigma),main="")
abline(v=sqrt(nvar),col="red",lwd=2)
##
traceplot(fit)
##
par(mfrow=c(1,1),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
plot(density(posterior$x0), main = "Initial condition posterior KDE",xlab=expression(x[0]))
points(x0,0, pch=17)
##
x_pred <- as.matrix(fit, pars = "x_pred")
dim(x_pred)
par(mfrow=c(6,5),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
for (i in 1:npred){
  plot(density(x_pred[,i]), main = paste0("Prediction KDE: ",i),xlab=expression(x[i]))
  points(orbitnoi[n+i],0, pch=17)
}

par(mfrow=c(1,1))
plot(orbitnoi[(n+1):(n+npred)],type="l")
for (i in 1:5) {
  points(posterior$x_pred[i,], col = "gray", lty = 1)
}

#############################################################################
# for (i in 1:500) {
#   abline(posterior$alpha[i], posterior$beta[i], col = "gray", lty = 1)
# }
# abline(mean(posterior$alpha), mean(posterior$beta), col = 6, lw = 2)
# #######
# plot(fit, show_density = FALSE, ci_level = 0.5, outer_level = 0.95, fill_color = "salmon")
# # We can use the bayesplot package to make some prettier looking plots. This package is a wrapper for many common ggplot2 plots, and has a lot of built-in functions to work with posterior predictions. For details, you can check out the bayesplot vignettes.
# # Comparing density of y with densities of y over 200 posterior draws.
# ppc_dens_overlay(1:24, x_pred[1:300,])
# ppc_stat(y = 1:24, yrep = x_pred, stat = "mean")
################################################################
# https://ourcodingclub.github.io/tutorials/stan-2/index.html
################################################################



##############################################################
##############################################################
makeSymm <- function(m) {
  m[lower.tri(m)] <- t(m)[lower.tri(m)]
  return(m)
}

x0 <- 0.75
nn <- 20
thetatrue <- 1.99
nvar <- 1e-05
orbitdet <- lorbit(nn,thetatrue,x0,0)
orbitnoi <- lorbit(nn,thetatrue,x0,nvar)
par(mfrow=c(1,1),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
plot(orbitdet,type="l",xlab="n",ylab=expression(x[n]))
lines(orbitnoi,col="red")
#
plot(orbitdet[1:(nn-1)],orbitdet[2:nn])

n <- nn-1
# X <- matrix(seq(0, 2*pi, length=n), ncol=1)
# y <- sin(X)
#
X <- orbitnoi[1:(nn-1)]
y <- orbitnoi[2:nn]
indso <- sort(X, index.return=TRUE) #
plot(indso$x,y[indso$ix],type="p")
X <- indso$x
y <- y[indso$ix]
#
# n <- 5
# X <- matrix(seq(-1, 1, length=n), ncol=1)
# y <- X ^ 3 + rnorm(n,0,0.01)
# plot(X,y)
#
D <- distance(X)
eps <- sqrt(.Machine$double.eps) 
Sigma <- exp(-D) + diag(eps, ncol(D))
#
# XX <- matrix(seq(-0.5, 2*pi + 0.5, length=100), ncol=1)
XX <- matrix(seq(-0.7, 0.8, length=5), ncol=1)
DXX <- distance(XX)
SXX <- exp(-DXX) + diag(eps, ncol(DXX))
#
DX <- distance(XX, X)
SX <- exp(-DX) 
#
Si <- solve(Sigma)
mup <- SX %*% Si %*% y
Sigmap <- SXX - SX %*% Si %*% t(SX)
#
Sigmap <- makeSymm(Sigmap)
#
YY <- rmvnorm(100, mup, Sigmap)
#
q1 <- mup + qnorm(0.05, 0, sqrt(diag(Sigmap)))
q2 <- mup + qnorm(0.95, 0, sqrt(diag(Sigmap)))
#
matplot(XX, t(YY), type="l", col="gray", lty=1, xlab="x", ylab="y")
points(X, y, pch=20, cex=2)
lines(XX, logis(thetatrue,XX), col="blue")
lines(XX, mup, lwd=2)
lines(XX, q1, lwd=2, lty=2, col=2)
lines(XX, q2, lwd=2, lty=2, col=2)

##############################################################
## SCALE ##
##
nn <- 500
n <- nn-1
X <- orbitdet[1:(nn-1)]
y <- orbitdet[2:nn]
#
indso <- sort(X, index.return=TRUE) #
plot(indso$x,y[indso$ix],type="l")
X <- indso$x
y <- Y[indso$ix]
#
D <- distance(X)
Sigma <- exp(-D)
XX <- matrix(seq(0.15, 0.95, length=20), ncol=1)
DXX <- distance(XX)
SXX <- exp(-DXX) + diag(eps, ncol(DXX))
DX <- distance(XX, X)
SX <- exp(-DX)
Si <- solve(Sigma); 
mup <- SX %*% Si %*% y
Sigmap <- SXX - SX %*% Si %*% t(SX)
#
YY <- rmvnorm(100, mup, Sigmap)
q1 <- mup + qnorm(0.05, 0, sqrt(diag(Sigmap)))
q2 <- mup + qnorm(0.95, 0, sqrt(diag(Sigmap)))
matplot(XX, t(YY), type="l", col="gray", lty=1, xlab="x", ylab="y")
points(X, y, pch=20, cex=2)
lines(XX, mup, lwd=2)
lines(XX, 5*sin(XX), col="blue")
lines(XX, q1, lwd=2, lty=2, col=2)
lines(XX, q2, lwd=2, lty=2, col=2)
###
CX <- SX
Ci <- Si
CXX <- SXX
tau2hat <- drop(t(y) %*% Ci %*% y / length(y))
#
mup2 <- CX %*% Ci %*% y
Sigmap2 <- tau2hat*(CXX - CX %*% Ci %*% t(CX))
Sigmap2 <- makeSymm(Sigmap2)
#
#Finally gather some sample paths using MVN draws and summarize predictive quantiles by cutting-and-pasting from above.
#
YY <- rmvnorm(100, mup2, Sigmap2)
q1 <- mup + qnorm(0.05, 0, sqrt(diag(Sigmap2)))
q2 <- mup + qnorm(0.95, 0, sqrt(diag(Sigmap2)))
#
# Figure 5.9 shows a much better surface compared to Figure 5.8.
#
matplot(XX, t(YY), type="l", col="gray", lty=1, xlab="x", ylab="y")
points(X, y, pch=20, cex=2)
lines(XX, mup, lwd=2)
lines(XX, 5*sin(XX), col="blue")
lines(XX, q1, lwd=2, lty=2, col=2); lines(XX, q2, lwd=2, lty=2, col=2)

##############################################################