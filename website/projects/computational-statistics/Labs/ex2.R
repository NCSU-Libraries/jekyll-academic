rm(list=ls(all=T))
par(mar=c(3.5,3.5,1,4.5),mgp=c(2.4,0.8,0)) 

#################################################################################################

#######################################
## data generation
#######################################

my_quadratic <- function(theta,x){
  return(theta[1]+theta[2]*x+theta[3]*x^2)
}

noisy_orbit <- function(n,theta,x0,lambda){
  x <- numeric(n)
  x[1] <- my_quadratic(theta,x0) + rnorm(1,0,sqrt(lambda^(-1)))
  for (i in 2:n) x[i] <- my_quadratic(theta,x[i-1]) + rnorm(1,0,sqrt(lambda^(-1)))
  return(x)
}

x0true <- 0.5  # initial condition
thetatrue <- c(1,0,-1.7) # control parameters
lambdatrue <- 500 # noise precision 

set.seed(54321)
par(mfrow=c(1,2))
n <- 250
xnoi <- noisy_orbit(n,thetatrue,x0true,lambdatrue)
plot(xnoi,col="red",lwd=2,xlab="n",ylab=expression(x[n]),type="l",ylim=c(-1.5,1.5))
#
n <- 250
xnoi <- noisy_orbit(n,thetatrue,x0true,lambdatrue)
plot(xnoi[-n],xnoi[-1],col="red",xlab=expression(x[n]),ylab=expression(x[n+1]),pch=16,cex=0.75)
lines(seq(-1,1,length=1000),my_quadratic(thetatrue,seq(-1,1,length=1000)))
par(mfrow=c(1,1))

# setwd("/home/kkaloudis/Documents/Mathematics/PostDoc UofA/MSc Comp. Stats/Assignments/II")
# write.table(xnoi, "data_ex2.txt", append = FALSE, sep = " ", dec = ".",
#             row.names = F, col.names = F)

my_logis <- function(theta,x){
  return(1-theta*x^2)
}

myloglik <- function(theta,data,noiseprec){
  n <- length(data)
  llik <- sum(dnorm(data,my_logis(theta[1],c(theta[2],data[1:(n-1)])),sqrt(1/noiseprec),log=T))
  return(-llik)
}

set.seed(54321)
par(mfrow=c(1,1))
n <- 250
xnoi <- noisy_orbit(n,c(1,0,-1.71),0.5,500)
plot(xnoi,col="blue",lwd=1,xlab="n",ylab=expression(x[n]),type="l",ylim=c(-1.5,1.5))

theta.start <- c(1.5, 0.2)
theta.start

out <- nlm(myloglik, theta.start, data = xnoi, noiseprec=500,hessian = T)
theta.hat <- out$estimate
theta.hat
fish <- out$hessian
fish
conf.level <- 0.95
crit <- qnorm((1 + conf.level)/2)
inv.fish <- solve(fish)
theta.hat[1] + c(-1, 1) * crit * sqrt(inv.fish[1, 1])
theta.hat[2] + c(-1, 1) * crit * sqrt(inv.fish[2, 2])


xval <- seq(1.5,1.9,length=500); yval <- seq(-1,1,length=500)
zvals <- matrix(rep(1,length(xval)*length(yval)), nrow =  length(xval))
for (i in 1:length(xval)){
  for (j in 1:length(yval)){
    zvals[i,j] <- -myloglik(c(xval[i],yval[j]), xnoi, 500)
  }
}
# image(xval,yval,zvals,col = hcl.colors(150, "terrain"))
# contour(xval,yval,zvals,add=T)
image(xval,yval,zvals,col = hcl.colors(100, "YlOrRd", rev = TRUE))
contour(xval,yval,zvals,add=T)
# points(ML[1],ML[2],pch=19)



myloglik <- function(theta,data){
  n <- length(data)
  llik <- sum(dnorm(data,my_logis(theta[1],c(theta[2],data[1:(n-1)])),sqrt(1/theta[3]),log=T))
  return(-llik)
}

set.seed(54321)
par(mfrow=c(1,1))
n <- 250
xnoi <- noisy_orbit(n,c(1,0,-1.71),0.5,500)
plot(xnoi,col="blue",lwd=1,xlab="n",ylab=expression(x[n]),type="l",ylim=c(-1.5,1.5))

theta.start <- c(1.5, 0.2,200)
theta.start

out <- nlm(myloglik, theta.start, data = xnoi, hessian = T)
theta.hat <- out$estimate
theta.hat
fish <- out$hessian
fish
conf.level <- 0.95
crit <- qnorm((1 + conf.level)/2)
inv.fish <- solve(fish)
theta.hat[1] + c(-1, 1) * crit * sqrt(inv.fish[1, 1])
theta.hat[2] + c(-1, 1) * crit * sqrt(inv.fish[2, 2])
theta.hat[3] + c(-1, 1) * crit * sqrt(inv.fish[3, 3])



AR2.sim <- function(n, ar1, ar2, sd)
{
  Xt = c(0,0)
  for (i in 2:(n+1))
  {
    Xt[i+1] = ar1*Xt[i] + ar2*Xt[i-1] + rnorm(1,mean=0,sd=sd)
  }
  return(Xt[-c(1,2)])
}
Xt = AR2.sim(100, 0.15, 0.73, 2)
plot(Xt, type = "o")


x <- AR2.sim(25, 0.23, 0.81, 2.5)

plot(x,type="o")

fit <- ar(x, aic = TRUE, order.max = 3, method = "mle")
fit$ar
se <- sqrt(fit$asy.var.coef)
se



setwd("/home/kkaloudis/Documents/Mathematics/PostDoc UofA/MSc Comp. Stats/Assignments/III")
write.table(x, "data_ex3.txt", append = FALSE, sep = " ", dec = ".",
            row.names = F, col.names = F)
