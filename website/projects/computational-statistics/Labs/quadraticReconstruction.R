rm(list=ls(all=T))
par(mar=c(3.5,3.5,1,4.5),mgp=c(2.4,0.8,0)) 

#################################################################################################

#######################################
## data generation
#######################################

my_quadratic <- function(theta,x){
  return(theta[1]+theta[2]*x+theta[3]*x^2)
}

det_orbit <- function(n,theta,x0){
  x <- numeric(n)
  x[1] <- my_quadratic(theta,x0)
  for (i in 2:n) x[i] <- my_quadratic(theta,x[i-1])
  return(x)
}

noisy_orbit <- function(n,theta,x0,lambda){
  x <- numeric(n)
  x[1] <- my_quadratic(theta,x0) + rnorm(1,0,sqrt(lambda^(-1)))
  for (i in 2:n) x[i] <- my_quadratic(theta,x[i-1]) + rnorm(1,0,sqrt(lambda^(-1)))
  return(x)
}

x0true <- 0.35  # initial condition
thetatrue <- c(1,0,-1.85) # control parameters
lambdatrue <- 750 # noise precision 

set.seed(111)
par(mfrow=c(1,2))
n <- 100
xdet <- det_orbit(n,thetatrue,x0true)
xnoi <- noisy_orbit(n,thetatrue,x0true,lambdatrue)
plot(xdet,col="green",lwd=2,xlab="n",ylab=expression(x[n]),type="l",ylim=c(-1.5,1.5))
lines(xnoi,col="red",lwd=2)
legend("topright", legend=c("deterministic","noisy"), lwd=c(2,2),col=c("green","red"))
#
n <- 250
xdet <- det_orbit(n,thetatrue,x0true)
xnoi <- noisy_orbit(n,thetatrue,x0true,lambdatrue)
plot(xdet[-n],xdet[-1],col="green",xlab=expression(x[n]),ylab=expression(x[n+1]),pch=16,cex=0.75)
points(xnoi[-n],xnoi[-1],col="red",pch=16,cex=0.75)
lines(seq(-1,1,length=1000),my_quadratic(thetatrue,seq(-1,1,length=1000)))
# legend("topright", legend=c("deterministic","noisy"), pch=c(16,16),col=c("green","red"))
par(mfrow=c(1,1))


#################################################################################################

#######################################
## functions for MCMC sampler
#######################################

lambda.update <- function(data,leps, stheta, sx0){
  ss <- length(data)
  lshape <- leps+0.5*ss
  lrate <- leps + 0.5*( (data[1]-my_quadratic(stheta,sx0))^2 + sum((data[-1]- my_quadratic(stheta,data[-ss]))^2) )
  ldraw <- rgamma(1, shape=lshape, rate=lrate)
  # print(ldraw)
  return(ldraw)
}

##################################

x0.update <- function(data, prop_var, slambda, stheta, x0curr,x0bounds){
  ss <- length(data)
  x0prop <- rnorm(1,x0curr,sqrt(prop_var))
  prop_density <- dnorm(data[1],my_quadratic(stheta,x0prop),sqrt(slambda^(-1)))
  curr_density <- dnorm(data[1],my_quadratic(stheta,x0curr),sqrt(slambda^(-1)))
  accprob <- (x0prop<x0bounds[2] & x0prop>x0bounds[1]) * prop_density / curr_density 
  accprob <- min(1, accprob)
  # print(accprob)
  u <- runif(1)
  if (u < accprob){
    x0draw <- x0prop
  }else {
    x0draw <- x0curr
  }
  return(x0draw)
}

##################################

theta.update <- function(data, slambda, stheta, sx0){
  ss <- length(data)
  ## theta_0
  sum0 <- data[1] - (stheta[2]*sx0 + stheta[3]*sx0^2) + sum(data[-1] - (stheta[2]*data[-ss] + stheta[3]*data[-ss]^2))
  lam0 <- slambda*ss
  mu0 <- sum0/ss
  sth0 <- rnorm(1,mu0,sqrt(1/lam0))
  ## theta_1
  sum1 <- sx0 * (data[1]-sth0-stheta[3]*sx0^2) + sum(data[-ss] * (data[-1]-sth0-stheta[3]*data[-ss]^2))
  lam1 <- slambda*(sx0^2+sum(data[-ss]^2))
  mu1 <- 1/(sx0^2+sum(data[-ss]^2)) * sum1                 
  sth1 <- rnorm(1,mu1,sqrt(1/lam1))
  ## theta_2
  sum2 <- sx0^2 * (data[1] - sth0 - sth1*sx0) + sum(data[-ss]^2 * (data[-1] - sth0 - sth1*data[-ss]) )
  lam2 <- slambda * (sx0^4+sum(data[-ss]^4))
  mu2 <- 1/(sx0^4+sum(data[-ss]^4))*sum2
  sth2 <- rnorm(1,mu2,sqrt(1/lam2))
  return(c(sth0,sth1,sth2)) 
}


##################################

quad_Posterior <- function(data, n.sims, initial_vals, prop_var, leps, x0bounds, burnin = 0, thin = 1) {
  # memory allocation
  ndraws <- floor((n.sims-burnin)/thin)
  lambda.draws <- numeric(ndraws)
  theta.draws <- matrix(NA, nrow = ndraws, ncol = 3)
  x0.draws <- numeric(ndraws)
  # initialization
  lambda.cur <- initial_vals[1]
  theta.cur <- initial_vals[2:4]
  x0.cur <- initial_vals[5]
  print("########### START MCMC ###########")
  for (i in 1:n.sims) {
    if (i %% 1000 == 0) print(paste0("MCMC Iter. = ",i))
    lambda.cur <- lambda.update(data,leps, theta.cur, x0.cur) # Gibbs step
    theta.cur <- theta.update(data, lambda.cur, theta.cur, x0.cur) # Gibbs steps
    x0.cur <- x0.update(data, prop_var, lambda.cur, theta.cur, x0.cur,x0bounds) # Metropolis-within-Gibbs step
    if (i > burnin & (i - burnin)%%thin == 0) { # store chain after burn-in with (optional thinning)
      lambda.draws[(i - burnin)/thin] <- lambda.cur
      theta.draws[(i - burnin)/thin,] <- theta.cur
      x0.draws[(i - burnin)/thin] <- x0.cur
    }
  }
  print("########### MCMC END ########### ")
  return(list(lambdas = lambda.draws, thetas = theta.draws, x0s = x0.draws))
}

##############################################################################################

# Run reconstruction
n <- 250
x0true <- 0.35  # initial condition
thetatrue <- c(1,0,-1.85) # control parameters
lambdatrue <- 750 # noise precision 
set.seed(124)
data <- noisy_orbit(n,thetatrue,x0true,lambdatrue)
plot(data,lwd=2,xlab="n",ylab=expression(x[n]),type="l",ylim=c(-1.5,1.5))
plot(data[-n],data[-1],col="black",xlab=expression(x[n]),ylab=expression(x[n+1]),pch=16,cex=0.75)
##
inits <- c(1000,0.8,0.01,-2,0.2)
posteriorSample <- quad_Posterior(data, n.sims=10000, initial_vals=inits, prop_var=0.8, leps=0.001, x0bounds=c(-2,2), burnin = 2, thin = 1)

######### RESULTS ######### 

apply(posteriorSample$thetas,2,mean)
mean(posteriorSample$x0s)
mean(posteriorSample$lambdas)
aratio <- length(unique(posteriorSample$x0s))/length(posteriorSample$x0s)
aratio

par(mfrow=c(1,3))
hist(posteriorSample$thetas[,1],main="",xlab=expression(theta[0]),freq = F, col="goldenrod",border="goldenrod")
abline(v=thetatrue[1],col="darkviolet",lwd=2)
hist(posteriorSample$thetas[,2],main="",xlab=expression(theta[1]),freq = F, col="goldenrod",border="goldenrod")
abline(v=thetatrue[2],col="darkviolet",lwd=2)
hist(posteriorSample$thetas[,3],main="",xlab=expression(theta[2]),freq = F, col="goldenrod",border="goldenrod")
abline(v=thetatrue[3],col="darkviolet",lwd=2)
##
plot(cumsum(posteriorSample$thetas[,1])/seq(1,length(posteriorSample$thetas[,1])),lwd=2,ylab=expression(theta[1]*" RAV"),type="l",col="black")
abline(h=thetatrue[1],col="red",lwd=2)
plot(cumsum(posteriorSample$thetas[,2])/seq(1,length(posteriorSample$thetas[,2])),lwd=2,ylab=expression(theta[2]*" RAV"),type="l",col="black")
abline(h=thetatrue[2],col="red",lwd=2)
plot(cumsum(posteriorSample$thetas[,3])/seq(1,length(posteriorSample$thetas[,3])),lwd=2,ylab=expression(theta[3]*" RAV"),type="l",col="black")
abline(h=thetatrue[3],col="red",lwd=2)
par(mfrow=c(1,1))

plot(posteriorSample$thetas[,3],type="l")

par(mfrow=c(2,2))
hist(posteriorSample$lambdas,main="",xlab=expression(lambda),freq = F, col="goldenrod",border="goldenrod")
abline(v=lambdatrue,col="darkviolet",lwd=2)
hist(posteriorSample$x0,main="",xlab=expression(x[0]),freq = F, col="goldenrod",border="goldenrod")
abline(v=x0true,col="darkviolet",lwd=2)
##
plot(cumsum(posteriorSample$lambdas)/seq(1,length(posteriorSample$lambdas)),lwd=2,ylab=expression(lambda*" RAV"),type="l",col="black")
abline(h=lambdatrue,col="red",lwd=2)
plot(cumsum(posteriorSample$x0)/seq(1,length(posteriorSample$x0)),lwd=2,ylab=expression(x[0]*" RAV"),type="l",col="black")
abline(h=x0true,col="red",lwd=2)

par(mfrow=c(1,3))
acf(posteriorSample$thetas[,1])
acf(posteriorSample$thetas[,2])
acf(posteriorSample$thetas[,3])

par(mfrow=c(1,2))
acf(posteriorSample$x0)
acf(posteriorSample$lambdas)
par(mfrow=c(1,1))

plot(posteriorSample$x0s,type="l")

#################################################################################################

# larger data set

n <- 500
x0true <- 0.15  # initial condition
thetatrue <- c(1,0,-1.75) # control parameters
lambdatrue <- 1000 # noise precision 
set.seed(124)
data <- noisy_orbit(n,thetatrue,x0true,lambdatrue)
plot(data,lwd=2,xlab="n",ylab=expression(x[n]),type="l",ylim=c(-1.5,1.5))

##
inits <- c(1000,0.8,0.01,-2,0.2)
posteriorSample <- quad_Posterior(data, n.sims=30000, initial_vals=inits, prop_var=0.8, leps=0.001, x0bounds=c(-2,2), burnin = 5000, thin = 5)

#################################################################################################
