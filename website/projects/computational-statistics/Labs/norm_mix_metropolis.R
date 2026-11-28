rm(list=ls(all=T))
par(mar=c(3.5,3.5,1,4.5),mgp=c(2.4,0.8,0)) 
#################################################################################################
#
dtarget <- function(xvals,ws, mus, sds){
  if (sum(ws) != 1){
    stop("Weights have to sum to one !!!")
  }
  y <- 0; ncomps <- length(mus)
  for (i in 1:ncomps) y <- y + ws[i] * dnorm(xvals, mus[i], sds[i])
  return(y)
}
#
gen_sample <- function(n,ws, mus, sds) {
  ncomps <- length(mus)
  comps <- sample(1:ncomps,prob=ws,size=n,replace=T)
  x <- rnorm(n,mean=mus[comps],sd=sds[comps])
  return(x)
}
#
gfmm_met <- function(nsims,ws,ms,sds,propvar,burnin=0,thin=1,myseed=12345){
  ncoms <- length(ms);  ndraws <- floor((nsims-burnin)/thin);
  x <- numeric(ndraws); aprobs <- numeric(nsims)
  xcurr <- -5
  set.seed(myseed)
  print("########### START MCMC ###########")
  for (i in 2:nsims){
    if (i %% 10000 == 0) print(paste0("MCMC Iteration: " , i))
    xprop <- rnorm(1, xcurr, sqrt(propvar))
    aprobs[i] <- min(1, dtarget(xprop,ws,ms,sds)/dtarget(xcurr,ws,ms,sds))
    u <- runif(1)
    if (u < aprobs[i]) {
      xcurr <- xprop
    } 
    # store chain after burn-in with (optional thinning)
    if (i > burnin & (i - burnin)%%thin == 0) { 
      x[(i - burnin)/thin] <- xcurr
    }
  }
  print("########### MCMC END ########### ")
  return(list("sample"=x,"acc.probs"=aprobs))  
}
############

#
ws <- c(0.2,0.3,0.3, 0.2)
# ms <- c(-2,3,18,-7)
ms <- c(0,0,0,0)
sds <- c(2,1,6,0.3)
#
ws <- c(0.8, 0.2)
ms <- c(-6,30)
sds <- c(1,0.05)
#
# gxs <- seq(-15,40,length.out = 10000)
gxs <- seq(-10,40,length.out = 10000)
gden <- dtarget(gxs,ws,ms,sds)
plot(gxs, gden, type="l", col="red",lwd=2)
#
# nsims <- 150000; propvar <- 30;
nsims <- 250000; propvar <- 20;
mysample <- gfmm_met(nsims,ws,ms,sds,propvar,burnin = 5000, thin=20, myseed=12345)
##
aprob <- mysample$acc.probs
x <- mysample$sample
#
par(mfrow=c(2,2))
hist(x, freq = FALSE, breaks=100, col="goldenrod3", border ="goldenrod3", main="RW-Metropolis sample")
lines(gxs, gden, lwd = 2, col = "darkviolet")
plot(cumsum(aprob)/seq(1,length(aprob)), type = "l",main="Acceptance probability",ylab="acc. prob")
plot(x[seq(1,length(x),by=5)],type = "l",main="Trace plot",ylab="sample")
acf(x)
par(mfrow=c(1,1))
########################################################################################
########################################################################################
#
posterior <- function(x,ws, mus, sds) {
  y <- numeric(length(x)); ncomps <- length(mus)
  for (j in 1:length(x)){
    for (i in 1:ncomps) y[j] <- y[j] + ws[i] * dnorm(x[j], mus[i], sds[i])
  }
  return(prod(y))
}
#
#
gfmm_met_Ident <-function(x,nsims,ws,ms,prop.pars,burnin=0,thin=1){
  ncoms <- length(ms);  ndraws <- floor((nsims-burnin)/thin);
  estvars <- matrix(numeric(ncoms*ndraws),ncol=ncoms); aprobs <- numeric(nsims)
  varcurr <- rep(1,ncoms)
  print("########### START MCMC ###########")
  for (i in 2:nsims){
    if (i %% 10000 == 0) print(paste0("MCMC Iteration: " , i))
    varprop <- mvrnorm(1, varcurr, diag(prop.pars))
    # varprop <- 1/rgamma(3, shape=prop.pars[1], rate=prop.pars[2])
    if (sum(varprop>0)==ncoms){
      aprobs[i] <- min(1, posterior(x,ws,ms,sqrt(varprop))/posterior(x,ws,ms,sqrt(varcurr)))
    } else {
      aprobs[i] <- 0
    }
    u <- runif(1)
    if (u < aprobs[i]) {
      varcurr <- varprop
    } 
    # store chain after burn-in with (optional thinning)
    if (i > burnin & (i - burnin)%%thin == 0) { 
      estvars[(i - burnin)/thin,] <- varcurr
    }
  }
  print("########### MCMC END ########### ")
  return(list("sample"=estvars,"acc.probs"=aprobs))  
}
############
##
ws <- c(0.7,0.3)
ms <- c(-3.5,6.5)
sds <- c(2,1)
#
gxs <- seq(-12,15,length.out = 10000)
gden <- dtarget(gxs,ws,ms,sds)
plot(gxs, gden, type="l", col="red",lwd=2)
#
set.seed(123)
data <- gen_sample(250,ws,ms,sds)
hist(data, freq = FALSE, breaks=25, col="cyan", border ="cyan", main="data")
lines(gxs, gden, lwd = 2, col = "navyblue")
#
nsims <- 20000; prop.pars <- rep(0.1,length(ms));
mysample <- gfmm_met_Ident(data,nsims,ws,ms,prop.pars,burnin=5000)
##
aprob <- mysample$acc.probs
x <- mysample$sample
sqrt(apply(x,2,mean))
#
par(mfrow=c(2,2))
hist(x[,1], freq = FALSE, breaks=100, col="yellow", border ="yellow", main=expression(sigma[1]^2))
abline(v=sds[1]^2,lwd=2,col="brown")
hist(x[,2], freq = FALSE, breaks=100, col="yellow", border ="yellow", main=expression(sigma[2]^2))
abline(v=sds[2]^2,lwd=2,col="brown")
#
plot(x[,1],type="l")
abline(h=sds[1]^2,col="red")
plot(x[,2],type="l")
abline(h=sds[2]^2,col="red")
par(mfrow=c(1,1))
############
plot(cumsum(aprob)/seq(1,length(aprob)), type = "l",main="Acceptance probability",ylab="acc. prob")
#
acf(x)
############
