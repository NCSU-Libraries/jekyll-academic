rm(list=ls(all=T))
par(mar=c(3.5,3.5,1,4.5),mgp=c(2.4,0.8,0)) 

#################################################################################################
library("MASS")
library("emdbook")
#################################################################################################

adaptiveMetropolis <- function(d,nsims,tburn,tstar,heps,C0,Ctarget,adapt=T,burnin=0,thin=1){
  #######################################################################
  # Adaptive Metropolis sampler, proposed by Haario et al. (2001)
  # based on https://github.com/tom-jin/AdaptiveMetropolis
  #######################################################################
  #   nsims: number of simulations
  #   d: dimension of the multivariate Normal target distribution.
  #   tburn: discard during adaptation samples up to tburn
  #   tstar: time-point when adaptation begins 
  #   heps: \epsilon parameter for the adaptive covariance  
  #   C0: covariance matrix for the initial period before adaptation
  #   Ctarget: covariance matrix of the target density
  #   adapt: if TRUE, the sampler is adaptive Metropolis, otherwise RWMH
  #######################################################################
  # initialization
  sd = 2.38^2/d
  xcurr <- rep(0,d)
  ndraws <- floor((nsims-burnin)/thin)
  mysample <- matrix(numeric(d*ndraws),ncol=d)
  print("########### START MCMC ###########")
  for (i in 1:nsims){  # sampler
    if (i %% 1000 == 0) print(paste0("MCMC Iter. = ",i))
    
    if (adapt==T){
      if (i <= tstar){ # initial period
        x.star <- mvrnorm(1,xcurr,C0) # standard Gaussian proposal
        acc_prob = dmvnorm(x.star, rep(0,d), Ctarget, log=T) - dmvnorm(xcurr, rep(0,d), Ctarget, log=T)
      }else { # adaptation period
        x.star <- mvrnorm(1,xcurr,Ct) # adapted Covariance Ct
        acc_prob = dmvnorm(x.star, rep(0,d), Ctarget, log=T) - dmvnorm(xcurr, rep(0,d), Ctarget, log=T)
      }
    } else { #no adaptation, standard RWMet
      x.star <- mvrnorm(1,xcurr,C0) # standard Gaussian proposal
      acc_prob = dmvnorm(x.star, rep(0,d), Ctarget, log=T) - dmvnorm(xcurr, rep(0,d), Ctarget, log=T)    
    }
    u <- runif(1) # draw random value & compare with acc. prob
    if (log(u)<acc_prob){
      xcurr <- x.star
    }
    # store chain after burn-in with (optional thinning)
    if (i > burnin & (i - burnin)%%thin == 0) { 
      mysample[(i - burnin)/thin,] <- xcurr
    }
    # update covariance estimate
    if (adapt==T){
      if (i == tburn){ # initialize adaptation
        Ct <- sd*heps*diag(1,d)
        xbarprev <- xcurr
      } else if (i > tburn){
        istar <- i-tburn+1
        xbarcurr <- (xbarprev*(istar-1)+xcurr)/istar
        Ct <- (istar-1)*Ct/istar + sd/istar * (istar*xbarprev%*%t(xbarprev)-(istar+1)*xbarcurr%*%t(xbarcurr)+
                                            xcurr%*%t(xcurr)+heps*diag(1,d))
        xbarprev <- xbarcurr
      }
    }
  }
  print("########### MCMC END ########### ")
  return(mysample)
}

# Generate a multivariate Gaussian target distribution
d <- 10 # dimension
rvals <- matrix(rnorm(d*d),d,d) # random values the covariance matrix generation
Ctarget <- rvals%*%t(rvals)+diag(0.1,d) # create a covariance matrix
  
# Run AM
C0 <- diag(rep(0.1,d))
nsims <- 30000; tburn <- 500; tstar <- 5000; heps <- 0.1;
ad.sample <- adaptiveMetropolis(d,nsims,tburn, tstar,heps,C0,Ctarget,burnin=20000,adapt=T,thin=1)
rw.sample <- adaptiveMetropolis(d,nsims,tburn, tstar,heps,C0,Ctarget,burnin=20000,adapt=F,thin=1)

length(unique(ad.sample[,1]))/length(ad.sample[,1])
length(unique(rw.sample[,1]))/length(rw.sample[,1])

# Traceplots
par(mfrow=c(1,2))
plot(ad.sample[,4],type='l')
plot(rw.sample[,4],type='l')
#
acf(ad.sample[,4])
acf(rw.sample[,4])
#
plot(cumsum(ad.sample[,1])/cumsum(seq(1,length(ad.sample[,1]))),type="l")
plot(cumsum(rw.sample[,1])/cumsum(seq(1,length(rw.sample[,1]))),type="l")
par(mfrow=c(1,1))

datapoints <- mvrnorm(20000,rep(0,d),Ctarget)
#
plot(ad.sample[,1:2],cex=0.5)
points(rw.sample[,1:2],cex=0.5,col="red")
points(datapoints[,1:2],col="green",pch=3)


library(RColorBrewer)
rf <- colorRampPalette(rev(brewer.pal(11,'Spectral')))
r <- rf(32)
k <- kde2d(ad.sample[1000:10000,10], ad.sample[1000:10000,5],n=100)
krw <- kde2d(rw.sample[1000:10000,10], rw.sample[1000:10000,5],n=100)
l <- kde2d(datapoints[,10], datapoints[,5],n=100)
par(mfrow=c(1,3))
image(k, col=r)
image(krw, col=r)
image(l, col=r)
par(mfrow=c(1,1))


