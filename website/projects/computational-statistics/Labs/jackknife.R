rm(list=ls(all=T))
par(mar=c(3.5,3.5,1.5,1.5),mgp=c(2.4,0.8,0)) 

#################################################################################################

# jackknife estimation: confidence intervals for the mean and variance from a Gamma sample
x <- rgamma(20,shape=1,rate=0.2) 
hist(x)
plot(x)
mean(x)
var(x)

theta_m <- mean(x)
theta_v <- var(x)
n <- length(x)
partials_m <- rep(0,n)  
partials_v <- rep(0,n)  
for (i in 1:n){
  partials_m[i] <- mean(x[-i])
  partials_v[i] <- var(x[-i])
}
pseudos_m <- (n*theta_m) - (n-1)*partials_m
jack.est_m <- mean(pseudos_m)
jack.se_m <- sqrt(var(pseudos_m)/n)
alpha = 1-0.95
CI_m <- qt(alpha/2,n-1,lower.tail=FALSE)*jack.se_m
jack.ci_m <- c(jack.est_m - CI_m, jack.est_m + CI_m)
jack.ci_m
#
pseudos_v <- (n*theta_v) - (n-1)*partials_v
jack.est_v <- mean(pseudos_v)
jack.se_v <- sqrt(var(pseudos_v)/n)
alpha = 1-0.95
CI_v <- qt(alpha/2,n-1,lower.tail=FALSE)*jack.se_v
jack.ci_v <- c(jack.est_v - CI_v, jack.est_v + CI_v)
##
jack.ci_m
jack.ci_v

##############################
# CODE FROM https://bio723-class.github.io/Bio723-book/randomization-jackknife-and-bootstrap.html#jackknifing-in-r
##############################

jknife <- function(x, fxn, ci=0.95) {
  theta <- fxn(x)
  n <- length(x)
  partials <- rep(0,n)  
  for (i in 1:n){
    partials[i] <- fxn(x[-i])
  }
  pseudos <- (n*theta) - (n-1)*partials
  jack.est <- mean(pseudos)
  jack.se <- sqrt(var(pseudos)/n)
  alpha = 1-ci
  CI <- qt(alpha/2,n-1,lower.tail=FALSE)*jack.se
  jack.ci <- c(jack.est - CI, jack.est + CI)
  list(est=jack.est, se=jack.se, ci=jack.ci, pseudos = pseudos, partials=partials)
}

# jackknife estimation: confidence intervals for the mean and variance from a Poisson sample

psample <- rpois(25,4) # 25 observations from poisson with lambda = 4
mean(psample)
var(psample)

jack.means <- jknife(psample, mean)
jack.vars <- jknife(psample, var)

jack.means$ci # 95% bootstrap CI for mean
jack.vars$ci # 95% boostrap CI for vars

# how often sample means and variances (same sample size) are contained in the CI
psamples <- matrix(rpois(25*500,4),ncol=25,byrow=T)
dim(psamples)

# create a convenience function
get.ci <- function(x) { return(x$ci) }  #x$ci gives confidence interval

# generate jackknife estimates for mean
j.mean <- apply(psamples, 1, jknife, mean)

# make matrix that holds 95% confidence intervals of mean
mean.ci <- t(sapply(j.mean, get.ci))
mean.ci[1,]
mean.ci[2,]

# check how often true mean is w/in CI
includes.true.mean <- sum(mean.ci[,1] <=4 & mean.ci[,2] >= 4)
includes.true.mean

inds <- which(mean.ci[,1] <=4 & mean.ci[,2] >= 4)

includes.true.mean/500  

plot(c(),ylim=c(0,50),xlim=c(2,6),main="Confidence Intervals (mean)",xlab="",ylab="",yaxt='n')
for (i in 1:50){
  if (i %in% inds){
    lines(c(mean.ci[i,1],mean.ci[i,2]),c(i,i),col="green")    
  } else {
    lines(c(mean.ci[i,1],mean.ci[i,2]),c(i,i),col="red")    
  }
}
abline(v=4,col="black",lwd=2,lty=2)

# now the same for variances
j.var <- apply(psamples, 1, jknife, var)
var.ci <- t(sapply(j.var, get.ci))
includes.true.var <- sum(var.ci[,1] <=4 & var.ci[,2] >= 4)
includes.true.var
includes.true.var/500  

inds <- which(var.ci[,1] <=4 & var.ci[,2] >= 4)

plot(c(),ylim=c(0,200),xlim=c(0,15),main="Confidence Intervals (variance)",xlab="",ylab="",yaxt='n')
for (i in 1:200){
  if (i %in% inds){
    lines(c(var.ci[i,1],var.ci[i,2]),c(i,i),col="green")    
  } else {
    lines(c(var.ci[i,1],var.ci[i,2]),c(i,i),col="red")    
  }
}
abline(v=4,col="black",lwd=2,lty=2)


# In the case of the variance it did less well. The jackknife confidence intervals work well when the estimator is normally distributed. 
# We might improve the jackknife CIs: use a normalizing transformation, like the logarithm function:

log.var <- function(x){log(var(x))}
j.log.var <- apply(psamples, 1, jknife, log.var)
log.var.ci <- t(sapply(j.log.var, get.ci))
includes.true.var.transformed <- sum(log.var.ci[,1] <=log(4) & log.var.ci[,2] >= log(4))

# an improvement in the performance of the 95% CIs
includes.true.var.transformed/500  

inds <- which(log.var.ci[,1] <=log(4) & log.var.ci[,2] >= log(4))

plot(c(),ylim=c(0,500),xlim=c(0,3.5),main="Confidence Intervals (variance)",xlab="",ylab="",yaxt='n')
for (i in 1:500){
  if (i %in% inds){
    lines(c(log.var.ci[i,1],log.var.ci[i,2]),c(i,i),col="green")    
  } else {
    lines(c(log.var.ci[i,1],log.var.ci[i,2]),c(i,i),col="red")    
  }
}
abline(v=log(4),col="black",lwd=2,lty=2)


########################################################################################
########################################################################################





