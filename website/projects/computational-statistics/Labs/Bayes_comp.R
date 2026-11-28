rm(list=ls(all=T))
par(mar=c(3.5,3.5,1,4.5),mgp=c(2.4,0.8,0)) 

##########################################################
## posterior inference (conjugacy)
# https://kevintshoemaker.github.io/NRES-746/LECTURE6.html#The_brute_force_method

thetas <- seq(0,1,length=1000)
# prior specification
# ap <- 1; bp <- 1; # noninformative
ap <- 15; bp <- 5; # informative
# data (number of successes y in n repetitions)
n <- 10; y <- 3;

prior <- dbeta(thetas,ap,bp)
posterior <- dbeta(thetas,ap+y,bp+n-y)
likelihood <- dbinom(y,n,thetas)

plot(thetas,prior,ylim=c(0,5),type="l",lwd=1,lty=2,col="red",ylab="Density",xlab=expression(theta))
points(thetas,posterior,type="l",col="black",lwd=2,lty=1)
points(thetas,5*likelihood,type="l",col="blue",lwd=2,lty=2)
axis(4,at=seq(0,2,by=0.4),labels = seq(0,0.5,by=.1))
mtext("Likelihood (scaled, relative plausibility)", side=4, col="red",line=3)
legend("topright", legend=c("prior","posterior","likelihood"), lwd=c(2,1,2), lty=c(2,1,2), col=c("red","black","blue"))

# https://www.bayesrulesbook.com/chapter-3.html
library(bayesrules)
library(tidyverse)

# Plot the Beta(45, 55) prior
plot_beta(45, 55)
plot_beta_binomial(alpha = 45, beta = 55, y = 30, n = 50)
summarize_beta_binomial(alpha = 45, beta = 55, y = 30, n = 50)

# Sequential Bayesian analysis 
# Day 	Data 	            Model
# 0   	NA 	              Beta(1,10)
# 1   	Y = 8 of n = 10 	Beta(9,12)
# 2   	Y = 17 of n = 20 	Beta(26,15)
# 3   	Y = 1 of n = 10 	Beta(27,24) 
# 4     Y = 18 of n = 21  Beta(45,27)
thetas <- seq(0,1,length=1000)
prior <- dbeta(thetas,1,10)
post1 <- dbeta(thetas,9,12)
post2 <- dbeta(thetas,26,15)
post3 <- dbeta(thetas,27,24)
post4 <- dbeta(thetas,45,27)

plot(thetas,prior,ylim=c(0,26),type="l",lwd=1,lty=1,col="black",ylab="Density",xlab=expression(theta),yaxt = "n")
polygon(c(thetas, rev(thetas)), c(rep(0,length(thetas)),rev(prior)), col = rgb(1, 0, 0,0.5) )
polygon(c(thetas, rev(thetas)), c(rep(5,length(thetas)),rev(5+post1)), col = rgb(0, 1, 0,0.5) )
polygon(c(thetas, rev(thetas)), c(rep(10,length(thetas)),rev(10+post2)), col = rgb(0, 0, 1,0.5) )
polygon(c(thetas, rev(thetas)), c(rep(15,length(thetas)),rev(15+post3)), col = rgb(0, 0.5, 0.5,0.5) )
polygon(c(thetas, rev(thetas)), c(rep(20,length(thetas)),rev(20+post4)), col = rgb(0.5, 0, 0.5,0.5) )
axis(2, at = c(0,5,10,15,20), labels = c("Prior","Day 1","Day 2","Day 3","Day 4"))

################################################################################
## posterior inference (cont.)
par(mar=c(3.5,3.5,1,1)) 

# We compute the posterior distribution of the transmission probability.
#The sampling distribution is binomial, the prior distribution is Beta, so the posterior distribution is Beta.

x = seq(0,1, by = .01)
## Observed data
## Generate a vector of the observed number of trials in the four experiments
n=c(5,20,50,1000)
## Generate a vector of the number of successes (infections) in the four experiments
y=c(2,8,20,400)
##Set up noninformative Beta prior distributions
my.alpha = 1
my.beta = 1

posta = matrix(0, nrow=4, ncol = length(x))
##plot the four posterior densities using different amounts of data from
## the four experiments

par(mfrow=c(2,2))
# loop through the for graphs. Use a for loop
for (i in 1:4){
  posta[i,] = dbeta(x,my.alpha+y[i],my.beta+n[i]-y[i])
  plot(x,posta[i,], type = "l", ylab ="Density", xlab="p")
  lines(x,dbeta(x,my.alpha,my.beta),col="red")
  legend("topright", legend=c("posterior","prior"), lwd=c(1,1),col=c("black","red"))
}
par(mfrow=c(1,1))

## Posterior summaries using closed form distributions
#prior mean
priormean = my.alpha/(my.alpha + my.beta)
priormean
# posterior mean
postmean= (my.alpha+y)/(my.alpha+my.beta+n)
postmean
round(postmean,4)
#posterior median
postmedian=qbeta(0.5, my.alpha+y, my.beta+n-y)
round(postmedian,4)

#median, 95% equitailed posterior or credible interval
# use qbeta to get the values at the given quantiles
# set up matrix
post95int=matrix(0,4,3)
for (i in 1:4){
  post95int[i,] = qbeta(c(0.5, 0.025,0.975), my.alpha+y[i], my.beta+n[i]-y[i])
}
round(post95int,3)

#Set the number of samples
nsamp=5000
#Set up matrix
post=matrix(0,4,nsamp)
par(mfrow=c(2,2))
for (i in 1:4){
  post[i,]=rbeta(nsamp,my.alpha+y[i],my.beta+n[i]-y[i])
  hist(post[i,], xlim=c(0,1), xlab = "p ", ylab = "Frequency")
}
par(mfrow=c(1,1))

#Posterior summaries using random samples
# posterior mean
postmeanr = apply(post,1,mean)
postmeanr
#Compare with analytic posterior mean
postmean
# Get all summaries of all four rows at the same time
apply(post, 1, summary)

## Now use different informative conjugate priors
alpha1 = c(1,2,50,3,12,60,4,16)
beta1 = c(1,2,50,2,8,40,1,4)
priorsum = alpha1+beta1
priormean = alpha1/(alpha1+beta1)
priorsum
priormean
n1 = 50
y1 = 20
post95int2 = matrix(0,length(alpha1),3)

for (i in 1:length(alpha1)){
  post95int2[i,] = qbeta(c(0.5,0.025,0.975), alpha1[i]+y1, beta1[i]+n1-y1)
}
round(post95int2,3)



################################################################################


## https://vioshyvo.github.io/Bayesian_inference/summarizing-the-posterior-distribution.html

## Poisson-Gamma model (CI)
lambda_true <- 3
y <- c(4, 3, 11, 3, 6)
# y <- rpois(1000,lambda_true)
n <- length(y)
alpha <- 1; beta <- 1 #prior Ga(1,1)

alpha_conf <- 0.05 # conf. level
alpha_1 <- sum(y) + alpha
beta_1 <- n + beta
#0.025- and 0.975-quantiles
q_lower <- qgamma(alpha_conf / 2, alpha_1, beta_1)
q_upper <- qgamma(1 - alpha_conf / 2, alpha_1, beta_1)
c(q_lower, q_upper)

lambda <- seq(0,7, by = 0.001) # set up grid for plotting

plot(lambda, dgamma(lambda, alpha_1, beta_1), type = "l", lwd = 2, col = "darkviolet",
     ylim = c(0, 1.5), xlab = expression(lambda),
     ylab = expression(paste("p(", lambda, "|y)")))

y_val <- dgamma(lambda, alpha_1, beta_1)
x_coord <- c(q_lower, lambda[lambda >= q_lower & lambda <= q_upper], q_upper)
y_coord <- c(0, y_val[lambda >= q_lower & lambda <= q_upper], 0)
polygon(x_coord, y_coord, col = 'pink', lwd = 2,  border = 'violet')
abline(v = lambda_true, lty = 2)
lines(lambda, dgamma(lambda, alpha, beta),
      type = 'l', lwd = 2, col = 'orange')
legend('topright', inset = .02, legend = c('prior', 'posterior'),
       col = c('orange', 'violet'), lwd = 2)


## HPD
alpha_conf <- .05
alpha_1 <- 11
beta_1 <- 30
alpha_2 <- 25
beta_2 <- 8

mixture_density <- function(x, alpha_1, alpha_2, beta_1, beta_2) {
  .5 * dbeta(x, alpha_1, beta_1) + .5 * dbeta(x, alpha_2, beta_2)
}

# generate data to compute empirical quantiles
n_sim <- 1000000
theta_1 <- rbeta(n_sim / 2, alpha_1, beta_1)
theta_2 <- rbeta(n_sim / 2, alpha_2, beta_2)
theta <- sort(c(theta_1, theta_2))

lower_idx <- round((alpha_conf / 2) * n_sim)
upper_idx <- round((1 - alpha_conf / 2) * n_sim)
q_lower <- theta[lower_idx]
q_upper <- theta[upper_idx]

x <- seq(0,1, by = 0.001)
y_val <- mixture_density(x, alpha_1, alpha_2, beta_1, beta_2)
x_coord <- c(q_lower, x[x >= q_lower & x <= q_upper], q_upper)
y_coord <- c(0, y_val[x >= q_lower & x <= q_upper], 0)

plot(x, mixture_density(x, alpha_1, alpha_2, beta_1, beta_2),
     type='l', col = 'violet', lwd = 2,
     xlab = expression(theta), ylab = 'density')
polygon(x_coord, y_coord, col = 'pink', lwd = 2,  border = 'violet')

library('HDInterval')
library("TeachingDemos")
dens <- density(theta)
HPD_region <- HDInterval::hdi(dens, allowSplit = TRUE)
height <- attr(HPD_region, 'height')
lower <- HPD_region[1,1]
upper <- HPD_region[1,2]

x_coord <- c(lower, x[x >= lower & x <= upper], upper)
y_coord <- c(0, y_val[x >= lower & x <= upper], 0)

plot(x, mixture_density(x, alpha_1, alpha_2, beta_1, beta_2),
     type='l', col = 'violet', lwd = 2,
     xlab = expression(theta), ylab = 'density')
polygon(x_coord, y_coord, col = 'pink', lwd = 2,  border = 'violet')

lower <- HPD_region[2,1]
upper <- HPD_region[2,2]
x_coord <- c(lower, x[x >= lower & x <= upper], upper)
y_coord <- c(0, y_val[x >= lower & x <= upper], 0)
polygon(x_coord, y_coord, col = 'pink', lwd = 2, border = 'violet')

abline(h = height, col = 'blue', lty = 2, lwd = 2)

##
u <- runif(n_sim)
k <- as.integer(u > 0.5)
mb_data <- k * rbeta(n_sim, alpha_1, beta_1) + (1-k) * rbeta(n_sim, alpha_2, beta_2)
emph <- emp.hpd(mb_data, conf=0.95)
lower <- emph[1]
upper <- emph[2]
x_coord <- c(lower, x[x >= lower & x <= upper], upper)
y_coord <- c(0, y_val[x >= lower & x <= upper], 0)
polygon(x_coord, y_coord, col = rgb(0, 0, 1,0.5), lwd = 2, border = 'blue')

################################################################################