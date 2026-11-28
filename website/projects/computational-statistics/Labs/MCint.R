#################################################################################################
rm(list=ls(all=T))
par(mar=c(3.5,3.5,1.5,1.5),mgp=c(2.4,0.8,0)) 
#################################################################################################

## Integral in (0,1) MC estimator 

MCIntegral<-function(N, g)
{
  c <- 0
  for(i in 1:N) c <- c + g(runif(1))
  return(c/N)
}

MCIntegral_v <-function(N, g)
{
  return(mean(g(runif(N))))
}
##

# int_0^1 log ( x ) dx = -1

nsims <- 5000
est1000 <- numeric(nsims)
start_time <- Sys.time()
for (i in 1:nsims){
  # est1000[i] <- MCIntegral(1000, log)
  est1000[i] <- MCIntegral_v(1000, log)
}
end_time <- Sys.time()
end_time - start_time

plot(density(est1000))

nsims <- 5000
est10000 <- numeric(nsims)
start_time <- Sys.time()
for (i in 1:nsims){
  est10000[i] <- MCIntegral_v(10000, log)
}
end_time <- Sys.time()
end_time - start_time

plot(density(est1000),col="red", lwd=2, ylim=c(0,40))
lines(density(est10000),col="blue", lwd=2)
abline(v=mean(est1000),col="red",lty=2)
abline(v=mean(est10000),col="blue",lty=2)

sd(est1000)
sd(est10000)

100*(sd(est10000)-sd(est1000))/sd(est1000)



MCIntegral(1000, sin)
integrate(sin,0,1)

########################################

nsims <- c(100, 1000, 10000, 100000)
sderrors <- numeric(length(nsims))
esttemp <- numeric(5000)

for (i in 1:length(nsims)){
  print(i)
  for (j in 1:5000){
    esttemp[j] <- MCIntegral_v(nsims[i], log)
  }
  sderrors[i] <- sd(esttemp)
}

plot(log(nsims), log(sderrors),type="o")

lm(log(sderrors) ~ log(nsims))

########################################
##
# int_0_infty Exp ( x | 5 ) dx = int_0_1 5 x^-2 exp ( − 5 ( 1/ x − 1 ) ) dx = 1
myfun<-function(x) return(x^(-2)*5*exp(-5*(x^(-1)-1)))
MCIntegral(100000, myfun)
integrate(myfun,0,1)




#####################################################

## estimator for I = ∫ 0_1 ∫ 0_1 exp ( x + y )^2 dxdy

N=100000;s=0
for(i in 1:N) {
  x<-runif(1);y<-runif(1)
  s <- s+exp((x+y)^2)
}
s=s/N
s #num. integration gives 4.899158851

#####################################################

## running average trajectory.
N=100000;s=0;v<-c()
for(i in 1:N) {
  x<-runif(1);y<-runif(1)
  s<-s+exp((x+y)^2)
  if(i>200) v<-append(v, s/i)
}
s=s/N
plot(v, type='l', pch=".") #plot the running average of the MC integration
abline(4.9, 0, ylim=c(200, 100000),col="red") # add the line y=4.9

#####################################################
# h(x,y) = xy I(0<x<y<1): find normalizing constant

N=100000;s=0
for(i in 1:N) {
  x<-runif(1);y<-runif(1)
  if(x<y) s<-s+x*y
}
s=s/N

#####################################################
# MC Hypothesis testing

n <- 20
alpha <- 0.05
mu0 <- 500
sigma <- 100
r <- 10000
p <- numeric(r)
for (i in 1:r){
  x <- rnorm(n, mu0, sigma)
  T <- t.test(x, alternative="greater", mu=mu0)
  p[i] <- T$p.value
}
p.hat <- mean(p < alpha) ; p.hat
se.hat <- sqrt(p.hat*(1-p.hat)/r) ; se.hat
#####################################################
# estimation of E{|x1-x2|}, x_i ~ N(0,1)
# true values:E(|X 1 − X 2 |) = 2/ π = 1.128379 kai Var(|X 1 − X 2 |) = 2 − 4/π
n <- 1000
g <- numeric(n)
for (i in 1:n){
x <- rnorm(2)
g[i] <- abs(x[1]-x[2])
}
theta <- mean(g) ; theta
se.th <- sqrt(sum((g-theta)^ 2))/n ; se.th
# real value of se(\hat{theta}) = \sqrt{(2-4pi) / n}
#####################################################

# Monte Carlo approach to estimate the standard normal cdf
# use symmetry and y = t/x --> dt = x dy
# θ = \int_{0}^{x} e −t^2/2 dt
# θ = \int_{0}^{1} xe^{−(xy)^2/2} dy.
# θ = E_Y [xe^{−(xY)^2 /2]
#If x > 0, the estimate
#of Φ(x) is 0.5 + \hat{θ}/ 2π. If x < 0 compute Φ(x) = 1 − Φ(−x).

x <- seq(.1, 2.5, length = 10)
m <- 10000
u <- runif(m)
cdf <- numeric(length(x))
for (i in 1:length(x)) {
  g <- x[i] * exp(-(u * x[i])^2 / 2)
  cdf[i] <- mean(g) / sqrt(2 * pi) + 0.5
}

Phi <- pnorm(x)
print(round(rbind(x, cdf, Phi), 3))

# E[I(Z ≤ x)] = P (Z ≤ x) = Φ(x)
x <- seq(.1, 2.5, length = 10)
m <- 10000
z <- rnorm(m)
dim(x) <- length(x)
p <- apply(x, MARGIN = 1,
           FUN = function(x, z) {mean(z < x)}, z = z)

Phi <- pnorm(x)
print(round(rbind(x, p, Phi), 3))

# Estimate the variance of the estimator, and construct 
# approximate 95% confidence intervals for the estimate of Φ(2) and Φ(2.5).

x <- 2
m <- 10000
z <- rnorm(m)
g <- (z < x) #the indicator function
v <- mean((g - mean(g))^2) / m
cdf <- mean(g)
c(cdf, v)
c(cdf - qnorm(0.975) * sqrt(v), cdf + qnorm(0.975) * sqrt(v))

