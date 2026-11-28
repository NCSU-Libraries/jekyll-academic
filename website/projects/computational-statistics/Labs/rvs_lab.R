#user-defined function
getsampledistr<-function(sample){
  D<- NULL
  P<- NULL
  L<-sample
  while(length(L)!=0){
    D<-append(D, L[1])
    L<-L[L!=L[1]]
  }
  for(i in 1:length(D)){
    x<-D[i]
    counter<-0
    for(j in 1:length(sample)) if(x==sample[j]) counter<-counter+1
    P<-append(P, counter/length(sample))
  }
  v<-c(D, P)
  plot(D, P, type="h", lwd=2, col="red", ylim=c(0,0.20), xlim=c(0,20))
  points(D, P, pch=16, cex=1, col="black")
  return(v)
}
###################################################################

## discrete distribution

## plot a discrete distribution:
state=c(1,2,3,4,5); p=c(0.1, 0.1, 0.2, 0.2, 0.4)
plot(state, p, type="h", lwd=2, col="red", ylim=c(0,0.5))
points(state, p, pch=16, cex=1, col="black")

samplediscrete<-function(N=100, p=c(0.1, 0.1, 0.2, 0.2, 0.4), state=c(1,2,3,4,5))
{
  mysample<-c()
  for(i in 1:N)
  {
    s<-0; u<-runif(1)
    for(j in 1:length(p))
    {
      s<-s+p[j]
      if(u<s) {mysample<-append(mysample, state[j]); break}
    }
  }
  return(mysample)
}

mysample<-samplediscrete(N=1000)
counts <- table(mysample)
barplot(counts, main="pmf",
        xlab="x")



###################################################################
## Sampling a vector v = ( v 1 , K , v N ) of independent Bernoulli random deviates
## v i ~ Bernoulli ( p )
BernSampler<-function(p=0.5, N=100){
  v<-c()
  for(i in 1:N) if(runif(1)<p) v<-append(v, 1) else v<-append(v, 0)
  return(v)
}
## Here we sample a vector of independent binomial random
## deviates Bin(nn, pp)
BinSampler<-function(p=0.5, n=20, N=20000){
  v<-c()
  for(i in 1:N){
    sum<-0
    for(j in 1:n) sum<-sum+BernSampler(p=p, N=1)
    v<-append(v, sum)
  }
  return(v)
}

w<-BinSampler(p=0.5, n=20, N=40000); getsampledistr(w)
w<-BinSampler(p=0.75, n=20, N=40000); getsampledistr(w)

## Normal approximation to the Binomial
p <- 0.5
n <- 20
N = 50000
w<-BinSampler(p=p, n=n, N=N); v <- getsampledistr(w)

D<-v[1:(length(v)/2)] 
P<-v[(length(v)/2+1):length(v)]

plot(D, P, type="h", lwd=2, col="goldenrod1", ylim=c(0,0.21),xlim=c(1,20),main="Normal appr.")
points(D, P, pch=16, cex=1, col="goldenrod4")

xs <- seq(1,20,length=1000)
ys <- dnorm(xs, n*p,sqrt(n*p*(1-p)))
lines(xs,ys,lwd=2,col="mediumorchid4")

###################################################################
## sample from the f(x) = 3x^2
n <- 1000
u <- runif(n)
x <- u^(1/3)
hist(x, prob = TRUE,col="beige") #density histogram of sample
y <- seq(0, 1, .01)
lines(y, 3*y^2,col="black",lwd=2) #density curve f(x)


## sample from the exponential distribution
SampleExponential<-function(SS, lambda)
{
  v<-c()
  for(i in 1:SS) v <- append(v, (-1/lambda)*log(runif(1)))
  return(v)
}
# here n=10000, and lambda=1
v<- SampleExponential (10000, 1)
# plot a probability histogram (here freq=FALSE)
hist(v, breaks=50, freq=FALSE, ylim=c(0, 1), xlim=c(0, 8),
     main="n=10000, lambda=1", col="gray35")
curve(dexp(x, rate = 1), col="purple", lwd=3, add=TRUE)

###################################################################

## sample from the generalized Double exponential distribution De(0.5, 1, 1)
Dexponential<-function(SS=10000, p=0.5, lambda1=1, lambda2=1) {
  v<-NULL
  for(i in 1:SS)
  {
    u1<-runif(1);u2<-runif(1)
    if(u1<p) {
      v <- append(v, (1/lambda1)*log(u2))
    }
    else{v <- append(v, (-1/lambda2)*log(u2))
    }
  }
  return(v)
}
## The function of the density of the generalized Double exponential distribution
DDEXP<-function(x, p=0.5, lambda1=1, lambda2=1)
{
  v<-c()
  for(i in 1:length(x))
  {
    if(x[i]<0)
    {
      branch<-p*lambda1*exp(lambda1*x[i])
    }
    else
    {
      branch<-(1-p)*lambda2*exp(-lambda2*x[i])
    }
    v<-append(v, branch)
  }
  return(v)
}
## EXPERIMENT 1
## Take an independent sample of size SS=10000, from the Double Exponential
#distribution De(0.5,1,1)
## that is: Dexponential(SS=10000, p=0.5, lambda1=1, lambda2=1)
v<-Dexponential()
# plot the probability histogram of v
hist(v, breaks=100, freq=FALSE, ylim=c(0, 0.5), xlim=c(-8, 8),
     main="SS=10000, De(0.5, 1, 1)", col="red")

## EXPERIMENT 2
## Take an independent sample of size SS=10000, from De(1/3, 1, 3)
## that is: Dexponential(SS=10000, p=1/3, lambda1=1, lambda2=3)
v<-Dexponential(p=1/3, lambda2=3)
# plot the probability histogram of v
hist(v, breaks=100, freq=FALSE, ylim=c(0, 2), xlim=c(-5, 5),
     main="SS=10000, De(1/3, 1, 3)", col="red")
# Add the graph of the Double Exponential density to the probability histogram
curve(DDEXP(x, p=1/3, lambda2=3), from=-5, to=5, col="blue", lwd=2, add=TRUE)


##########################################################################
## Box-Muller

samplenormal<-function(mu=0, sigma=1, SS=1000){
    sample<-NULL
    for(i in 1:SS/2){
      theta<-runif(1)
      u<-runif(1)
      z<--2*log(u)
      x1=z^(0.5)*cos(2*pi*theta)
      x2=z^(0.5)*sin(2*pi*theta)
      sample<-append(sample, mu+sigma*x1)
      sample<-append(sample, mu+sigma*x2)
    }
    return(sample)
  }
w<-samplenormal(sigma=3, SS=10000)
hist(w, freq=FALSE, breaks=50,col="beige")
curve(dnorm(x,mean=0,sd=3), add=TRUE, xlim=c(-10, 10),col="darkslateblue",lwd=3)


##########################################################################

## generate student's-t as mixture

myrt <- function(n,df){
  x <- numeric(n)
  for (i in 1:n){
    x[i] <- rnorm(1,0,sqrt(df/rchisq(1,df)))
  }
  return(x)
}

dfs <- 5
myt <- myrt(150000,dfs)

xs <- -seq(-max(abs(myt)),max(abs(myt)),length=1000)
ys <- dt(xs,dfs)

hist(myt,col="beige",freq=F,ylim=c(0,0.45))
lines(xs,ys,col="black",lwd=2)

hist(rt(150000,dfs),col="beige",freq=F,ylim=c(0,0.45))
lines(xs,ys,col="black",lwd=2)

## generate NBin as mixture
# The negative binomial distribution is a mixture of Poisson(Λ) distributions, where Λ has a gamma distribu-
# tion. Specifically, if (X|Λ = λ) ∼ Poisson(λ) and Λ ∼ Gamma(r, β), then X
# has the negative binomial distribution with parameters r and p = β/(1 + β)

#generate a Poisson-Gamma mixture
n <- 1000
r <- 4
beta <- 3
lambda <- rgamma(n, r, beta) #lambda is random
#now supply the sample of lambda’s as the Poisson mean
x <- rpois(n, lambda)
#the mixture
#compare with negative binomial
mix <- tabulate(x+1) / n
negbin <- round(dnbinom(0:max(x), r, beta/(1+beta)), 3)
se <- sqrt(negbin * (1 - negbin) / n)

round(rbind(mix,negbin, se), 3)
##########################################################################
## Mixture of Normals

ss <- 50000
x <- numeric(ss)
p1 <- 0.75;
mu1 <- 0; var1 <- 1;
mu2 <- 0; var2 <- 10;
for (i in 1:ss){
  u <- runif(1)
  if (u < p1){
    x[i] <- rnorm(1,mu1,sqrt(var1))
    }else{
    x[i] <- rnorm(1,mu2,sqrt(var2))      
  }
}

mix2Norm <- function(x,p,mu1,sigma1, mu2,sigma2){
  y <- p*dnorm(x,mu1,sqrt(sigma1)) + (1-p)*dnorm(x,mu2,sqrt(sigma2))
  return(y)
}
xs <- seq(-10,10,length=1000)

hist(x,freq=F,breaks=100,col="pink",ylim=c(0,0.32),border = "pink")
lines(xs,mix2Norm(xs,p1,mu1,var1, mu2,var2),lwd=2)
lines(xs, dnorm(xs,mean(x),sd(x)),col="blue",lwd=2)

h <- hist(x,freq=F,breaks=100,col="pink",ylim=c(0,0.32),border = "pink")
plot(h$mids, log10(h$density), pch=19, col="pink")
lines(xs, log10(mix2Norm(xs,p1,mu1,var1, mu2,var2)),lwd=2)
lines(xs, log10(dnorm(xs,0,sd(x))),col="blue",lwd=2)

##########################################################################


mix2Norm <- function(x,p,sigma1,sigma2){
  y <- p*dnorm(x,0,sqrt(sigma1)) + (1-p)*dnorm(x,0,sqrt(sigma2))
  return(y)
}
xs <- seq(-5,5,length=1000)
ys <- mix2Norm(xs,0.75,1,10)

plot(xs,ys,type="l")
lines(xs, dnorm(xs,0,sqrt(1)),col="red")
lines(xs, dnorm(xs,0,sqrt(10)),col="blue")

##########################################################################
# difference between sum and mixture

n <- 1000
x1 <- rgamma(n, 2, 2)
x2 <- rgamma(n, 2, 4)
s <- x1 + x2
u <- runif(n)
k <- as.integer(u > 0.5)
x <- k * x1 + (1-k) * x2
par(mfcol=c(1,2))
hist(s, prob=TRUE)
hist(x, prob=TRUE)
par(mfcol=c(1,1))

## mixture of 5 gammas
n <- 5000
k <- sample(1:5, size=n, replace=TRUE, prob=(1:5)/15)
rate <- 1/k
x <- rgamma(n, shape=3, rate=rate)
  
#plot the density of the mixture
#with the densities of the components
plot(density(x), xlim=c(0,40), ylim=c(0,.3),
     lwd=3, xlab="x", main="")
for (i in 1:5)
  lines(density(rgamma(n, 3, 1/i)))
##########################################################################

## CLT illustration
## uniform
nsamples <- 1000
ss <- 1000
mymeans <- numeric(nsamples)

for (i in 1:nsamples){
  mymeans[i] <- mean(rgamma(ss,shape=7.5,rate=1))
}

xs <- seq(6,8.6,length=1000)
ys <- dnorm(xs,7.5,sqrt(1/ss)*sqrt(7.5))
hist(mymeans,freq=F,col="beige")
lines(xs,ys,col="purple",lwd=2)

qqnorm(mymeans)
qqline(mymeans, col="red")

## gamma
nsamples <- 1000
ss <- 1000
mymeans <- numeric(nsamples)

xs <- seq(7,8,length=1000)
ys <- dnorm(xs,7.5,sqrt(1/ss)*sqrt(7.5))
hist(mymeans,freq=F,col="beige")
lines(xs,ys,col="purple",lwd=2)

#####################################################################
samplepoisson<-function(lambda=1, t=1, SS=100){
  sample<-NULL
  for(i in 1:SS){
    Ti<-0
    x<-0
    repeat{
      Ti<-Ti+(-1/lambda)*log(runif(1))
      if(Ti<t)
        x<-x+1
      else{
        sample<-append(sample, x)
        break
      }
    }
  }
  return(sample)
}

getsampledistr<-function(sample){
  D<-NULL;P<-NULL;L<-sample
  while(length(L)!=0){D<-append(D, L[1]); L<-L[L!=L[1]]}
  for(i in 1:length(D)){
    x<-D[i];counter<-0
    for(j in 1:length(sample)) if(x==sample[j]) counter<-counter+1
    P<-append(P, counter/length(sample))
  }
  print(D);print(P)
  plot(D, P, type="h", lwd=2, col="red", ylim=c(0,0.40), xlim=c(0,10))
  points(D, P, pch=16, cex=1, col="black")
}


par(mfrow = c(1,2))
getsampledistr(samplepoisson(lambda=2, SS=10000))
getsampledistr(rpois(10000, lambda=2))

PoissonProcTrajectory<-function(lambda=1, t=10, partition=5000){
  dt<-t/partition
  x<-samplepoisson(lambda=lambda, t=dt, SS=partition)
  path<-c(0)
  sum<-0
  for(i in 1:length(x)){
    sum<-sum+x[i]
    path<-append(path, sum)
  }
  plot(seq(from=0, to=t, by=dt), path, type='l')
}

par(mfrow = c(2,2))
PoissonProcTrajectory()
PoissonProcTrajectory()
PoissonProcTrajectory()
PoissonProcTrajectory()

##################################################################

WienerProcTrajectory<-function(t=10, partition=10){
  dt <- t/partition
  x <- dt^0.5*rnorm(partition)
  path<-c(0)
  sum <- 0
  for(i in 1:length(x)){
    sum<-sum+x[i]
    path <- append(path, sum)
  }
  plot(seq(from=0, to=t, by=dt), path, type='l', ylab="Weiner path", xlab="Time")
}

WienerProcTrajectory(t=5, partition=10000)

par(mfrow = c(2,2))
WienerProcTrajectory(t=1, partition=20000)
WienerProcTrajectory(t=1, partition=20000)
WienerProcTrajectory(t=1, partition=20000)
WienerProcTrajectory(t=1, partition=20000)
par(mfrow = c(1,1))
