################################################################################################
rm(list=ls(all=T))
par(mar=c(3.5,3.5,1.5,1.5),mgp=c(2.4,0.8,0)) 
################################################################################################

# Antithetic Variables 
MC.Phi <- function(x, R = 10000, antithetic = TRUE) {
  u <- runif(R/2)
  if (!antithetic) v <- runif(R/2) else
    v <- 1 - u
  u <- c(u, v)
  cdf <- numeric(length(x))
  for (i in 1:length(x)) {
    g <- x[i] * exp(-(u * x[i])^2 / 2)
    cdf[i] <- mean(g) / sqrt(2 * pi) + 0.5
  }
  cdf
}

x <- seq(.1, 2.5, length=5)
Phi <- pnorm(x)
set.seed(123)
MC1 <- MC.Phi(x, anti = FALSE)
set.seed(123)
MC2 <- MC.Phi(x)
print(round(rbind(x, MC1, MC2, Phi), 5))

m <- 5000
MC1 <- MC2 <- numeric(m)
x <- 1.95
for (i in 1:m) {
  MC1[i] <- MC.Phi(x, R = 1000, anti = FALSE)
  MC2[i] <- MC.Phi(x, R = 1000)
}
print(sd(MC1))
print(sd(MC2))
print((var(MC2) - var(MC1))/var(MC1))
# The antithetic variable approach achieved approximately 99.5% reduction in
# variance at x = 1.95.

####################################################################################

## control variates

# f <- function(u)
#   exp(-0.5)/(1+u^2)
g <- function(u)
  exp(-u)/(1+u^2)

f <- function(u)
  exp(-0.5)/(1+u^2)

set.seed(510) 
u <- runif(10000)
B <- f(u)
A <- g(u)

xs <- seq(0,1,length=1000)
fxs <- f(xs)
gxs <- g(xs)

plot(xs,gxs,type="l",lwd=2,ylim=c(0,1))
lines(xs,fxs,col="red",lwd=2)

cor(A, B)
0.9740585
a <- cov(A,B) / var(B)
a

m <- 100000
u <- runif(m)
T1 <- g(u)
T2 <- T1 - a * (f(u) - exp(-.5)*pi/4)
c(mean(T1), mean(T2))
c(var(T1), var(T2))
(var(T2) - var(T1)) / var(T1)

### same example with IS
m <- 10000
theta.hat <- se <- numeric(5)
g <- function(x) {
  exp(-x - log(1+x^2)) * (x > 0) * (x < 1)
}
x <- runif(m)
#using f0
fg <- g(x)
theta.hat[1] <- mean(fg)
se[1] <- sd(fg)
x <- rexp(m, 1)
#using f1
fg <- g(x) / exp(-x)
theta.hat[2] <- mean(fg)
se[2] <- sd(fg)
x <- rcauchy(m)
#using f2
i <- c(which(x > 1), which(x < 0))
x[i] <- 2 #to catch overflow errors in g(x)
fg <- g(x) / dcauchy(x)
theta.hat[3] <- mean(fg)
se[3] <- sd(fg)
u <- runif(m)
#f3, inverse transform method
x <- - log(1 - u * (1 - exp(-1)))
fg <- g(x) / (exp(-x) / (1 - exp(-1)))
theta.hat[4] <- mean(fg)
se[4] <- sd(fg)
u <- runif(m)
#f4, inverse transform method
x <- tan(pi * u / 4)
fg <- g(x) / (4 / ((1 + x^2) * pi))
theta.hat[5] <- mean(fg)
se[5] <- sd(fg)

x <- seq(0, 1, .01)
w <- 2
f1 <- exp(-x)
f2 <- (1 / pi) / (1 + x^2)
f3 <- exp(-x) / (1 - exp(-1))
f4 <- 4 / ((1 + x^2) * pi)
g <- exp(-x) / (1 + x^2)
#figure (a)
par(mfrow=c(1,2))
plot(x, g, type = "l", main = "", ylab = "",
     ylim = c(0,2), lwd = w,col="black")
lines(x, g/g, lty = 2, lwd = w,col="red")
lines(x, f1, lty = 3, lwd = w,col="blue")
lines(x, f2, lty = 4, lwd = w,col="green")
lines(x, f3, lty = 5, lwd = w,col="purple")
lines(x, f4, lty = 6, lwd = w,col="orange")
legend("topright", legend = c("g", 0:4),
       lty = 1:6, lwd = w, inset = 0.02, col=c("black","red","blue","green","purple","orange"))
#figure (b)
plot(x, g, type = "l", main = "", ylab = "",
     ylim = c(0,3.2), lwd = w, lty = 2,col="black")
lines(x, g/f1, lty = 3, lwd = w,col="blue")
lines(x, g/f2, lty = 4, lwd = w,col="green")
lines(x, g/f3, lty = 5, lwd = w,col="purple")
lines(x, g/f4, lty = 6, lwd = w,col="orange")
legend("topright", legend = c(0:4),
       lty = 2:6, lwd = w, inset = 0.02, col=c("black","blue","green","purple","orange"))
par(mfrow=c(1,1))

rbind(theta.hat, se)

###########################################################################################

# conditioning variance reduction

estimate_pi <- function(seed = 28, iterations = 1000){
  # set seed for reproducibility
  set.seed(seed)
  
  # generate the (x, y) points
  x <- runif(n = iterations, min = 0, max = 1)
  y <- runif(n = iterations, min = 0, max = 1)
  
  # calculate 
  sum_sq_xy <- sqrt(x^2 + y^2) 
  
  # see how many points are within circle
  index_within_circle <- which(sum_sq_xy <= 1)
  points_within_circle = length(index_within_circle)
  
  # estimate pi
  pi_est <- 4 * points_within_circle / iterations
  return(pi_est)
}

# store number of poiunts we want to use in a vector
no_of_iterations <- c(10, 100, 1000, 10000, 100000, 1000000)

# use sapply to run our function for above number of points, store in res
res <- sapply(no_of_iterations, function(n)estimate_pi(iterations = n))

# add names so result is easy to read
names(res) <- no_of_iterations

# show result
res

N <- 5000
U <- cbind(runif(N,0,1), runif(N,0,1))
plot(U[,1], U[,2],xlim=c(-1,1),ylim=c(-1,1), cex=0.5)
V <- 2*U - 1;
points(V[,1], V[,2],col="red",pch=19, cex=0.5)

I <- (apply(V^2,1,sum) < 1) ; # simple MC

sum_sq_xy <- sqrt(V[,1]^2 + V[,2]^2) 
index_within_circle <- which(sum_sq_xy <= 1)

points(V[index_within_circle,1], V[index_within_circle,2], col="blue",pch=17, cex=0.5)
c(4*mean(I), var(I), 2*sd(I)/sqrt(N))
#

IV = sqrt(1-V[,1]^2); # conditioned MC
c(4*mean(IV), var(IV), 2*sd(IV)/sqrt(N))

100*(var(IV)-var(I))/var(I)

###########################################################################################

1 - pnorm(3)
1-pnorm(3,4,1)
1-pnorm(3,4,2)
1-pnorm(3,3.5,0.5,1)

xs <- seq(-3,20,length.out=1000)
ys1 <- dnorm(xs, 0, 1)
ys2 <- dnorm(xs, 4, 1)
ys3 <- dnorm(xs, 4, 2)
ys4 <- dnorm(xs, 3.5, 0.5)

plot(xs,ys1,lwd=2,col="darkred",type="l",xlim=c(3,10))
lines(xs,ys2,col="navyblue",lwd=2)
lines(xs,ys3,col="magenta",lwd=2)
lines(xs,ys4,col="cyan",lwd=2)
lines(seq(3,25,length.out=1000),rep(0,1000),col="green",lwd=5)
## 

ImportanceSampling <- function(mu=4, sigma=1, SS=1000){
  x <- rnorm(SS, mean=mu, sd=sigma)
  x <- x[x>3.5]
  w <- dnorm(x, mean=0, sd=1)/dnorm(x, mean=mu, sd=sigma)
  return(sum(w)/SS)
}

EstimatorDistribution<-function(SSEstimator=500, mu=4, sigma=1, SSImportance=10000){
  sample <- NULL
  for(i in 1:SSEstimator)
    sample <- append(sample, ImportanceSampling(mu=mu, sigma=sigma, S=SSImportance))
  return(sample)
}

w <- EstimatorDistribution()
p1 <- hist(w, freq=FALSE, breaks=10, xlim=c(0,0.003))

mean(w);var(w)


vanillaMCSampling <- function(SS=1000){# straightforward MC estimator
  x <- rnorm(SS, mean=0, sd=1)
  w <- mean(x>3.5)
  return(w)
}
vanillaEstimatorDistribution<-function(SSEstimator=500, SSMC=10000){
  sample<-NULL
  for(i in 1:SSEstimator)
    sample<-append(sample, vanillaMCSampling(SS=SSMC))
  return(sample)
}

z<-vanillaEstimatorDistribution()
p2 <- hist(z, freq=FALSE, breaks=10, xlim=c(0,0.003))

mean(z);var(z)

plot( p1, col=rgb(0,0,1,1/4), xlim=c(0,0.003),ylab="Density",xlab="")  # first histogram
plot( p2, col=rgb(1,0,0,1/4), xlim=c(0,0.003), add=TRUE,ylab="Density",xlab="")  # second
###########################################################################################

#Example: estimate of \int_{1}^{3} e^{-x^2} dx. (https://faculty.utrgv.edu/tamer.oraby/resources/Set-5.pdf)

## antithetic
n<-10000;CL<-.95
g<-function(x) (3-1)*exp(-1*x^2)
x<-runif(n/2,0,1)
u<-c(x,1-x)
u<-(3-1)*u+1
y<-g(u)
mu3<-mean(y)
mu3
se3<-sqrt(var(g(x)+g(1-x))/(2*n))
CI<-c(mu3-qnorm((1+CL)/2)*se3,mu3+qnorm((1+CL)/2)*se3)
CI

## control variates
n<-10000;CL<-.95
x<-runif(n,1,3)
y<-mean(x)
z<-mean(2*exp(-1*x ^2))
mu4<-(z-(3/2)*(exp(-1)-exp(-9))*(y-2))/(1-6*(y-2))
mu4
(cor(x,2*exp(-1*x ^2))) ^ 2

n<-10000;CL<-.95
thetaC<-replicate(100,{
  x<-runif(n,1,3)
  y<-mean(x)
  z<-mean(2*exp(-1*x ^ 2))
  mu4<-(z-(3/2)*(exp(-9)-exp(-1))*(y-2))/(1-6*(y-2))})
mu4<-mean(thetaC)
mu4
se4<-sd(thetaC)
se4
CI<-c(mu4-qnorm((1+CL)/2)*se4,mu4+qnorm((1+CL)/2)*se4)
CI

################################################################

myfun<-function(x) return(exp(-x)/1 + x^2)

N <- 100000
u1 <- runif(N)
mu1 <- mean(myfun(u1))
u2 <- runif(N/2)
n2<- append(u2,1-u2)
#mu2 <- 0.5 * (mean(myfun(u2)) + mean(myfun(1 - u2)))
var1 <- var(myfun(u1))
var2<- var(myfun(n2))

var1
var2

print((var1 - var2)/var1)


#var2 <- ((N/2-1)*var(myfun(u2)) + (N/2-1)*var(myfun(1-u2))) / (N-2)  ## pooled var
res <- data.frame(Estimate=c(mu1,mu2),
                  Variance=c(var1,var2))
rownames(res) <- c("Classical Estimate", "Antithetic Variates")
print(res)

print((var1 - var2)/var1)

################################################################


# x <- seq(1,100,length=50)
# y1 <- rnorm(50,2*x + 3, 40)
# y2 <- rnorm(50,2*x + 3, 5)
# 
# plot(x,y1, col="red", pch=18)
# points(x,y2, col="darkgreen", pch=18)
# 
# mod1 <- lm(y1 ~ x)
# mod2 <- lm(y2 ~ x)
# 
# summary(mod1)
# summary(mod2)
# 


################################################################

