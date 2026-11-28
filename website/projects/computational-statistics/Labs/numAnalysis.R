rm(list=ls(all=T))
par(mar=c(3.5,3.5,1,4.5),mgp=c(2.4,0.8,0)) 

#################################################################################################

# numerical issues

(.3 - .1)
(.3 - .1) == .2
.2 - (.3 - .1)

x <- 1:4
y <- 2
y == 2
x == y #not necessarily a single logical value
identical(x, y) #always a single logical value
identical(y, 2)

system.time({
  for (i in 1:1000) {
    a <- rep(0, 24)
    a0 <- pi / 6
    a2 <- a0 * a0
    a[1] <- -a0^3 / 6
    for (i in 2:24)
      a[i] <- - a2 * a[i-1] / ((2*i+1)*(2*i))
    a0 + sum(a)}
})

system.time({
  for (i in 1:1000) {
    K <- 2 * (0:24) + 1
    i <- rep(c(1, -1), length=25)
    sum(i * (pi/6)^K / factorial(K))}
})

#############################
# ROOT FINDING
#############################

f <- function(y, a, n) {
  a^2 + y^2 + 2*a*y/(n-1) - (n-2)
}

a <- 0.5
n <- 20
b0 <- 0
b1 <- 5*n
#solve using bisection
it <- 0
eps <- .Machine$double.eps^0.25
r <- seq(b0, b1, length=3)
y <- c(f(r[1], a, n), f(r[2], a, n), f(r[3], a, n))
if (y[1] * y[3] > 0)
  stop("f does not have opposite sign at endpoints")
while(it < 1000 && abs(y[2]) > eps) {
  it <- it + 1
  if (y[1]*y[2] < 0) {
    r[3] <- r[2]
    y[3] <- y[2]
  } else {
    r[1] <- r[2]
    y[1] <- y[2]
  }
  r[2] <- (r[1] + r[3]) / 2
  y[2] <- f(r[2], a=a, n=n)
  print(c(r[1], y[1], y[3]-y[2]))
}

# rizes: y = 4.186841, −4.239473.
c(r[2],y[2],it)

a <- 0.5
n <- 20
out <- uniroot(function(y) {
  a^2 + y^2 + 2*a*y/(n-1) - (n-2) },
  lower = 0, upper = n*5)
unlist(out)

uniroot(function(y) {a^2 + y^2 + 2*a*y/(n-1) - (n-2)},
        interval = c(-n*5, 0))$root


##############################################

fs = function(s) s^3 - 3*s^2 + 4*rho
rho = 0.96
curve(fs(x),0,3); abline(h=0)
options(digits=3)
library("rootSolve")
multiroot(fs, c(1.5,2.5))

model = function(x) c(F1 = 10*x[1]+3*x[2]^2-3,
                      F2 = x[1]^2 -exp(x[2]) -2)
ss = multiroot(model,c(1,1))
ss$root

##############################################
# NUMERICAL DIFFERENTIATION
##############################################

f <- function(x) x^3 * sin(x/3) * log(sqrt(x))
x0 = 1; h = 1e-5

(f(x0+h) - f(x0))/h
(f(x0+h) - f(x0-h))/(2*h)

f <- function(x) x^3 * sin(x/3) * log(sqrt(x))
x0 = 1
err = numeric(16)
for (i in 1:16) {
  h = 10^-i
  err[i] = abs( (f(x0+h)-f(x0-h))/(2*h) - 0.5*sin(1/3) )
}
plot(log10(err), type="o", xlab="-log10(h)")

require(numDeriv)
options(digits=16)
grad(f, 1, method = "simple")
grad(f, 1, method = "Richardson") # accurate, slower
options(digits=3)

f = function(u){
    x = u[1]; y = u[2]; z = u[3]
    return(2*x + 3*y^2 - sin(z))
}
grad(f,c(1,1,0))
hessian(f,c(1,1,0))

G = function(x) c(x[1]^2 + 2*x[2]^2 - 3, cos(pi*x[1]/2) -5*x[2]^3)
jacobian(G, c(2,1))


require(pracma)
f = function(x) x^3 * sin(x/3) * log(sqrt(x))
x = 1:5
fderiv(f,x) # 1st derivative at 5 points
fderiv(f,x,n=2,h=1e-5) # 2nd derivative at 5 points


##############################################
# NUMERICAL INTEGRATION
##############################################

f = function(x) exp(-x) * cos(x)
( q = integrate(f, 0, pi) )
str(q)

integrate(function(y){(cosh(y) - 0.1)^(-9)}, 0, Inf)

f <- function(y, N, r, rho) {
  (cosh(y) - rho * r)^(1 - N)
}
integrate(f, lower=0, upper=Inf,
          rel.tol=.Machine$double.eps^0.25,
          N=10, r=0.5, rho=0.2)

ro <- seq(-.99, .99, .01)
v <- rep(0, length(ro))
for (i in 1:length(ro)) {
  v[i] <- integrate(f, lower=0, upper=Inf,
                    rel.tol=.Machine$double.eps^0.25,
                    N=10, r=0.5, rho=ro[i])$value
}

plot(ro, v, type="l", xlab=expression(rho),
     ylab="Integral Value (n=10, r=0.5)")

library(gaussquad)
f = function(x) x^6
Lq = legendre.quadrature.rules(4)[[4]]
xi = Lq$x; wi = Lq$w
sum(wi * f(xi))

legendre.quadrature(f, Lq, lower = -1, upper = 1)

f = function(x) sin(x+cos(10*exp(x))/3)
curve(f, -1, 1)

nnodes = c(17,29,51,65)
# Set up initial matrix of zeros for nodes and weights
gLresult = matrix(rep(0, 2*length(nnodes)),ncol=2)
for (i in 1:length(nnodes)) {
  cc = gaussLegendre(nnodes[i],-1,1)
  gLresult[i,1] = nnodes[i]
  gLresult[i,2] = sum(cc$w * f(cc$x))
}

gLresult
# Compare with integrate()
integrate(f,-1,1)

require(pracma)
fun = function(x) sin(1/x)
integrate(fun, 0, 1)
integrate(fun, 0, 1, subdivisions=500)
quadgk(fun, 0, 1)

##############################################
# NUMERICAL OPTIMIZATION
##############################################

optimize(function(x) x*(20-2*x)*(16-2*x), c(0,8), maximum=T)

f = function(x) x*sin(4*x)
curve(f,0,3)

optimize(f,c(0,3))

optimize(f,c(1.5,3))
optimize(f,c(1,3),maximum=TRUE)

optimize(function(x) -f(x),c(1,3))


###

x <- seq(2, 15, .001)
y <- log(x + log(x))/(log(1+x))
plot(x, y, type = "l")

f <- function(x)
  log(x + log(x))/log(1+x)
opt <- optimize(f, lower = 3, upper = 12, maximum = TRUE)
opt

abline(v=opt$maximum,col="red",lty=2)
points(opt$maximum,opt$objective,cex=1.5, pch=20,col="red")

#############

x1 = x2 = seq(.1,.9,length=200)
z = outer(x1,x2,FUN=function(x1,x2) 1/x1 + 1/x2 + (1-x2)/(x2*(1-x1)) + 1/((1-x1)*(1-x2)))
persp(x1,x2,z,theta=45,phi=0)

library(RColorBrewer)
rf <- colorRampPalette(rev(brewer.pal(11,'Spectral')))
r <- rf(32)
image(x1,x2,z, col=r)


f = function(x) {
    x1 = x[1]
    x2 = x[2]
return(1/x1 + 1/x2 + (1-x2)/(x2*(1-x1)) + 1/((1-x1)*(1-x2)))
}
optim(c(.5,.5),f)

x1 = x2 = seq(-1.2,1,.01)
z = outer(x1,x2,FUN=function(x1,x2) {100 *(x2 - x1 * x1)^2 + (1 -x1)^2})
persp(x1,x2,z,theta=150)
image(x1,x2,z, col=r)

fr = function(x) { # Rosenbrock Banana function
  x1 = x[1]
  x2 = x[2]
  return(100 * (x2 - x1 * x1)^2 + (1 - x1)^2)
}

optim(c(-1.2,1), fr)

##########################

