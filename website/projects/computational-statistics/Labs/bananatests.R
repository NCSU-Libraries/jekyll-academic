rm(list=ls(all=T))
par(mar=c(3.5,3.5,1,4.5),mgp=c(2.4,0.8,0)) 

#################################################################################################

library("MASS")

## RW-MH (symmetric proposal)
# sample from target density f with the proposal N(theta[t-1,], prop.sigmas)

ftarget <- function(x,thetas){
  y = -0.5*(thetas[1]*x[1]^2*x[2]^2+x[1]^2+x[2]^2-2*thetas[2]*x[1]*x[2]-2*thetas[3]*x[1]-2*thetas[4]*x[2])
  return(y)
}

rw_mh = function(nsims, prop.sigmas, ftarget,thetas){
  #starting value theta_0 = start
  #run for n iterations
  #set up vector theta[] for the samples
  x <- matrix(rep(1,2*nsims),ncol = 2)
  x[1,]=rep(0.1,2)
  rs <- numeric(nsims)
  #count the number of accepted proposals
  accept=0
  #Main loop
  for (t in 2:nsims) {
    #pick a candidate value theta* from N(theta[t-1,], prop.sigmas)
    x.star = mvrnorm(1, x[t-1,], Sigma=diag(prop.sigmas))
    #generate a random number between 0 and 1:
    u = runif(1)
    # calculate acceptance probability using log-density:
    r = ftarget(x.star,thetas) - ftarget(x[t-1,],thetas)
    # print(r)
    a=min(r,1)
    # if u<a we accept the proposal; otherwise we reject
    if (log(u)<a) {
      #accept
      accept=accept+1
      x[t,] = x.star
    }
    else {
      #reject
      x[t,] = x[t-1,]
    }
    rs[t] <- r
    # end loop
  }
  return(list("sample"=x,"acc_ratio"=accept/nsims,"acprobs"=rs))
}  
#######################

## simulate bivariate data from the "Banana" distribution (Meng and Barnard)
banana=function(A,B,C1,C2,N,keep=10,init=10)
{
  R=init*keep+N*keep
  x1=x2=0
  bimat=matrix(double(2*N),ncol=2)
  for (r in 1:R) {
    x1=rnorm(1,mean=(B*x2+C1)/(A*(x2^2)+1),sd=sqrt(1/(A*(x2^2)+1)))
    x2=rnorm(1,mean=(B*x1+C2)/(A*(x1^2)+1),sd=sqrt(1/(A*(x1^2)+1)))
    if (r>init*keep && r%%keep==0) {
      mkeep=r/keep; bimat[mkeep-init,]=c(x1,x2)
    }
  }
  
  return(bimat)
}

#####
set.seed(12345)
thetas <- c(1,0,4,4);
data <- banana(A=thetas[1],B=thetas[2],C1=thetas[3],C2=thetas[4],2000)

dim(data)
plot(data)

prop.sigmas <- rep(1,2)
mhsample <- rw_mh(20000, prop.sigmas, ftarget,thetas)
mhsample$acc_ratio

ths <- mhsample$sample
par(mfrow=c(1,2))
plot(ths[,1],type="l")
plot(ths[,2],type="l")
par(mfrow=c(1,1))

plot(mhsample$acprobs)
plot(ths)
acf(ths)

# Color housekeeping
library(RColorBrewer)
rf <- colorRampPalette(rev(brewer.pal(5)))
rf <- colorRampPalette(brewer.pal(7,"Blues"))
r <- rf(32)
# Default call 
k <- kde2d(ths[,1], ths[,2],n=100)
image(k, col=r)

f <- function(x,thetas){
  y = exp(-0.5*(thetas[1]*x[1]^2*x[2]^2+x[1]^2+x[2]^2-2*thetas[2]*x[1]*x[2]-2*thetas[3]*x[1]-2*thetas[4]*x[2]))
  return(y)
}
xval <- seq(-1,6,length=200); yval <- seq(-1,6,length=200)
zvals <- matrix(rep(1,length(xval)*length(yval)), nrow =  length(xval))
for (i in 1:length(xval)){
  for (j in 1:length(yval)){
    zvals[i,j] <- f(c(xval[i],yval[j]),thetas)
  }
}
contour(xval,yval,zvals,add=T)


