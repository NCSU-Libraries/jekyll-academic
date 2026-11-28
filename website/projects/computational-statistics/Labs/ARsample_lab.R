############################################################################################################
rm(list=ls(all=T))
par(mar=c(3.5,3.5,1.5,1.5),mgp=c(2.4,0.8,0)) 
#################################################################################################
## finite support

nsample <- 100;
x <- c();
y <- c();
abeta <- 2.7; bbeta <- 6.3;
xs <- seq(1e-06,1,length=1000);
ys <- dbeta(xs,abeta,bbeta);
plot(xs,ys)
m <- max(ys)

acc_sample <- c();
rej_sample <- c();
scount <- 0;

start_time <- Sys.time()
while (scount < nsample){
  u <- runif(1);
  v <- runif(1,0,m);
  if (v < dbeta(u,abeta,bbeta)){
    acc_sample <- rbind(acc_sample, c(u,v))
    scount <- scount + 1;
  }else{
    rej_sample <- rbind(rej_sample, c(u,v))
  }
}
end_time <- Sys.time()
end_time - start_time


# acc_sample <- c();
# rej_sample <- c();
# scount <- 0;
# start_time <- Sys.time()
# while (scount < nsample){
#   u <- runif(1);
#   v <- runif(1,0,m);
#   if (v < dbeta(u,abeta,bbeta)){
#     acc_sample <- rbind(acc_sample, c(u,v))
#     scount <- scount + 1;
#   }
# }
# end_time <- Sys.time()
# end_time - start_time
# 
# scount <- 0;
# start_time <- Sys.time()
# mysample <- numeric(nsample)
# while (scount < nsample){
#   u <- runif(1);
#   v <- runif(1,0,m);
#   if (v < dbeta(u,abeta,bbeta)){
#     scount <- scount + 1;
#     mysample[scount] <-  u
#   }
# }
# end_time <- Sys.time()
# end_time - start_time

# hist(mysample, breaks=50, col="gray",freq = F)
# curve(dbeta(x,abeta,bbeta), from = 1e-06, to = 3,col="red",add=T)
# lines(xs,dbeta(xs,abeta,bbeta),col="red",lwd=2)

#compare empirical and theoretical percentiles
p <- seq(.1, .9, .1)
Qhat <- quantile(acc_sample[,1], p) #quantiles of sample
Q <- qbeta(p, abeta,bbeta) #theoretical quantiles

round(rbind(Qhat, Q), 3) # repeat with increased sample size

sum((Qhat-Q)^2)
# [1] 0.0002315281 N = 1000
# [1] 2.83545e-05 N = 10000


hist(acc_sample[,1], breaks=50, col="gray",freq = F)
# curve(dbeta(x,abeta,bbeta), from = 1e-06, to = 3,col="red",add=T)
lines(xs,dbeta(xs,abeta,bbeta),col="red",lwd=2)

h <- hist(acc_sample[,1], breaks=50, col="gray",freq = F)

plot(h$mids, h$density, pch=19, col="gray")
lines(xs,dbeta(xs,abeta,bbeta),col="red",lwd=2)

par(mfrow=c(1,1),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
plot(acc_sample[,1],acc_sample[,2],pch="o",cex=0.2,col="green",xlab="x",ylab="Density",main="Accept-Reject Be(2.7,6.3) sampling")
points(rej_sample[,1],rej_sample[,2],pch="o",cex=0.2,col="red")
lines(xs,dbeta(xs,abeta,bbeta),col="black",lwd=2)
legend("topright",legend=c("Accepted", "Rejected","True density"),col=c("green", "red", "black"), lty=c(NA,NA,1), lwd=c(NA,NA,2), pch=c("o","o",NA))

# acceptance probability
nsample/(length(rej_sample[,1])+nsample)
1/m

###############################################
###############################################
## infinite support

xs <- seq(-4,4,length=1000);
myf <- function(x){
 y <- exp(-x^2/2)*(sin(6*x)^2+3*sin(4*x)^2*cos(x)^2+1)
  return(y) 
}
nc <- integrate(myf, -Inf, Inf)$value

plot(xs,5*exp(-xs^2/2))
lines(xs,myf(xs))

M <- 1.5*max(myf(xs)/dnorm(xs,0,1))

acc_sample <- c();
rej_sample <- c();
scount <- 0;
nsample <- 15000;

while (scount < nsample){
  y <- rnorm(1,0,1);
  v <- runif(1,0,M*dnorm(y,0,1));
  if (v < myf(y)){
    acc_sample <- rbind(acc_sample, c(y,v))
    scount <- scount + 1;
  }else{
    rej_sample <- rbind(rej_sample, c(y,v))
  }
}

par(mfrow=c(1,1),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
plot(acc_sample[,1],acc_sample[,2],pch="o",cex=0.2,col="green",xlab="x",ylab="Density",ylim=c(0,9),xlim=c(-4,4))
points(rej_sample[,1],rej_sample[,2],pch="o",cex=0.2,col="yellow")
lines(xs,myf(xs),col="black",lwd=2)
legend("topright",legend=c("Accepted", "Rejected","True density"),col=c("green", "red", "black"), lty=c(NA,NA,1), lwd=c(NA,NA,2), pch=c("o","o",NA))

length(acc_sample[,1]) / (length(acc_sample[,1]) + length(rej_sample[,1]))

###############################################

## unifying sampling schemes
mydensity<-function(x) return(60*x^3*(1-x)^2)

mydensity<-function(x) return(x^4*sin(x))

xs <- seq(0,1,length=1000)
xs[which.max(mydensity(xs))]
mydensity(xs[which.max(mydensity(xs))])

plot(xs,mydensity(xs),type="o",cex=0.3)
abline(v=xs[which.max(mydensity(xs))],col="red", lwd=2)
points(xs[which.max(mydensity(xs))], mydensity(xs[which.max(mydensity(xs))]),pch=13, col="green", cex=1.3)

sampledensity<-function(SS=100){
  thesample<-NULL
  for(i in 1:SS){
    repeat{
      y<-runif(1)
      u<-runif(1)
      if(u<=mydensity(y)/mydensity(xs[which.max(mydensity(xs))])){break}
    }
    thesample<-append(thesample, y)
  }
  return(thesample)
}

w<-sampledensity(SS=10000)
hist(w, freq=FALSE, breaks=50,col="skyblue3",border="skyblue3")
curve(mydensity(x), add=TRUE, xlim=c(0, 1), col="firebrick",lwd=3)


##########################################################
