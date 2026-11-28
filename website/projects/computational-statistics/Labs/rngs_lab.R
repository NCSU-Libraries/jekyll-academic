rm(list=ls(all=T))
##
library(scatterplot3d) # Fancy 3D plain scatterplots
library(rgl) # Fancy 3D plain scatterplots

#####################################################
## introduction


# demonstrate reproducibility
set.seed(1)
runif(1)
set.seed(2)
runif(1)
set.seed(1)
runif(1)

#toss some coins
sample(0:1, size = 10, replace = TRUE)
#choose some lottery numbers
sample(1:100, size = 6, replace = FALSE)
#permuation of letters a-z
sample(letters)
#sample from a multinomial distribution
x <- sample(1:3, size = 100, replace = TRUE, prob = c(.2, .3, .5))
table(x)
x

#####################################################
# (mixed) LCG function

myrng<-function(xseed=42, SS=40, a=5, b=7, m=200){
  x<-xseed
  v<-NULL
  for(i in 1:SS){
    x<- (a*x+b) %% m
    v<-append(v, x/m)
  }
  return(v)
}

myrng()
myrng(xseed=41)
myrng(xseed=42)

myrng(xseed=41,b=8)

v<-myrng( ); v
hist(v, breaks=20,main="a=5, b=7, m=200", col="black")

#####################################################
# RANDU
v<-myrng(xseed=1, SS=50000, a=2^16+3, b=0, m=2^31);
hist(v, breaks=20,main="RANDU", col="black")
plot3d(v[-c(1,2)],v[-c(1,length(v))],v[-c(length(v)-1,length(v))])

#####################################################
# Nice choice: check variance compared to Uniform

v<-myrng(3, 10000, 7^5-1, 0, 2^32-1)
hist(v, breaks=20,main="a=7^5-1, b=0, m=2^32-1", col="black")
var(v)-1/12

#####################################################
# Use R number generator
v<-runif(10000, min=0, max=1)
hist(v, breaks=20,main=" Mersenne – Twister ", col="black")
var(v)-1/12

#####################################################
# If ( a , b , m ) = ( 2^16 + 3, 0, 2^31 ) then:
# u_{n+2} − 6 u_{n + 1} + 9 u_n = k \in Z.
# Find with simulation the possible values of k

randudecode<-function(v){
  u<-NULL
  for(i in 1:length(v)-2){
    x<-v[i+2]-6*v[i+1]+9*v[i]
    u<-append(u, x)
  }
  return(u)
}

u<-myrng(3, 500, 2^16+3, 0, 2^31)
mysample<-randudecode(u)
counts <- table(mysample)
barplot(counts, main="k Distribution",
        xlab="k")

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
  return(v)
}

u<-myrng(3, 100, 2^16+3, 0, 2^31)
mysample<-randudecode(u)
v<-getsampledistr(mysample)

D<-v[1:(length(v)/2)]
P<-v[(length(v)/2+1):length(v)]

plot(D, P, type="h", lwd=2, col="red", ylim=c(0,0.3),xlim=c(-5.5,9.5))
points(D, P, pch=16, cex=1, col="black")

library("extraDistr")
v<-getsampledistr(rdunif(10000,1,50))
D<-v[1:(length(v)/2)]
P<-v[(length(v)/2+1):length(v)]
plot(D, P, type="h", lwd=2, col="red",ylim=c(0,0.2))
points(D, P, pch=16, cex=1, col="black")

#####################################################

## chi-square test (good rng)
ss <- 1000
u <- runif(ss)
nbreaks <- 10
ucateg <- cut(u, breaks=seq(0,1,length=nbreaks+1))
ucounts <- table(ucateg)
barplot(ucounts, main="sample Distribution", xlab="u")
ucountsdf <- data.frame(table(ucateg))

chi2_statistic <- sum((ucountsdf$Freq - ss/nbreaks)^2/(ss/nbreaks) )

chi2_statistic
qchisq(0.95,nbreaks-1) # CR: statistic > crit. value
1 - pchisq(chi2_statistic,nbreaks-1) # p-value

hist(rchisq(10000,nbreaks-1))
xs <- seq(0,35,length=1000)
plot(xs,dchisq(xs,nbreaks-1),type="l",lwd=2,xlab="x",ylab="density")
abline(v=chi2_statistic,col="red",lwd=2)
abline(v=qchisq(0.95,nbreaks-1),col="green",lwd=2)

chisq.test(ucounts)

## chi-square test (RANDU)
ss <- 1000
u <- myrng(3, ss, 2^16+3, 0, 2^31)
nbreaks <- 20
ucateg <- cut(u, breaks=seq(0,1,length=nbreaks+1))
ucounts <- table(ucateg)

chisq.test(ucounts)

## chi-square test (small period)
ss <- 1000
u <- myrng(xseed = 41, SS=ss)
nbreaks <- 20
ucateg <- cut(u, breaks=seq(0,1,length=nbreaks+1))
ucounts <- table(ucateg)

chisq.test(ucounts)

#####################################################################

