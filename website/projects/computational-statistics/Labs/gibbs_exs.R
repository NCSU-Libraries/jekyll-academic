rm(list=ls(all=T))
par(mar=c(3.5,3.5,1,4.5),mgp=c(2.4,0.8,0)) 

#################################################################################################
#################################################################################################

## Gibbs (sample bivariate Normal)

#initialize constants and parameters
N <- 5000
#length of chain
burn <- 1000
#burn-in length
X <- matrix(0, N, 2)
#the chain, a bivariate sample
rho <- -.75
#correlation
mu1 <- 0
mu2 <- 2
sigma1 <- 1
sigma2 <- .5
s1 <- sqrt(1-rho^2)*sigma1
s2 <- sqrt(1-rho^2)*sigma2
###### generate the chain #####
X[1, ] <- c(mu1, mu2) #initialize
for (i in 2:N) {
  x2 <- X[i-1, 2]
  m1 <- mu1 + rho * (x2 - mu2) * sigma1/sigma2
  X[i, 1] <- rnorm(1, m1,s1)
  x1 <- X[i, 1]
  m2 <- mu2 + rho * (x1 - mu1) * sigma2/sigma1
  X[i, 2] <- rnorm(1, m2,s2)
}
b <- burn + 1
x <- X[b:N, ]

# compare sample statistics to parameters
colMeans(x)
cov(x)
cor(x)
plot(x, main="", cex=.5, xlab=bquote(X[1]),
     ylab=bquote(X[2]), ylim=range(x[,2]))




#################################################################################################

## Nuclear plant failures example
y <- c(5, 1, 5, 14, 3, 19, 1, 1, 4, 22)
t <- c(94, 16, 63, 126, 5, 31, 1, 1, 2, 10)
rbind(y, t)

beta.cur <- 1
#Draw λ (1) from its full conditional (we’re drawing all the λs as block because they all only depend on β and 
#not each other).
lambda.update <- function(alpha, beta, y, t) {
    rgamma(length(y), y + alpha, t + beta)
}
# Draw β (1) from its full conditional, using λ (1) .
beta.update <- function(alpha, gamma, delta, lambda, y) {
    rgamma(1, length(y) * alpha + gamma, delta + sum(lambda))
}

gibbs <- function(n.sims, beta.start, alpha, gamma, delta, y, t, burnin = 0, thin = 1) {
    beta.draws <- c()
    lambda.draws <- matrix(NA, nrow = floor((n.sims-burnin)/thin), ncol = length(y))
    beta.cur <- beta.start
    for (i in 1:n.sims) {
        lambda.cur <- lambda.update(alpha = alpha, beta = beta.cur,y = y, t = t)
        beta.cur <- beta.update(alpha = alpha, gamma = gamma,delta = delta, lambda = lambda.cur, y = y)
        if (i > burnin & (i - burnin)%%thin == 0) {
          lambda.draws[(i - burnin)/thin, ] <- lambda.cur
          beta.draws[(i - burnin)/thin] <- beta.cur
        }
    }
  return(list(lambda.draws = lambda.draws, beta.draws = beta.draws))
}

posterior <- gibbs(n.sims = 45000, beta.start = 1, alpha = 1.8,
                  gamma = 0.01, delta = 1, y = y, t = t, burnin = 5000, thin = 3)
colMeans(posterior$lambda.draws)
mean(posterior$beta.draws)
apply(posterior$lambda.draws, 2, sd)
sd(posterior$beta.draws)

jj <- 5
par(mfrow=c(2,2))
hist(posterior$lambda.draws[,jj],breaks=50,col="goldenrod",xlab="lambda",main="lambda posterior",border="goldenrod")
plot(cumsum(posterior$lambda.draws[,jj])/seq(1,length(posterior$lambda.draws[,jj])),lwd=2,ylab="lambda RAV",type="l",col="goldenrod")
hist(posterior$beta.draws,breaks=50,col="purple",xlab="lambda",main="beta posterior",border = "purple")
plot(cumsum(posterior$beta.draws)/seq(1,length(posterior$beta.draws)),lwd=2,ylab="beta RAV",type="l",col="purple")
par(mfrow=c(1,1))

par(mfrow=c(2,2))
for (j in 1:10){
  plot(cumsum(posterior$lambda.draws[,jj])/seq(1,length(posterior$lambda.draws[,jj])),lwd=2,ylab="lambda RAV",type="l",col="goldenrod")
  # hist(posterior$lambda.draws[,jj],breaks=50,col="goldenrod",xlab="lambda",main="lambda posterior",border="goldenrod")
}
par(mfrow=c(1,1))

#################################################################################################
#################################################################################################







