library("data.table")
library("plot3D")
library("graphics")
library("ggplot2")
library("gridExtra")
library("RColorBrewer")
library("colorRamps")
library("diptest")
library("pracma")
##
library("rgl")
library("knitr")
library("rglwidget")
# library("matrixStats")
##
library("dplyr")
library("readxl")
##
library("utils")
library("zoo")
##
library("tidyverse")
library("nleqslv")
##
library("rstan")
library("gdata")
library("bayesplot")
##
rm(list=ls(all=T))

#############################################################################

setwd("/home/kkaloudis/Documents/Mathematics/PostDoc UofA/MSc Comp. Stats/Labs/STAN")
## https://ourcodingclub.github.io/tutorials/stan-intro/#data  
# Adding stringsAsFactors = F means that numeric variables won't be read in as factors/categorical variables
seaice <- read.csv("seaice.csv", stringsAsFactors = F)
##
# Change in sea ice extent in the Northern Hemisphere over time.
par(mfrow=c(1,1),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
plot(extent_north ~ year, pch = 20, data = seaice)
##
#Now, let’s run a general linear model using lm().
lm1 <- lm(extent_north ~ year, data = seaice)
summary(lm1)
#We can add that model fit to our plot:
abline(lm1, col = 2, lty = 2, lw = 3)
#####
#  We don’t need our model to estimate what sea ice was like in the year 500, or 600, just over the duration of our dataset. So we set up our year data to index from 1 to 30 years.
x <- I(seaice$year - 1978)
y <- seaice$extent_north
N <- length(seaice$year)
#We can re-run that linear model with our new data.
lm1 <- lm(y ~ x)
summary(lm1)
# We can also extract some of the key summary statistics from our simple model, so that we can compare them with the outputs of the Stan models later.
lm_alpha <- summary(lm1)$coeff[1]  # the intercept
lm_beta <- summary(lm1)$coeff[2]  # the slope
lm_sigma <- sigma(lm1)  # the residual error

############################################
#Now let’s turn that into a dataframe for inputting into a Stan model. Data passed to Stan needs to be a list of named objects. The names given here need to match the variable names used in the models (see the model code below).
stan_data <- list(N = N, x = x, y = y)
###########################################
# First, we should check our Stan model to make sure we wrote a file.
stanc("stan1.stan")
# Now let’s save that file path.
stan_model1 <- "stan1.stan"
# Here we are implicitly using uniform(-infinity, +infinity) priors for our parameters. These are also known as “flat” priors. 
fit <- stan(file = stan_model1, data = stan_data, warmup = 500, iter = 1000, chains = 4, cores = 2, thin = 1)
fit
##
posterior <- extract(fit)
str(posterior)
par(mfrow=c(1,3),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
hist(posterior$alpha,col = "wheat")
hist(posterior$beta,col = "wheat")
hist(posterior$sigma,col = "wheat")
# extract() puts the posterior estimates for each parameter into a list.
# Let’s compare to our previous estimate with “lm”:
par(mfrow=c(1,1),mar=c(3.5,3.5,1,1),mgp=c(2.4,0.8,0)) 
plot(y ~ x, pch = 20)
abline(lm1, col = 2, lty = 2, lw = 3)
abline( mean(posterior$alpha), mean(posterior$beta), col = 6, lw = 2)
#######
plot(y ~ x, pch = 20)
for (i in 1:500) {
  abline(posterior$alpha[i], posterior$beta[i], col = "gray", lty = 1)
}
abline(mean(posterior$alpha), mean(posterior$beta), col = 6, lw = 2)
#######
par(mfrow = c(1,3))
plot(density(posterior$alpha), main = "Alpha")
abline(v = lm_alpha, col = 4, lty = 2)
plot(density(posterior$beta), main = "Beta")
abline(v = lm_beta, col = 4, lty = 2)
plot(density(posterior$sigma), main = "Sigma")
abline(v = lm_sigma, col = 4, lty = 2)
##
traceplot(fit)
##
stan_dens(fit)
##
stan_hist(fit)
##
plot(fit, show_density = FALSE, ci_level = 0.5, outer_level = 0.95, fill_color = "salmon")
##
fit3 <- stan(stan_model1, data = stan_data, iter = 1000, chains = 4, cores = 2, thin = 1)
y_rep <- as.matrix(fit3, pars = "y_rep")
dim(y_rep)
#
# We can use the bayesplot package to make some prettier looking plots. This package is a wrapper for many common ggplot2 plots, and has a lot of built-in functions to work with posterior predictions.
# For details, you can check out the bayesplot vignettes.
# Comparing density of y with densities of y over 200 posterior draws.
ppc_dens_overlay(y, y_rep[1:300, ])
ppc_stat(y = y, yrep = y_rep, stat = "mean")

################################################################
# https://ourcodingclub.github.io/tutorials/stan-2/index.html
################################################################

