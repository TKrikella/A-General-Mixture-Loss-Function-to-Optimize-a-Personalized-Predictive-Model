library(fastDummies) 
library(MASS)
library(cvTools) 
library(dplyr) 
library(glmnet) 
library(Rcpp)
library(PRROC)
library(ROCR)
library(rms) 
library(mgcv) 
library(parallel)

###########
#don't allow the user to choose how many predictors to use or the mean/sd, these numbers are fixed
p.binary1 <- 7        # Bernoulli with probability = 0.3
p.binary2 <- 9       # Bernoulli with probability = 0.5
p.binary3 <- 4        # Bernoulli with probability = 0.7 
p.continuous1 <- 8 
p.continuous2 <- 5
p.continuous3 <- 7 
p = p.binary1 + p.binary2 + p.binary3 + p.continuous1 + p.continuous2 + p.continuous3 
mean11 <- rep(30, p.continuous1) 
sd11 <- rep(4, p.continuous1)  
mean21 <- rep(5, p.continuous2) 
sd21 <- rep(1, p.continuous2) 
mean31 <- rep(89, p.continuous3) 
sd31 <- rep(29, p.continuous3)  
mean12 <- rep(20, p.continuous1) 
sd12 <- rep(8, p.continuous1)  
mean22 <- rep(15, p.continuous2) 
sd22 <- rep(8, p.continuous2) 
mean32 <- rep(50, p.continuous3) 
sd32 <- rep(9, p.continuous3)
corr = 0.3
n1=5000
n2=5000
n = n1+n2               # sample size
seed_vec <- c(819, 116, 15, 16, 17, 3, 30, 822, 710, 5)
K = 10 
M.vec = seq(1000, 9000, by = 500)          # M values we are considering 
n.traintest <- 0.8*n                   # Size of the train/test set
test.number <- n.traintest/K            # Size of each CV test set
pred.vec <- NULL 
repeats <- 20                           # number of times we want to repeat the 10-Fold CV 
########## 

## Specifying what scenario to simulate
prevalence <- "moderate" # can be low, moderate, or balanced 
association <- "twenty" # can be either ten or twenty
linear <- "yes" # can be either yes or no 

## Source Functions
source("Functions.R")  
sourceCpp("PSM.cpp")

Investigation_List <- mclapply(seed_vec, Investigation_Simulation, mc.cores = 10)  

saveRDS(Investigation_List, "Investigation-LinModTwenty.rds")