library(ROCR) 
library(Rcpp)
library(cvTools) 
library(dplyr) 
library(glmnet) 
library(MASS) 
library(PRROC)
library(rms)
library(EGRET) 
library(mgcv) 
library(parallel)

data <- read.csv("Data_Cardiac.csv") 

n <- dim(data)[1]
p <- dim(data)[2] - 1
seed.vec <- c(819, 116, 15, 16, 17, 3, 30, 822, 710, 5)
K <- 10 
upperMBound <- ceiling(0.9*(0.8*n))
M.vec <- seq(1000, upperMBound, by = 1000)
n.traintest <- 0.8*n                   # Size of the train/test set
test.number <- n.traintest/K            # Size of each CV test set
repeats <- 10
pred.vec <- NULL

## Source Functions
source("Functions.R")  
sourceCpp("PSM.cpp")

Investigation_List <- mclapply(seed.vec, dataAnalysisInvestigation, mc.cores = 10)  

saveRDS(Investigation_List, "CardiacInvestigationParallel.rds")
