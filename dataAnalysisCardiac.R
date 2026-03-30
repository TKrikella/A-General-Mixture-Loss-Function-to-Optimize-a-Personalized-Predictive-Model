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

## Initializations 
data <- read.csv("Data_Cardiac.csv")  

n <- dim(data)[1]
p <- dim(data)[2] - 1
seed <- 819
K <- 10 
repeats <- 10  
lowerMBound <- ceiling(0.2*(0.9*(0.8*n)))
upperMBound <- ceiling(0.7*(0.9*(0.8*n)))
M.vec <- seq(lowerMBound, upperMBound, by = 1000)
n.traintest <- 0.8*n                   # Size of the train/test set
test.number <- n.traintest/K            # Size of each CV test set
alpha.vec <- c(0.1, 0.25, 0.4, 0.5, 0.6, 0.75, 0.9)

set.seed(seed)
## Split the data up into the training/testing and validation sets
train.test.index <- sample(1:n, .8*n)        # specify that I am taking a random 50% sample of numbers between 1:n
data_train <- data[train.test.index, ]       # the indices corresponding to 50% of the data are the indices of the patients that will be used                                                   in the training/testing - note that this dataframe does not include the output 
data_val <- data[-train.test.index, ]             # the remaining patients will be used in the validation set

# Source functions from different files 
source("Functions.R")
sourceCpp("PSM.cpp")

Loss.List <- mclapply(alpha.vec, dataAnalysisFun, mc.cores = 7) 

saveRDS(Loss.List, "LossList-Cardiac.rds") 