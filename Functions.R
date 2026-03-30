################################# Data Generation Function 
Data.Generation <- function(n, n1, n2, p.continuous1, p.continuous2, p.continuous3, p.binary1, p.binary2, p.binary3, mean11, mean21, mean31, mean12, mean22, mean32, sd11, sd21, sd31, sd12, sd22, sd32, corr, seed, linear, prevalence, association) { 
  
  set.seed(seed)
  
  # Generate the normally distributed continuous predictors (three groups, each with a different mean and sd)
  
  Sigma_C11 <- matrix(corr, nrow = p.continuous1, ncol = p.continuous1) #specify the covariance matrix
  diag(Sigma_C11) = sd11^2  

  Cont.Var11 <- rmvn(n1, mean11, Sigma_C11) 
  
  Sigma_C21 <- matrix(corr, nrow = p.continuous2, ncol = p.continuous2) #specify the covariance matrix
  diag(Sigma_C21) = sd21^2
  
  Cont.Var21 <- rmvn(n1, mean21, Sigma_C21) 
  
  Sigma_C31 <- matrix(corr, nrow = p.continuous3, ncol = p.continuous3) #specify the covariance matrix
  diag(Sigma_C31) = sd31^2
  
  Cont.Var31 <- rmvn(n1, mean31, Sigma_C31)
  
  Sigma_C12 <- matrix(corr, nrow = p.continuous1, ncol = p.continuous1) #specify the covariance matrix
  diag(Sigma_C12) = sd12^2  
  
  Cont.Var12 <- rmvn(n2, mean12, Sigma_C12) 
  
  Sigma_C22 <- matrix(corr, nrow = p.continuous2, ncol = p.continuous2) #specify the covariance matrix
  diag(Sigma_C22) = sd22^2
  
  Cont.Var22 <- rmvn(n2, mean22, Sigma_C22) 
  
  Sigma_C32 <- matrix(corr, nrow = p.continuous3, ncol = p.continuous3) #specify the covariance matrix
  diag(Sigma_C32) = sd32^2
  
  Cont.Var32 <- rmvn(n2, mean32, Sigma_C32)
  
  Cont.Var1 <- cbind(Cont.Var11, Cont.Var21, Cont.Var31) 
  Cont.Var2 <- cbind(Cont.Var12, Cont.Var22, Cont.Var32)
  
  Cont.Var <- rbind(Cont.Var1, Cont.Var2)
  
  # Standardizing the continuous variables to be between -1 and 1
  for (i in 1:ncol(Cont.Var))  {
      minval <- min(Cont.Var[, i])
      maxval <- max(Cont.Var[, i])
      Cont.Var[, i] <- -1 + (Cont.Var[, i] - minval) / (maxval - minval) * 2
  }
  
  # Generate the Bernoulli distributed binary predictors, each with a different probability of success
  
  Bin.Var11 <- matrix(rbinom(n1*p.binary1, 1, 0.3), nrow = n1)  
  Bin.Var21 <- matrix(rbinom(n1*p.binary2, 1, 0.5), nrow = n1) 
  Bin.Var31 <- matrix(rbinom(n1*p.binary3, 1, 0.7), nrow = n1)   
  
  Bin.Var12 <- matrix(rbinom(n2*p.binary1, 1, 0.5), nrow = n2)  
  Bin.Var22 <- matrix(rbinom(n2*p.binary2, 1, 0.15), nrow = n2) 
  Bin.Var32 <- matrix(rbinom(n2*p.binary3, 1, 0.45), nrow = n2) 
  
  Bin.Var1 <- cbind(Bin.Var11, Bin.Var21, Bin.Var31) 
  Bin.Var2 <- cbind(Bin.Var12, Bin.Var22, Bin.Var32) 
  
  Bin.Var <- rbind(Bin.Var1, Bin.Var2)
  
  p.binary <- p.binary1 + p.binary2 + p.binary3  
  
  for (i in 1:p.binary) {                             #Instead of 0/1, we want the binary predictors to be -1/1
    Bin.Var[,i] <- ifelse(Bin.Var[,i] == "0", -1, 1)
    
  }
  
  # Create a matrix that has all of the generated predictors 
  
  df <- as.data.frame(cbind(Cont.Var, Bin.Var))  
  
  # Finally, we generate the binary outcome - this is the logistic regression data generation
  
  # Options for outcome 
      # low, moderate, balanced 
      # 10/40 predictors associated, 20/40 predictors associated 
      # linear vs nonlinear   
  
z <- NA  

    if (linear == "yes") { 
     
      if (prevalence == "low" && association == "twenty") { 
        for(i in 1:n1) { 
          z[i] = -4 -3*df$V1[i] + 2.75*df$V2[i] - df$V6[i] + df$V9[i] + df$V10[i] - df$V15[i] + 0.75*df$V16[i] + df$V18[i] + 4*df$V19[i] + df$V20[i] + 4*df$V22[i] + 3*df$V23[i] + df$V25[i] + df$V30[i] + df$V31[i] + 2.5*df$V32[i] + 3*df$V34[i] - 5*df$V38[i] - 5*df$V39[i] - 3.75*df$V40[i] + rnorm(1, 0, 0.25)
        } 
        for(i in (n1+1:n2)) { 
            
          z[i] = -4 + 3*df$V1[i] - 2*df$V2[i] - df$V6[i] + 6*df$V9[i] - df$V10[i] + df$V15[i] + df$V16[i] + df$V18[i] + df$V19[i] - 4*df$V20[i] - df$V22[i] + df$V23[i] + 2*df$V25[i] - df$V30[i] + 4*df$V31[i] + 3.75*df$V32[i] + 5.5*df$V34[i] + 2*df$V38[i] + df$V39[i] - 3*df$V40[i] + rnorm(1, 0, 0.25)
          }
        
      } else if (prevalence == "moderate" && association == "twenty") {
        
        for(i in 1:n1) { 
          z[i] = - 0.5*df$V1[i] + df$V2[i] - 2*df$V6[i] + df$V9[i] + df$V10[i] - df$V15[i] + 0.75*df$V16[i] + df$V18[i] + 6*df$V19[i] + df$V20[i] + 4*df$V22[i] + 3*df$V23[i] + df$V25[i] + df$V30[i] + df$V31[i] + df$V32[i] + df$V34[i] - 2*df$V38[i] - 4*df$V39[i] - 3*df$V40[i] + rnorm(1, 0, 0.25)
        } 
        for(i in (n1+1:n2)) { 
          
          z[i] = df$V1[i] + df$V2[i] - df$V6[i] + df$V9[i] + df$V10[i] - df$V15[i] + df$V16[i] + df$V18[i] + df$V19[i] + df$V20[i] + df$V22[i] + df$V23[i] + df$V25[i] + df$V30[i] + df$V31[i] + df$V32[i] + df$V34[i] + 2*df$V38[i] + df$V39[i] - df$V40[i] + rnorm(1, 0, 0.25)
        }
        
      } else if (prevalence == "balanced" && association == "twenty") { 
        
        for(i in 1:n1) { 
          z[i] = -3*df$V1[i] + 2.75*df$V2[i] - df$V6[i] + df$V9[i] + df$V10[i] - df$V15[i] + 0.75*df$V16[i] + df$V18[i] + 4*df$V19[i] + df$V20[i] + 4*df$V22[i] + 3*df$V23[i] + df$V25[i] + df$V30[i] + df$V31[i] + 2.5*df$V32[i] + 3*df$V34[i] - 2*df$V38[i] - 4*df$V39[i] - 3*df$V40[i] + rnorm(1, 0, 0.25)
        } 
        for(i in (n1+1:n2)) { 
          
          z[i] = 3*df$V1[i] - 2*df$V2[i] - df$V6[i] + df$V9[i] - df$V10[i] + df$V15[i] + df$V16[i] + df$V18[i] + df$V19[i] - df$V20[i] - 2*df$V22[i] + df$V23[i] + 2*df$V25[i] - df$V30[i] - 1.75*df$V31[i] - 3*df$V32[i] - 5*df$V34[i] - 2*df$V38[i] + df$V39[i] - 3*df$V40[i] + rnorm(1, 0, 0.25)
        }
        
      } else if (prevalence == "low" && association == "ten") {
        
        for(i in 1:n1) { 
          z[i] = -3 -3*df$V1[i] + df$V6[i] + 0.5*df$V9[i] + df$V16[i] + df$V19[i] + df$V22[i] + df$V30[i] - df$V34[i] - 4*df$V38[i] - 5*df$V39[i] + rnorm(1, 0, 0.25)
        } 
        for(i in (n1+1:n2)) { 
          
          z[i] = -3.5 + 3*df$V1[i] + df$V6[i] - df$V9[i] + 2*df$V16[i] + df$V19[i] + df$V22[i] + 4*df$V30[i] + 5*df$V34[i] + 3*df$V38[i] + 3*df$V39[i] + rnorm(1, 0, 0.25)
        }
        
      } else if (prevalence == "moderate" && association == "ten") { 
        
        for(i in 1:n1) { 
          z[i] = -3*df$V1[i] + df$V6[i] + 0.5*df$V9[i] + df$V16[i] + df$V19[i] + df$V22[i] + df$V30[i] - df$V34[i] - 4*df$V38[i] - 5*df$V39[i] + rnorm(1, 0, 0.25)
        } 
        for(i in (n1+1:n2)) { 
          
          z[i] = 3*df$V1[i] + df$V6[i] - df$V9[i] + 2*df$V16[i] + df$V19[i] + df$V22[i] + 4*df$V30[i] + 5*df$V34[i] + 3*df$V38[i] + 3*df$V39[i] + rnorm(1, 0, 0.25)
        }
        
      } else if (prevalence == "balanced" && association == "ten") { 
        
        for(i in 1:n1) { 
          z[i] = -3*df$V1[i] + df$V6[i] + 0.5*df$V9[i] + df$V16[i] + df$V19[i] + df$V22[i] + df$V30[i] - df$V34[i] + 4*df$V38[i] + 5*df$V39[i] + rnorm(1, 0, 0.25)
        } 
        for(i in (n1+1:n2)) { 
          
          z[i] = 3*df$V1[i] + df$V6[i] - df$V9[i] + 2*df$V16[i] + df$V19[i] + df$V22[i] + 4*df$V30[i] - 5*df$V34[i] - 3*df$V38[i] + 3*df$V39[i] + rnorm(1, 0, 0.25)
        }
      }
      
    } else if (linear == "no") { 
    
    if (prevalence == "low" && association == "twenty") { 
      
      for(i in 1:n1) { 
        z[i] = 3*df$V1[i] - 2.5*exp(df$V2[i]*df$V22[i]) - df$V6[i]*df$V15[i] - 2*cos(df$V9[i]) - df$V10[i] - (df$V16[i]*df$V31[i])^3 + df$V18[i]^2 + df$V19[i]*df$V20[i]*df$V23[i] + df$V25[i]*df$V30[i] - exp(df$V32[i]*df$V39[i]) - df$V34[i]*df$V38[i] + df$V40[i] + rnorm(1, 0, 0.25)
      } 
      for(i in (n1+1:n2)) { 
        
        z[i] = 3*df$V9[i] - 3*exp(df$V2[i]*df$V22[i]) - df$V6[i]*df$V15[i] - 2*sin(df$V1[i]) - df$V10[i]^2 - (df$V16[i]*df$V31[i])^2 + df$V18[i]^3 + df$V19[i]*df$V30[i]*df$V23[i] + df$V25[i]*df$V20[i] - 1.5*exp(df$V32[i]*df$V39[i]) - df$V40[i]*df$V38[i] + 2*df$V34[i] + rnorm(1, 0, 0.25)
      }
      
    } else if (prevalence == "moderate" && association == "twenty") {
      
      for(i in 1:n1) { 
        z[i] = 3*df$V1[i] - exp(df$V2[i]*df$V22[i]) + df$V6[i]*df$V15[i] - cos(df$V9[i]) - df$V10[i] - 2*(df$V16[i]*df$V31[i])^3 + df$V18[i]^2 + df$V19[i]*df$V20[i]*df$V23[i] + df$V25[i]*df$V30[i] - 1.75*exp(df$V32[i]*df$V39[i]) - df$V34[i]*df$V38[i] - 2*df$V40[i] + rnorm(1, 0, 0.25)
      } 
      for(i in (n1+1:n2)) { 
        
        z[i] = df$V9[i] - 2*exp(df$V2[i]*df$V15[i]) + df$V6[i]*df$V22[i] + sin(df$V1[i]) - df$V10[i]^2 - 2*(df$V16[i]*df$V31[i])^2 + df$V18[i]^3 + df$V19[i]*df$V30[i]*df$V23[i] + df$V25[i]*df$V20[i] - exp(df$V32[i]*df$V39[i]) - df$V40[i]*df$V38[i] - 2*df$V34[i] + rnorm(1, 0, 0.25)
      }
      
    } else if (prevalence == "balanced" && association == "twenty") { 
      
      for(i in 1:n1) { 
        z[i] = df$V1[i] - 0.35*exp(df$V2[i]*df$V22[i]) - df$V6[i]*df$V15[i] + 2*cos(df$V9[i]) - df$V10[i] - (df$V16[i]*df$V31[i])^3 + df$V18[i]^2 + df$V19[i]*df$V20[i]*df$V23[i] + df$V25[i]*df$V30[i] - 0.75*exp(df$V32[i]*df$V39[i]) - df$V34[i]*df$V38[i] - df$V40[i] + rnorm(1, 0, 0.25)
      } 
      for(i in (n1+1:n2)) { 
        
        z[i] = df$V9[i] + 2*exp(df$V2[i]*df$V22[i]) - df$V6[i]*df$V15[i] + sin(df$V1[i]) - df$V10[i] - (df$V16[i]*df$V31[i])^2 + df$V18[i]^3 + df$V19[i]*df$V30[i]*df$V23[i] + df$V25[i]*df$V20[i] - exp(df$V32[i]*df$V39[i]) - df$V40[i]*df$V38[i] - df$V34[i] + rnorm(1, 0, 0.25)
      }

      
    } else if (prevalence == "low" && association == "ten") {
      
      for(i in 1:n1) { 
        z[i] = -4*df$V1[i]*df$V39[i] - 5*exp(df$V6[i]*df$V30[i]) - 3*sin(df$V9[i]*df$V16[i]) + 3*df$V19[i]^3 + 0.5*df$V22[i]*df$V34[i] - 5*df$V38[i] + rnorm(1, 0, 0.25)
      } 
      for(i in (n1+1:n2)) { 
        
        z[i] = 4*df$V1[i]*df$V39[i] - 3*exp(df$V19[i]*df$V38[i]) - 2*cos(df$V9[i]*df$V16[i]) + df$V6[i]^2 + 0.01*df$V22[i]*df$V34[i] + df$V30[i] + rnorm(1, 0, 0.25)
      }
      
    } else if (prevalence == "moderate" && association == "ten") { 
      
      for(i in 1:n1) { 
        z[i] = -2*df$V1[i]*df$V39[i] - 4*exp(df$V6[i]*df$V30[i]) - 2*sin(df$V9[i]*df$V16[i]) + 0.01*df$V19[i]^3 + 3*df$V22[i]*df$V34[i] + 2*df$V38[i] + rnorm(1, 0, 0.25)
      } 
      for(i in (n1+1:n2)) { 
        
        z[i] = df$V1[i]*df$V39[i] - exp(df$V19[i]*df$V38[i]) - 2*cos(df$V9[i]*df$V16[i]) + 0.01*df$V6[i]^2 - 3*df$V22[i]*df$V34[i] + 3*df$V30[i] + rnorm(1, 0, 0.25)
      }
      
    } else if (prevalence == "balanced" && association == "ten") { 
      
      for(i in 1:n1) { 
        z[i] = -4*df$V1[i]*df$V39[i] - 0.5*exp(df$V6[i]*df$V30[i]) - 2*sin(df$V9[i]*df$V16[i]) + 0.01*df$V19[i]^3 + 3*df$V22[i]*df$V34[i] + df$V38[i] + rnorm(1, 0, 0.25)
      } 
      for(i in (n1+1:n2)) { 
        
        z[i] = -2*df$V1[i]*df$V39[i] + 2*exp(df$V6[i]*df$V38[i]) - 2*cos(df$V9[i]*df$V16[i]) + 0.01*df$V19[i]^2 - 3*df$V22[i]*df$V34[i] - df$V30[i] + rnorm(1, 0, 0.25)
      }
      
    }
    
    } 
  
pr_1 = 1/(1+exp(-z[1:n1]))                      # pass through an inv-logit function - why do we do this? to create a probability, this                                             is the link (glm)
outcome_1 <- rbinom(n1, 1, pr_1) 

pr_2 = 1/(1+exp(-z[n1+1:n2])) 

outcome_2 <- rbinom(n2, 1, pr_2) 

outcome <- c(outcome_1, outcome_2)   

df$outcome <- outcome 

  # Split full data up into a training/testing and a validation set - we do an 80/20 split
  
  train.test.index <- sample(1:n, .8*n)        # specify that I am taking a random 50% sample of numbers between 1:n
  x.train.test <- df[train.test.index, ]       # the indices corresponding to 50% of the data are the indices of the patients that will be used                                                   in the training/testing - note that this dataframe does not include the output 
  x.val <- df[-train.test.index, ]             # the remaining patients will be used in the validation set 
  
  # Create a list of objects we want the function to return
  
  Data.Gen.out <- list(df, x.train.test, x.val) 
  names(Data.Gen.out) <- c("Full.Data", "x.train.test", "x.val") 
  
  return(Data.Gen.out)
} # end of Data.Generation function  

####################################### Cross Validation
###### 5-fold cross validation
CV.5Folding <- function(data) { 
  
  K = 5         # number of folds
  
  Folds <- cvFolds(n = dim(data), K)   # This function creates the folds and outputs a list   
  
  index <- as.data.frame(cbind(Folds$which, Folds$subsets))  # taking the objects from the list and creating a dataframe
  
  # Filtering on the group that each patient is assigned to, to create 5 separate datasets containing the patient indices
  index1 <- index %>% 
    filter(V1 =='1') 
  index2 <- index %>% 
    filter(V1 =='2') 
  index3<- index %>% 
    filter(V1 =='3') 
  index4 <- index %>% 
    filter(V1 =='4') 
  index5 <- index %>% 
    filter(V1 =='5')  
  
  # Finally, we use the above patient indices to extract from the original dataset and create 5 equally sized groups  
  # these will be the groups we use when we apply cross validation for the patient similarity algorithm 
  group1 <- data[index1$V2, ]
  group2 <- data[index2$V2, ] 
  group3 <- data[index3$V2, ] 
  group4 <- data[index4$V2, ] 
  group5 <- data[index5$V2, ]  
  
  group1 <- cbind(as.numeric(rownames(group1)), group1)
  group2 <- cbind(as.numeric(rownames(group2)), group2) 
  group3 <- cbind(as.numeric(rownames(group3)), group3) 
  group4 <- cbind(as.numeric(rownames(group4)), group4) 
  group5 <- cbind(as.numeric(rownames(group5)), group5)  
  
  colnames(group1)[1] <- "patient.index"
  colnames(group2)[1] <- "patient.index"
  colnames(group3)[1] <- "patient.index"
  colnames(group4)[1] <- "patient.index"
  colnames(group5)[1] <- "patient.index"
  
  # Here, we create the cross validated datasets - there are 5 in total 
  # We store the training and testing sets in a list to make them easier to access later on
  train1 <- rbind(group2, group3, group4, group5)   
  traintest1 <- list(train1, group1)      # we extract the row names in the train1 dataset, these are the patient indices 
  # the traintest1 dataset now has the patient indices as a column, the training data, then the last                                                   column is the test data, where each element in this column will be treated as an index patient 
  
  # The above code is used to make the other 4 train/test sets
  
  train2 <- rbind(group1, group3, group4, group5)  
  traintest2 <- list(train2, group2) 
  
  train3 <- rbind(group1, group2, group4, group5) 
  traintest3 <- list(train3, group3)
  
  train4 <- rbind(group1, group2, group3, group5) 
  traintest4 <- list(train4, group4)
  
  train5 <- rbind(group1, group2, group3, group4) 
  traintest5 <- list(train5, group5) 
  
  CV.Datasets <- list(traintest1, traintest2, traintest3, traintest4, traintest5)
  return(CV.Datasets)
  
} # end of CV.5Folding function 

################################ 10-fold cross validation 
CV.10Folding <- function(data) { 
  K = 10         # number of folds
  
  Folds <- cvFolds(n = dim(data)[1], K)   # This function creates the folds and outputs a list   
  
  index <- as.data.frame(cbind(Folds$which, Folds$subsets))  # taking the objects from the list and creating a dataframe
  
  # Filtering on the group that each patient is assigned to, to create 10 separate datasets containing the patient indices
  index1 <- index %>% 
    filter(V1 =='1') 
  index2 <- index %>% 
    filter(V1 =='2') 
  index3<- index %>% 
    filter(V1 =='3') 
  index4 <- index %>% 
    filter(V1 =='4') 
  index5 <- index %>% 
    filter(V1 =='5') 
  index6 <- index %>% 
    filter(V1 =='6') 
  index7 <- index %>% 
    filter(V1 =='7') 
  index8<- index %>% 
    filter(V1 =='8') 
  index9 <- index %>% 
    filter(V1 =='9') 
  index10 <- index %>% 
    filter(V1 =='10')
  
  # Finally, we use the above patient indices to extract from the original dataset and create 10 equally sized groups  
  # these will be the groups we use when we apply cross validation for the patient similarity algorithm 
  group1 <- data[index1$V2, ]
  group2 <- data[index2$V2, ] 
  group3 <- data[index3$V2, ] 
  group4 <- data[index4$V2, ] 
  group5 <- data[index5$V2, ] 
  group6 <- data[index6$V2, ]
  group7 <- data[index7$V2, ] 
  group8 <- data[index8$V2, ] 
  group9 <- data[index9$V2, ] 
  group10 <- data[index10$V2, ]
  
  group1 <- cbind(as.numeric(rownames(group1)), group1)
  group2 <- cbind(as.numeric(rownames(group2)), group2) 
  group3 <- cbind(as.numeric(rownames(group3)), group3) 
  group4 <- cbind(as.numeric(rownames(group4)), group4) 
  group5 <- cbind(as.numeric(rownames(group5)), group5)  
  group6 <- cbind(as.numeric(rownames(group6)), group6)
  group7 <- cbind(as.numeric(rownames(group7)), group7) 
  group8 <- cbind(as.numeric(rownames(group8)), group8) 
  group9 <- cbind(as.numeric(rownames(group9)), group9) 
  group10 <- cbind(as.numeric(rownames(group10)), group10) 
  
  colnames(group1)[1] <- "patient.index"
  colnames(group2)[1] <- "patient.index"
  colnames(group3)[1] <- "patient.index"
  colnames(group4)[1] <- "patient.index"
  colnames(group5)[1] <- "patient.index"
  colnames(group6)[1] <- "patient.index"
  colnames(group7)[1] <- "patient.index"
  colnames(group8)[1] <- "patient.index"
  colnames(group9)[1] <- "patient.index"
  colnames(group10)[1] <- "patient.index"
  
  # Here, we create the cross validated datasets - there are 10 in total 
  # We store the training and testing sets in a list to make them easier to access later on
  train1 <- rbind(group2, group3, group4, group5, group6, group7, group8, group9, group10)   
  traintest1 <- list(train1, group1)      # we extract the row names in the train1 dataset, these are the patient indices 
  # the traintest1 dataset now has the patient indices as a column, the training data, then the last                                                   column is the test data, where each element in this column will be treated as an index patient 
  
  # The above code is used to make the other 9 train/test sets
  
  train2 <- rbind(group1, group3, group4, group5, group6, group7, group8, group9, group10)  
  traintest2 <- list(train2, group2) 
  
  train3 <- rbind(group1, group2, group4, group5, group6, group7, group8, group9, group10) 
  traintest3 <- list(train3, group3)
  
  train4 <- rbind(group1, group2, group3, group5, group6, group7, group8, group9, group10) 
  traintest4 <- list(train4, group4)
  
  train5 <- rbind(group1, group2, group3, group4, group6, group7, group8, group9, group10) 
  traintest5 <- list(train5, group5) 
  
  train6 <- rbind(group1, group2, group3, group4, group5, group7, group8, group9, group10) 
  traintest6 <- list(train6, group6) 
  
  train7 <-rbind(group1, group2, group3, group4, group5, group6, group8, group9, group10) 
  traintest7 <- list(train7, group7) 
  
  train8 <- rbind(group1, group2, group3, group4, group5, group6, group7, group9, group10) 
  traintest8 <- list(train8, group8) 
  
  train9 <- rbind(group1, group2, group3, group4, group5, group6, group7, group8, group10) 
  traintest9 <- list(train9, group9) 
  
  train10 <- rbind(group1, group2, group3, group4, group5, group6, group7, group8,group9) 
  traintest10 <- list(train10, group10)
  
  CV.Datasets <- list(traintest1, traintest2, traintest3, traintest4, traintest5, traintest6, traintest7, traintest8, traintest9, traintest10)
  return(CV.Datasets)
  
} # end of CV.10Folding function  

################################ Stratifying 10-fold cross validation 
CV.10Stratified <- function(data) { 
  
  idx.N <- which(data$outcome == 0)
  idx.Y <- which(data$outcome == 1) 
  
  data.N <- data[idx.N, ] 
  data.Y <- data[idx.Y, ]
  
  CV.N <- CV.10Folding(data.N)  
  CV.Y <- CV.10Folding(data.Y) 
  
  group1.train <- rbind(as.data.frame(CV.N[[1]][1]), as.data.frame(CV.Y[[1]][1])) 
  group1.test <- rbind(as.data.frame(CV.N[[1]][2]), as.data.frame(CV.Y[[1]][2]))
  group1 <- list(group1.train, group1.test)
  
  group2.train <- rbind(as.data.frame(CV.N[[2]][1]), as.data.frame(CV.Y[[2]][1])) 
  group2.test <- rbind(as.data.frame(CV.N[[2]][2]), as.data.frame(CV.Y[[2]][2]))
  group2 <- list(group2.train, group2.test)
  
  group3.train <- rbind(as.data.frame(CV.N[[3]][1]), as.data.frame(CV.Y[[3]][1])) 
  group3.test <- rbind(as.data.frame(CV.N[[3]][2]), as.data.frame(CV.Y[[3]][2]))
  group3 <- list(group3.train, group3.test)
  
  group4.train <- rbind(as.data.frame(CV.N[[4]][1]), as.data.frame(CV.Y[[4]][1])) 
  group4.test <- rbind(as.data.frame(CV.N[[4]][2]), as.data.frame(CV.Y[[4]][2]))
  group4 <- list(group4.train, group4.test)
  
  group5.train <- rbind(as.data.frame(CV.N[[5]][1]), as.data.frame(CV.Y[[5]][1])) 
  group5.test <- rbind(as.data.frame(CV.N[[5]][2]), as.data.frame(CV.Y[[5]][2]))
  group5 <- list(group5.train, group5.test) 
  
  group6.train <- rbind(as.data.frame(CV.N[[6]][1]), as.data.frame(CV.Y[[6]][1])) 
  group6.test <- rbind(as.data.frame(CV.N[[6]][2]), as.data.frame(CV.Y[[6]][2]))
  group6 <- list(group6.train, group6.test) 
  
  group7.train <- rbind(as.data.frame(CV.N[[7]][1]), as.data.frame(CV.Y[[7]][1])) 
  group7.test <- rbind(as.data.frame(CV.N[[7]][2]), as.data.frame(CV.Y[[7]][2]))
  group7 <- list(group7.train, group7.test) 
  
  group8.train <- rbind(as.data.frame(CV.N[[8]][1]), as.data.frame(CV.Y[[8]][1])) 
  group8.test <- rbind(as.data.frame(CV.N[[8]][2]), as.data.frame(CV.Y[[8]][2]))
  group8 <- list(group8.train, group8.test) 
  
  group9.train <- rbind(as.data.frame(CV.N[[9]][1]), as.data.frame(CV.Y[[9]][1])) 
  group9.test <- rbind(as.data.frame(CV.N[[9]][2]), as.data.frame(CV.Y[[9]][2]))
  group9 <- list(group9.train, group9.test) 
  
  group10.train <- rbind(as.data.frame(CV.N[[10]][1]), as.data.frame(CV.Y[[10]][1])) 
  group10.test <- rbind(as.data.frame(CV.N[[10]][2]), as.data.frame(CV.Y[[10]][2]))
  group10 <- list(group10.train, group10.test)
  
  CV.Datasets <- list(group1, group2, group3, group4, group5, group6, group7, group8, group9, group10) 
  return(CV.Datasets)
}

################################ Taking Top M Similar Patients 
Top.M.Similar <- function(similarity.measure, M, data) { 
  
  # Sort the similarity vector by similarity measure (descending order)
  
  sorted.data <- similarity.measure[order(similarity.measure[,2],decreasing=TRUE),]
  
  # Take the top M similar patients and create a new training set that only includes these patients
  
  top.similar.index <- sorted.data[1:M, 1]                 
  
  M.training <- filter(data, patient.index %in% top.similar.index) # This is the training set that only includes the top M similar patients
  
  return(M.training)
  
} # end of Top.M.Similar Function

################################## GLM
GLM.Pred <- function(train, test, test.number, similarity, M) { 
  
  for (i in 1:test.number) {      #this will loop through all test patients 
    
    ## Create a new training set with only the top M similar patients  
    M.training <- Top.M.Similar(similarity[,c(1,i+1)], M, as.data.frame(train)) 
    
    ## Fit a logistic regression model using these patients  
    
    fit <- glm(outcome ~ .-patient.index, family = binomial, data = M.training) 

    ## Use the model to predict on the test set  
    
    test.data <- as.data.frame(test)  
    test.data <- test.data[i, ]
    
    pred <- predict(fit, newdata = test.data, type = "response")  
    
    ## Store the predictions in a vector 
    
    pred.vec[i] <- pred
  } # end of i-counter for all the index patients
  
  return(pred.vec)
} # End of GLM 

mainFun <- function(alpha) { 

  set.seed(seed)

  # Generate Data  
  Data <- Data.Generation(n, n1, n2, p.continuous1, p.continuous2, p.continuous3, p.binary1, p.binary2, p.binary3, mean11, mean21, mean31, mean12, mean22, mean32, sd11, sd21, sd31, sd12, sd22, sd32, corr, seed, linear, prevalence, association) 
  
  print(paste("alpha = ", alpha))
  
  for(j in 1:repeats) {
    
    CV.Datasets <- with(Data, CV.10Stratified(x.train.test))  # Create the 10 folds
    
    for(M in M.vec) {  
       
      for(k in 1:K) { 

        # Calculate the similarity between each index patient and all of the patients in the training set  
        
        train <- as.data.frame(CV.Datasets[[k]][1]) 
        train <- as.matrix(train[,-c(1,p+2)])
        test <- as.data.frame(CV.Datasets[[k]][2]) 
        test <- as.matrix(test[,-c(1,p+2)])
        
        similarity <- SimilarityFun(train, test)   # similarity matrix
        similarity <- as.data.frame(cbind(as.data.frame(CV.Datasets[[k]][1])$patient.index, similarity)) # final similarity matrix with patient indices
        
        test.number <- nrow(as.data.frame(CV.Datasets[[k]][2])) # number of patients in the test set
        pred.vec <- NA # this is where the predictions, given the model, will be stored
        
        ## Modelling
        # Logistic Regression 
        
        pred.vec <- GLM.Pred(CV.Datasets[[k]][1], CV.Datasets[[k]][2], test.number, similarity, M)
        
        ## Loss Calculation 
        test <-  as.data.frame(CV.Datasets[[k]][2])
        
        # Calculate the mixture loss and store it in a vector 
        
        loess.calibrate <- loess(test$outcome ~ pred.vec)
        P.calibrate     <- predict(loess.calibrate, newdata = pred.vec)
        
        Loss[k] <- ((alpha)/test.number)*sum(abs(P.calibrate - pred.vec))  + ((1-alpha)/test.number)*sum((pred.vec*(1-pred.vec)))

        print(paste("k=", k, "done"))
      } # end of k-counter for all CV datasets
      
      # Take the average of the 10 cross validated losses (objective function)
      cv.loss <- mean(Loss) 
      
      # Make points to plot later
      M.and.loss <- rbind(M.and.loss, c(alpha, M, cv.loss))
      print(paste("M=", M, "done"))
    } # end of M-counter for the number of similar patients considered  
    print(paste(j, "repeats done"))
  } # end of j-counter for 20 repeats
  
  return(M.and.loss)
}
############### Function for validation; bootstrap estimates 
Statistics <- function(data, indices, p, M, seed){ 
  
  set.seed(seed)
  
  data <- data[indices, ]
  
  # Randomly split dataset into training/testing
  index <- sample(1:dim(data)[1], .8*dim(data)[1])  
  filler.train <- data[index, ]   
  filler.test <- data[-index, ]
  
  # Ensure these dataframes include the patient.index column 
  data.train <- cbind(as.numeric(rownames(filler.train)), filler.train) 
  colnames(data.train)[1] <- "patient.index" 
  
  data.test <- cbind(as.numeric(rownames(filler.test)), filler.test) 
  colnames(data.test)[1] <- "patient.index"
  
  # Make the train/test objects compatible with the similarity function
  train <- as.matrix(data.train[,-c(1,p+2)])
  test <- as.matrix(data.test[,-c(1,p+2)])
  
  # Calculate similarity between patients in training set and all index patients in test set
  similarity <- SimilarityFun(train, test) 
  
  similarity <- as.data.frame(cbind(data.train$patient.index, similarity))
  colnames(similarity)[1] <- "patient.index"
  
  # Number of index patients
  test.number <- dim(data.test)[1]
  
  # Train model + make predictions for index patients in test set 
  pred.vec <- GLM.Pred(data.train, data.test, test.number, similarity, M)
  
  # Evaluate performance measures 
  
  # Calibration-in-the-Large 
  
  cal_in_large <- abs(mean(data.test$outcome) - mean(pred.vec))
  
  # Calculate ICI 
  loess.calibrate <- loess(data.test$outcome ~ pred.vec)
  P.calibrate     <- predict(loess.calibrate, newdata = pred.vec)  
  
  cal_ici <- mean(abs(P.calibrate - pred.vec))
  
  # Calculate AUROC 
  
  df.glm <- data.frame(pred.vec, data.test$outcome) #dataframe with probability of being classified as 1 and the observed values 
  
  auroc <- roc.curve(scores.class0=df.glm[df.glm$data.test.outcome=="1",]$pred.vec,
                     scores.class1=df.glm[df.glm$data.test.outcome=="0",]$pred.vec,
                     curve=T)[[2]] 
  
  # Calculate AUPRC 
  
  auprc <- pr.curve(scores.class0=df.glm[df.glm$data.test.outcome=="1",]$pred.vec,
                    scores.class1=df.glm[df.glm$data.test.outcome=="0",]$pred.vec,
                    curve=T)[[2]] 
  
  # Calculate Spread 
  
  spread <- mean(pred.vec*(1-pred.vec))
  
  print("Done")
  
  # Return 
  return(c(cal_in_large, cal_ici, auroc, auprc, spread))
  
} 

### BCa bootstrap CIs for calibration-in-the-large
BCaBoot_CITL <- function(data, p, M){ 

  
  # Randomly split dataset into training/testing
  index <- sample(1:dim(data)[1], .8*dim(data)[1])  
  filler.train <- data[index, ]   
  filler.test <- data[-index, ]
  
  # Ensure these dataframes include the patient.index column 
  data.train <- cbind(as.numeric(rownames(filler.train)), filler.train) 
  colnames(data.train)[1] <- "patient.index" 
  
  data.test <- cbind(as.numeric(rownames(filler.test)), filler.test) 
  colnames(data.test)[1] <- "patient.index"
  
  # Make the train/test objects compatible with the similarity function
  train <- as.matrix(data.train[,-c(1,p+2)])
  test <- as.matrix(data.test[,-c(1,p+2)])
  
  # Calculate similarity between patients in training set and all index patients in test set
  similarity <- SimilarityFun(train, test) 
  
  similarity <- as.data.frame(cbind(data.train$patient.index, similarity))
  colnames(similarity)[1] <- "patient.index"
  
  # Number of index patients
  test.number <- dim(data.test)[1]
  
  # Train model + make predictions for index patients in test set 
  pred.vec <- GLM.Pred(data.train, data.test, test.number, similarity, M)
  
  # Evaluate performance measures 
  
  # Calibration-in-the-Large 
  
  return(abs(mean(data.test$outcome) - mean(pred.vec)))
  
} 

### BCa bootstrap CIs for calibration slope
BCaBoot_Slope <- function(data, p, M){ 
  
  # Randomly split dataset into training/testing
  index <- sample(1:dim(data)[1], .8*dim(data)[1])  
  filler.train <- data[index, ]   
  filler.test <- data[-index, ]
  
  # Ensure these dataframes include the patient.index column 
  data.train <- cbind(as.numeric(rownames(filler.train)), filler.train) 
  colnames(data.train)[1] <- "patient.index" 
  
  data.test <- cbind(as.numeric(rownames(filler.test)), filler.test) 
  colnames(data.test)[1] <- "patient.index"
  
  # Make the train/test objects compatible with the similarity function
  train <- as.matrix(data.train[,-c(1,p+2)])
  test <- as.matrix(data.test[,-c(1,p+2)])
  
  # Calculate similarity between patients in training set and all index patients in test set
  similarity <- SimilarityFun(train, test) 
  
  similarity <- as.data.frame(cbind(data.train$patient.index, similarity))
  colnames(similarity)[1] <- "patient.index"
  
  # Number of index patients
  test.number <- dim(data.test)[1]
  
  # Train model + make predictions for index patients in test set 
  pred.vec <- GLM.Pred(data.train, data.test, test.number, similarity, M)
  
  # Evaluate performance measures 
  
  # Setup for other calibration measures
  Cal_Stats <- as.data.frame(t(val.prob(pred.vec, data.test$outcome, pl = FALSE)))
  
  # Calculate calibration slope
  return(Cal_Stats$Slope)
  
} 

### BCa bootstrap CIs for ICI
BCaBoot_ICI <- function(data, p, M){ 
  
  # Randomly split dataset into training/testing
  index <- sample(1:dim(data)[1], .8*dim(data)[1])  
  filler.train <- data[index, ]   
  filler.test <- data[-index, ]
  
  # Ensure these dataframes include the patient.index column 
  data.train <- cbind(as.numeric(rownames(filler.train)), filler.train) 
  colnames(data.train)[1] <- "patient.index" 
  
  data.test <- cbind(as.numeric(rownames(filler.test)), filler.test) 
  colnames(data.test)[1] <- "patient.index"
  
  # Make the train/test objects compatible with the similarity function
  train <- as.matrix(data.train[,-c(1,p+2)])
  test <- as.matrix(data.test[,-c(1,p+2)])
  
  # Calculate similarity between patients in training set and all index patients in test set
  similarity <- SimilarityFun(train, test) 
  
  similarity <- as.data.frame(cbind(data.train$patient.index, similarity))
  colnames(similarity)[1] <- "patient.index"
  
  # Number of index patients
  test.number <- dim(data.test)[1]
  
  # Train model + make predictions for index patients in test set 
  pred.vec <- GLM.Pred(data.train, data.test, test.number, similarity, M)
  
  # Evaluate performance measures 
  
  # Setup for other calibration measures
  Cal_Stats <- as.data.frame(t(val.prob(pred.vec, data.test$outcome, pl = FALSE)))
  
  # Calculate calibration slope
  return(Cal_Stats$Eavg)
  
}  

### BCa bootstrap CIs for AUROC
BCaBoot_AUROC <- function(data, p, M){ 
  
  # Randomly split dataset into training/testing
  index <- sample(1:dim(data)[1], .8*dim(data)[1])  
  filler.train <- data[index, ]   
  filler.test <- data[-index, ]
  
  # Ensure these dataframes include the patient.index column 
  data.train <- cbind(as.numeric(rownames(filler.train)), filler.train) 
  colnames(data.train)[1] <- "patient.index" 
  
  data.test <- cbind(as.numeric(rownames(filler.test)), filler.test) 
  colnames(data.test)[1] <- "patient.index"
  
  # Make the train/test objects compatible with the similarity function
  train <- as.matrix(data.train[,-c(1,p+2)])
  test <- as.matrix(data.test[,-c(1,p+2)])
  
  # Calculate similarity between patients in training set and all index patients in test set
  similarity <- SimilarityFun(train, test) 
  
  similarity <- as.data.frame(cbind(data.train$patient.index, similarity))
  colnames(similarity)[1] <- "patient.index"
  
  # Number of index patients
  test.number <- dim(data.test)[1]
  
  pred.vec <- NA
  
  # Train model + make predictions for index patients in test set 
  pred.vec <- GLM.Pred(data.train, data.test, test.number, similarity, M)
  
  # Evaluate performance measures 
  
  df.glm <- data.frame(pred.vec, data.test$outcome) #dataframe with probability of being classified as 1 and the observed values 
  
  auroc <- roc.curve(scores.class0=df.glm[df.glm$data.test.outcome=="1",]$pred.vec,
                     scores.class1=df.glm[df.glm$data.test.outcome=="0",]$pred.vec,
                     curve=T)[[2]]
  
  return(auroc)
} 

### BCa bootstrap CIs for AUPRC
BCaBoot_AUPRC <- function(data, p, M){ 
  
  # Randomly split dataset into training/testing
  index <- sample(1:dim(data)[1], .8*dim(data)[1])  
  filler.train <- data[index, ]   
  filler.test <- data[-index, ]
  
  # Ensure these dataframes include the patient.index column 
  data.train <- cbind(as.numeric(rownames(filler.train)), filler.train) 
  colnames(data.train)[1] <- "patient.index" 
  
  data.test <- cbind(as.numeric(rownames(filler.test)), filler.test) 
  colnames(data.test)[1] <- "patient.index"
  
  # Make the train/test objects compatible with the similarity function
  train <- as.matrix(data.train[,-c(1,p+2)])
  test <- as.matrix(data.test[,-c(1,p+2)])
  
  # Calculate similarity between patients in training set and all index patients in test set
  similarity <- SimilarityFun(train, test) 
  
  similarity <- as.data.frame(cbind(data.train$patient.index, similarity))
  colnames(similarity)[1] <- "patient.index"
  
  # Number of index patients
  test.number <- dim(data.test)[1]
  
  pred.vec <- NA
  
  # Train model + make predictions for index patients in test set 
  pred.vec <- GLM.Pred(data.train, data.test, test.number, similarity, M)
  
  # Evaluate performance measures 
  
  df.glm <- data.frame(pred.vec, data.test$outcome) #dataframe with probability of being classified as 1 and the observed values 
  
  auprc <- pr.curve(scores.class0=df.glm[df.glm$data.test.outcome=="1",]$pred.vec,
                    scores.class1=df.glm[df.glm$data.test.outcome=="0",]$pred.vec,
                    curve=T)[[2]]
  
  return(auprc)
} 

### BCa bootstrap CIs for lack of spread
BCaBoot_Spread <- function(data, p, M){ 
  
  # Randomly split dataset into training/testing
  index <- sample(1:dim(data)[1], .8*dim(data)[1])  
  filler.train <- data[index, ]   
  filler.test <- data[-index, ]
  
  # Ensure these dataframes include the patient.index column 
  data.train <- cbind(as.numeric(rownames(filler.train)), filler.train) 
  colnames(data.train)[1] <- "patient.index" 
  
  data.test <- cbind(as.numeric(rownames(filler.test)), filler.test) 
  colnames(data.test)[1] <- "patient.index"
  
  # Make the train/test objects compatible with the similarity function
  train <- as.matrix(data.train[,-c(1,p+2)])
  test <- as.matrix(data.test[,-c(1,p+2)])
  
  # Calculate similarity between patients in training set and all index patients in test set
  similarity <- SimilarityFun(train, test) 
  
  similarity <- as.data.frame(cbind(data.train$patient.index, similarity))
  colnames(similarity)[1] <- "patient.index"
  
  # Number of index patients
  test.number <- dim(data.test)[1]
  
  pred.vec <- NA
  
  # Train model + make predictions for index patients in test set 
  pred.vec <- GLM.Pred(data.train, data.test, test.number, similarity, M)
  
  # Evaluate performance measures 
  
  return(mean(pred.vec*(1-pred.vec)))
} 

### BCa bootstrap CIs  
### code is adaptation of bcajack function in the bcaboot R package (Efron & Narasimhan)
bcajack_mine <- function (x, B, func, ..., m = nrow(x), mr = 5, K = 2, J = 10, 
                          alpha = c(0.025, 0.05, 0.1, 0.16), verbose = TRUE) 
{
  call <- match.call()
  if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) 
    stats::runif(1)
  seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (is.vector(x)) 
    x <- as.matrix(x)
  n <- nrow(x)
  nc <- ncol(x)
  ttind <- ifelse(length(B) > 1, 1, 0)
  if (ttind == 1) {
    tt <- B
    B <- length(tt)
  }
  else tt <- rep(0, B)
  t0 <- func(x, ...)
  u <- numeric(length = m)
  m1 <- sqrt(m * (m - 1))
  if (m == n) {
    for (i in seq_len(n)) {
      u[i] <- func(x[-i, ], ...)
    }
    t. <- (mean(u) - u) * (m - 1)
    a <- (1/6) * sum(t.^3)/(sum(t.^2))^1.5
    sdjack <- sqrt(sum(t.^2))/m1
  }
  if (m < n) {
    aa <- ssj <- numeric(mr)
    r <- n%%m
    seq_len_m <- seq_len(m)
    for (k in seq_len(mr)) {
      Imat <- sapply(seq_len_m, sample.int, n = n, size = n - 
                       r)
      Iout <- setdiff(seq_len(n), Imat)
      for (j in seq_len_m) {
        Ij <- setdiff(seq_len_m, j)
        ij <- c(c(Imat[Ij, ], Iout))
        u[j] <- func(x[ij, ], ...)
      }
      t. <- (mean(u) - u) * (m - 1)
      aa[k] <- (1/6) * sum(t.^3)/(sum(t.^2))^1.5
      ssj[k] <- sqrt(sum(t.^2))/m1
    }
    a <- mean(aa)
    sdjack <- mean(ssj)
  }
  if (ttind == 0) {
    tY. <- Y. <- rep(0, n)
    if (verbose) 
      pb <- utils::txtProgressBar(min = 0, max = B, style = 3)
    for (j in seq_len(B)) {
      ij <- sample(x = n, size = n, replace = TRUE)
      Yj <- table(c(ij, 1:n)) - 1
      tt[j] <- func(x[ij, ], ...)
      tY. <- tY. + tt[j] * Yj
      Y. <- Y. + Yj
      if (verbose) 
        utils::setTxtProgressBar(pb, j)
    }
    if (verbose) 
      close(pb)
    tt. <- mean(tt)
    tY. <- tY./B
    Y. <- Y./B
    s. <- n * (tY. - tt. * Y.)
    u. <- 2 * t. - s.
    sdu <- sqrt(sum(u.^2))/n
    ustat <- 2 * t0 - tt.
    ustats <- c(ustat, sdu)
    names(ustats) <- c("ustat", "sdu")
  }
  B.mean <- c(B, mean(tt))
  alpha <- alpha[alpha < 0.5]
  alpha <- c(alpha, 0.5, rev(1 - alpha))
  zalpha <- stats::qnorm(alpha)
  nal <- length(alpha)
  sdboot0 <- stats::sd(tt)
  z00 <- stats::qnorm(sum(tt < t0)/B)
  iles <- stats::pnorm(z00 + (z00 + zalpha)/(1 - a * (z00 + 
                                                        zalpha)))
  ooo <- trunc(iles * B)
  ooo <- pmin(pmax(ooo, 1), B)
  lims0 <- sort(tt)[ooo]
  standard <- t0 + sdboot0 * stats::qnorm(alpha)
  lims0 <- cbind(lims0, standard)
  dimnames(lims0) <- list(alpha, c("bca", "std"))
  stats0 <- c(t0, sdboot0, z00, a, sdjack)
  names(stats0) <- c("theta", "sdboot", "z0", "a", "sdjack")
  vl0 <- list(lims = lims0, stats = stats0, B.mean = B.mean, 
              call = call, seed = seed)
  if (K == 0) 
    bcaboot.return(vl0)
  pct <- rep(0, nal)
  for (i in 1:nal) pct[i] <- sum(tt <= lims0[i, 1])/B
  Stand <- vl0$stats[1] + vl0$stats[2] * stats::qnorm(alpha)
  Limsd <- matrix(0, length(alpha), K)
  Statsd <- matrix(0, 5, K)
  for (k in 1:K) {
    II <- sample(x = B, size = B)
    II <- matrix(II, ncol = J)
    lims <- matrix(0, length(alpha), J)
    stats <- matrix(0, 5, J)
    for (j in 1:J) {
      iij <- c(II[, -j])
      ttj <- tt[iij]
      Bj <- length(ttj)
      sdboot <- stats::sd(ttj)
      z0 <- stats::qnorm(sum(ttj < t0)/Bj)
      iles <- stats::pnorm(z0 + (z0 + zalpha)/(1 - a * 
                                                 (z0 + zalpha)))
      oo <- trunc(iles * Bj)
      oo <- pmin(pmax(oo, 1), Bj)
      li <- sort(ttj)[oo]
      standard <- t0 + sdboot * stats::qnorm(alpha)
      sta <- c(t0, sdboot, z0, a, sdjack)
      names(sta) <- c("theta", "sdboot", "z0", "a", "sdjack")
      lims[, j] <- li
      stats[, j] <- sta
    }
    Limsd[, k] <- apply(lims, 1, sd) * (J - 1)/sqrt(J)
    Statsd[, k] <- apply(stats, 1, sd) * (J - 1)/sqrt(J)
  }
  limsd <- rowMeans(Limsd, 1)
  statsd <- rowMeans(Statsd, 1)
  limits <- cbind(vl0$lims[, 1], limsd, vl0$lims[, 2], pct)
  dimnames(limits) <- list(alpha, c("bca", "jacksd", "std", 
                                    "pct"))
  stats <- rbind(stats0, statsd)
  dimnames(stats) <- list(c("est", "jsd"), c("theta", "sdboot", 
                                             "z0", "a", "sdjack"))
  vl <- list(call = call, lims = limits, stats = stats, B.mean = B.mean, 
             seed = seed)
  if (ttind == 0) {
    vl$ustats <- ustats
  }
  return(vl)
}

## Validation function
valFun <- function(seed) { 

  set.seed(seed)
  # Generate Data  
  Data <- Data.Generation(n, n1, n2, p.continuous1, p.continuous2, p.continuous3, p.binary1, p.binary2, p.binary3, mean11, mean21, mean31, mean12, mean22, mean32, sd11, sd21, sd31, sd12, sd22, sd32, corr, seed, linear, prevalence, association) 
  
  val <- Data$x.val   
  pred.vec <- NA
  
  M <- ceiling(M_prop*0.8*dim(val)[1])
  boot.out <- boot.ci(data = val, statistic = Statistics, R = 10, p = p, M = M, seed = seed) 
  
  return(boot.out)
  
}

### Investigating relationships between M and various measures of performance
Investigation_Simulation <- function(seed) { 
  print(paste("Seed = ", seed))
  set.seed(seed)
  
  Data <- Data.Generation(
    n, n1, n2,
    p.continuous1, p.continuous2, p.continuous3,
    p.binary1, p.binary2, p.binary3,
    mean11, mean21, mean31,
    mean12, mean22, mean32,
    sd11, sd21, sd31,
    sd12, sd22, sd32,
    corr, seed, linear, prevalence, association
  )
  
  # Initializing objects to be used in investigation
  M.auc <- NULL
  M.pr <- NULL
  M.spread <- NULL
  M.cal.in.large <- NULL 
  M.cal.slope <- NULL 
  M.cal.Eavg <- NULL 
  M.cal.ICI <- NULL
  
  for (j in 1:repeats) {
  
  CV.Datasets <- CV.10Folding(Data$Full.Data) # Create the 10 folds
  
  for(M in M.vec) {   
    cal_in_large <- NULL 
    cal_slope <- NULL 
    cal_Eavg <- NULL 
    cal_ICI <-NULL
    spread <- NULL
    AUROC.list <- vector(mode = "list", length = K) 
    AUPRC.list <- vector(mode = "list", length = K) 
    
    for(k in 1:K) { 
      # Calculate the similarity between each index patient and all of the patients in the training set  
      train <- as.data.frame(CV.Datasets[[k]][1]) 
      train <- as.matrix(train[,-c(1,p+2)])
      test <- as.data.frame(CV.Datasets[[k]][2]) 
      test <- as.matrix(test[,-c(1,p+2)])
      
      similarity <- SimilarityFun(train, test)   # similarity matrix
      similarity <- as.data.frame(cbind(as.data.frame(CV.Datasets[[k]][1])$patient.index, similarity)) # final similarity matrix with patient                                                                                                               indices
      test.number <- nrow(as.data.frame(CV.Datasets[[k]][2]))
      pred.vec <- NULL
      
      ## Modelling
      # Logistic Regression 
      
      pred.vec <- GLM.Pred(CV.Datasets[[k]][1], CV.Datasets[[k]][2], test.number, similarity, M)
      
      ## Calculate AUROC 
      
      test <- as.data.frame(CV.Datasets[[k]][2]) 
      df.glm <- data.frame(pred.vec, test$outcome) #dataframe with probability of being classified as 1 and the observed values 
      
      AUROC.list[[k]] <- roc.curve(scores.class0=df.glm[df.glm$test.outcome=="1",]$pred.vec,
                                   scores.class1=df.glm[df.glm$test.outcome=="0",]$pred.vec, curve=T)  
      
      ## Calculate AUPRC
      AUPRC.list[[k]] <- pr.curve(scores.class0=df.glm[df.glm$test.outcome=="1",]$pred.vec,
                                  scores.class1=df.glm[df.glm$test.outcome=="0",]$pred.vec, curve=T)
      
      
      ## Calculate Calibration-in-the-Large 
      
      cal_in_large[k] <- abs(mean(test$outcome) - mean(pred.vec))
      
      Cal_Stats <- as.data.frame(t(val.prob(pred.vec, test$outcome, pl = FALSE)))
      
      ## Calculate calibration slope
      cal_slope[k] <- Cal_Stats$Slope
      
      ## Calculate ICI 
      
      loess.calibrate <- loess(test$outcome ~ pred.vec, span = 0.85)
      P.calibrate <- predict(loess.calibrate, newdata = pred.vec)
      
      cal_ICI[k] <- mean(abs(P.calibrate - pred.vec))  
      
      ## Calculate Spread 
      
      spread[k] <- mean(pred.vec*(1-pred.vec))
      
      print(paste("k=", k, "done"))
    } # end of k-counter for the cross validated datasets
    
    auc.vec <- c(AUROC.list[[1]][2], AUROC.list[[2]][2], AUROC.list[[3]][2], AUROC.list[[4]][2], AUROC.list[[5]][2],
                 AUROC.list[[6]][2], AUROC.list[[7]][2], AUROC.list[[8]][2], AUROC.list[[9]][2], AUROC.list[[10]][2]) 
    avg.AUC <- mean(as.numeric(auc.vec)) 
    
    pr.vec <- c(AUPRC.list[[1]][2], AUPRC.list[[2]][2], AUPRC.list[[3]][2], AUPRC.list[[4]][2], AUPRC.list[[5]][2],
                AUPRC.list[[6]][2], AUPRC.list[[7]][2], AUPRC.list[[8]][2], AUPRC.list[[9]][2], AUPRC.list[[10]][2])  
    avg.pr <- mean(as.numeric(pr.vec)) 
    
    avg.cal.in.large <- mean(cal_in_large) 
    avg.cal.slope <- mean(cal_slope) 
    avg.cal.ICI <-  mean(cal_ICI) 
    avg.spread <- mean(spread)
    
    M.auc <- rbind(M.auc, c(M, avg.AUC))
    M.pr <- rbind(M.pr, c(M, avg.pr)) 
    M.spread <- rbind(M.spread, avg.spread)
    M.cal.in.large <- rbind(M.cal.in.large, c(M, avg.cal.in.large))  
    M.cal.slope <- rbind(M.cal.slope, c(M, avg.cal.slope))
    M.cal.ICI <- rbind(M.cal.ICI, c(M, avg.cal.ICI))
    
    print(paste("M=", M, "done"))
  } # end of M-counter for the number of similar patients considered  
  print(paste(j, "repeats done"))
  } # end of j-counter for 20 repeats
  
  list(
    seed = seed,
    CITL = M.cal.in.large,
    Slope = M.cal.slope,
    ICI = M.cal.ICI,
    AUROC = M.auc,
    AUPRC = M.pr, 
    Spread = M.spread
  )
  }

#################################### Functions used in data analysis
## Investigation relationship between M and measures of performance in the data analysis 
dataAnalysisInvestigation <- function(seed) {
  
  print(paste("Seed = ", seed))
  set.seed(seed)
  
  ## Split the data up into the training/testing and validation sets
  train.test.index <- sample(1:n, .8*n)        # specify that I am taking a random 50% sample of numbers between 1:n
  data_train <- data[train.test.index, ]       # the indices corresponding to 50% of the data are the indices of the patients that will be used                                                   
                                               # in the training/testing - note that this dataframe does not include the output 
  
  # Initializing objects to be used in investigation
  M.pr <- NULL
  M.spread <- NULL
  M.cal.in.large <- NULL 
  M.cal.slope <- NULL 
  M.cal.ICI <- NULL
  
  for(j in 1:repeats) {
    
    CV.Datasets <- CV.10Stratified(data_train) # Create the 5 (or 10) folds
    
    for(M in M.vec) {
      
      cal_in_large <- NULL 
      cal_slope <- NULL 
      cal_ICI <-NULL
      spread <- NULL
      AUPRC.list <- vector(mode = "list", length = K) 
      
      for(k in 1:K) {
        # Calculate the similarity between each index patient and all of the patients in the training set  
        
        train <- as.data.frame(CV.Datasets[[k]][1])
        train <- as.matrix(train[,-c(1,p+2)])
        test <- as.data.frame(CV.Datasets[[k]][2])
        test <- as.matrix(test[,-c(1,p+2)])
        
        similarity <- SimilarityFun(train, test)   # similarity matrix
        similarity <- as.data.frame(cbind(as.data.frame(CV.Datasets[[k]][1])$patient.index, similarity)) # final similarity matrix with patient indices 
        
        
        test.number <- nrow(as.data.frame(CV.Datasets[[k]][2])) # number of patients in the test set
        pred.vec <- NA # this is where the predictions, given the model, will be stored
        
        
        ## Modelling
        # Logistic Regression 
        
        pred.vec <- GLM.Pred(CV.Datasets[[k]][1], CV.Datasets[[k]][2], test.number, similarity, M)
        
        ## Calculate AUROC 
        
        test <- as.data.frame(CV.Datasets[[k]][2]) 
        df.glm <- data.frame(pred.vec, test$outcome) #dataframe with probability of being classified as 1 and the observed values 
        
        ## Calculate AUPRC
        AUPRC.list[[k]] <- pr.curve(scores.class0=df.glm[df.glm$test.outcome=="1",]$pred.vec,
                                    scores.class1=df.glm[df.glm$test.outcome=="0",]$pred.vec, curve=T)
        
        
        ## Calculate Calibration-in-the-Large 
        
        cal_in_large[k] <- abs(mean(test$outcome) - mean(pred.vec))
        
        Cal_Stats <- as.data.frame(t(val.prob(pred.vec, test$outcome, pl = FALSE)))
        
        ## Calculate calibration slope
        cal_slope[k] <- Cal_Stats$Slope
        
        ## Calculate ICI 
        
        loess.calibrate <- loess(test$outcome ~ pred.vec, span = 0.85)
        P.calibrate <- predict(loess.calibrate, newdata = pred.vec)
        
        cal_ICI[k] <- mean(abs(P.calibrate - pred.vec))  
        
        ## Calculate Spread 
        
        spread[k] <- mean(pred.vec*(1-pred.vec))
        
        print(paste("k=", k, "complete"))
        
      } # end of k-counter for all CV datasets
      
      pr.vec <- c(AUPRC.list[[1]][2], AUPRC.list[[2]][2], AUPRC.list[[3]][2], AUPRC.list[[4]][2], AUPRC.list[[5]][2],
                  AUPRC.list[[6]][2], AUPRC.list[[7]][2], AUPRC.list[[8]][2], AUPRC.list[[9]][2], AUPRC.list[[10]][2]) 
      avg.pr <- mean(as.numeric(pr.vec)) 
      
      avg.cal.in.large <- mean(cal_in_large) 
      avg.cal.slope <- mean(cal_slope) 
      avg.cal.ICI <-  mean(cal_ICI) 
      avg.spread <- mean(spread)
      
      M.pr <- rbind(M.pr, c(M, avg.pr)) 
      M.spread <- rbind(M.spread, c(M, avg.spread))
      M.cal.in.large <- rbind(M.cal.in.large, c(M, avg.cal.in.large))  
      M.cal.slope <- rbind(M.cal.slope, c(M, avg.cal.slope))
      M.cal.ICI <- rbind(M.cal.ICI, c(M, avg.cal.ICI))
      
      print(paste("M=", M, "complete"))
    } # end of M-counter for the number of similar patients considered  
    print(paste("repeat=", j, "complete"))
  } # end of j-counter for 20 repeats
  
  list(
    seed = seed,
    CITL = M.cal.in.large,
    Slope = M.cal.slope,
    ICI = M.cal.ICI,
    AUPRC = M.pr, 
    Spread = M.spread
  )
  
} 

# Applying the algorithm to the real dataset (eICU)  
dataAnalysisFun <- function(alpha.vec) {
  
  set.seed(seed)
  
  for(j in 1:repeats) {
    
    CV.Datasets <- CV.10Stratified(data_train) # Create the 5 (or 10) folds
    
    for(M in M.vec) {
      
      for(k in 1:K) {
        # Calculate the similarity between each index patient and all of the patients in the training set  
        
        train <- as.data.frame(CV.Datasets[[k]][1])
        train <- as.matrix(train[,-c(1,p+2)])
        test <- as.data.frame(CV.Datasets[[k]][2])
        test <- as.matrix(test[,-c(1,p+2)])
        
        similarity <- SimilarityFun(train, test)   # similarity matrix
        similarity <- as.data.frame(cbind(as.data.frame(CV.Datasets[[k]][1])$patient.index, similarity)) # final similarity matrix with patient indices 
        
        
        test.number <- nrow(as.data.frame(CV.Datasets[[k]][2])) # number of patients in the test set
        pred.vec <- NA # this is where the predictions, given the model, will be stored
        
        
        ## Modelling
        # Logistic Regression 
        
        pred.vec <- GLM.Pred(CV.Datasets[[k]][1], CV.Datasets[[k]][2], test.number, similarity, M)
        
        ## Loss Calculation 
        test <-  as.data.frame(CV.Datasets[[k]][2])
        
        # Calculate the mixture loss and store it in a vector 
        loess.calibrate <- loess(test$outcome ~ pred.vec)
        P.calibrate     <- predict(loess.calibrate, newdata = pred.vec)
        
        my.loss[k] <- ((alpha.vec)/test.number)*sum(abs(P.calibrate - pred.vec))  + ((1-alpha.vec)/test.number)*sum((pred.vec*(1-pred.vec)))
        
      } # end of k-counter for all CV datasets
      
      # Take the average of the 5 cross validated losses (objective function)
      cv.my.loss <- mean(my.loss)
      
      # Make points to plot later
      M.and.loss <- rbind(M.and.loss, c(M, cv.my.loss))
      
      print(paste("M=", M, "complete"))
    } # end of M-counter for the number of similar patients considered  
    print(paste("repeat=", j, "complete"))
  } # end of j-counter for 20 repeats
  ### end of entire for loop 
  
  return(M.and.loss)
  
}

## Function used for validation
valFun <- function(seed) { 
  
  set.seed(seed)
  
  # Generate Data  
  data <- read.csv("Data_Cardiac.csv")  
  
  train.test.index <- sample(1:n, .8*n)        # specify that I am taking a random 50% sample of numbers between 1:n
  data_train <- data[train.test.index, ]       # the indices corresponding to 50% of the data are the indices of the patients that will be used                                                   in the training/testing - note that this dataframe does not include the output 
  data_val <- data[-train.test.index, ]             # the remaining patients will be used in the validation set
  
  val <- data_val  
  
  M <- ceiling(M_prop*0.8*dim(val)[1])
  
  boot.out_CITL <- bcajack_mine(x = val, B=1000, func = BCaBoot_CITL, p, M, m = 40)
  boot.out_Slope <- bcajack_mine(x = val, B=1000, func = BCaBoot_Slope, p, M, m = 40) 
  boot.out_ICI <- bcajack_mine(x = val, B=1000, func = BCaBoot_ICI, p, M, m = 40) 
  boot.out_AUROC <- bcajack_mine(x = val, B=1000, func = BCaBoot_AUROC, p, M, m = 40) 
  boot.out_AUPRC <- bcajack_mine(x = val, B=1000, func = BCaBoot_AUPRC, p, M, m = 40) 
  boot.out_Spread <- bcajack_mine(x = val, B=1000, func = BCaBoot_Spread, p, M, m = 40)
  
  boot.out <- list("CITL" = boot.out_CITL, "Slope" = boot.out_Slope, "ICI" = boot.out_ICI, 
                   "AUROC" = boot.out_AUROC, "AUPRC" = boot.out_AUPRC, "Spread" = boot.out_Spread)
  
  return(boot.out)
  
}