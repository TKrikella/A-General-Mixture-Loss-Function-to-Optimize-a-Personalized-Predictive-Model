# List of 10 lists, each list represents a different seed
# Each of the 10 lists consists of 7 lists: the first is seed, and the next 6 are dataframes which have 2 rows: M value, and value of performance 
# The 6 perforrmance measures are as follows: CITL, Calibration Slope, ICI, AUROC, AUPRC, and Spread 
# In the M-Value column, each M value will repeat 20 times because I conducted 20 repeated 10-fold cross validation 
# I want to take the average of the performance measures across each M, then plot the relationship between M and the performance measure  
# I want to do this for just one seed, but then present the Monte Carlo Simulation Error in the caption of the figure when I put it on latex? Or maybe I can put it right in the plot? 
# I need to figure out how to clean the dataset to get the correct form to start plotting
# This is the code I have to plot (ignore the name of the list I am assigning to the different variables - this will be changed later): 

Seed819 <- `CardiacInvestigationParallel`[[1]]

M.cal.in.large <- as.data.frame(Seed819[[2]])
M.cal.slope <- as.data.frame(Seed819[[3]])
M.ICI <- as.data.frame(Seed819[[4]])
M.auc <- as.data.frame(Seed819[[5]])
M.pr <- as.data.frame(Seed819[[6]])  
M.spread <- as.data.frame(Seed819[[7]]) 

colnames(M.auc) <- c("M", "value")
colnames(M.pr)  <- c("M", "value") 
colnames(M.spread) <- c("M", "value")
colnames(M.cal.in.large) <- c("M", "value")
colnames(M.cal.slope) <- c("M", "value")
colnames(M.ICI) <- c("M", "value") 

M.auc.mean <- aggregate(value ~ M, data = M.auc, FUN = mean)
M.pr.mean  <- aggregate(value ~ M, data = M.pr, FUN = mean)
M.cal.in.large.mean <- aggregate(value ~ M, data = M.cal.in.large, FUN = mean)
M.cal.slope.mean <- aggregate(value ~ M, data = M.cal.slope, FUN = mean)
M.ICI.mean <- aggregate(value ~ M, data = M.ICI, FUN = mean)
M.spread.mean <- aggregate(value ~ M, data = M.spread, FUN = mean)

library(ggplot2)

ggplot(M.auc.mean, aes(x = M, y = value)) +
  geom_point(color = "firebrick") +
  xlim(c(0, 10000)) +
  xlab("Size of subpopulation (M)") +
  ylab("AUROC") +
  ggtitle("AUROC as a function of M") +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.line = element_line(),
        axis.ticks = element_line())


ggplot(M.cal.in.large.mean, aes(x = M, y = value)) +
  geom_point(color = "steelblue4") +
  xlim(c(0, 10000)) +
  xlab("Size of subpopulation (M)") +
  ylab("Calibration-in-the-Large") +
  ggtitle("CITL as a function of M") +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.line = element_line(),
        axis.ticks = element_line())

ggplot(M.cal.slope.mean, aes(x = M, y = value)) +
  geom_point(color = "seagreen") +
  xlim(c(0, 4000)) +
  xlab("Size of subpopulation (M)") +
  ylab("Calibration Slope") +
  ggtitle("Calibration slope as a function of M") +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.line = element_line(),
        axis.ticks = element_line()) + 
  geom_hline(yintercept=1, linetype="dashed", color = "red")

ggplot(M.ICI.mean, aes(x = M, y = value)) +
  geom_point(color = "#fdae61") +
  xlim(c(0, 4000)) +
  xlab("Size of subpopulation (M)") +
  ylab("ICI") +
  ggtitle("ICI as a function of M") +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.line = element_line(),
        axis.ticks = element_line())

ggplot(M.pr.mean, aes(x = M, y = value)) +
  geom_point(color = "purple") +
  xlim(c(0, 10000)) +
  xlab("Size of subpopulation (M)") +
  ylab("AUPRC") +
  ggtitle("AUPRC as a function of M") +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.line = element_line(),
        axis.ticks = element_line())

ggplot(M.spread.mean, aes(x = M, y = value)) +
  geom_point(color = "saddlebrown") +
  xlim(c(0, 4000)) +
  xlab("Size of subpopulation (M)") +
  ylab("Lack of Spread") +
  ggtitle("Lack of Spread as a function of M") +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.line = element_line(),
        axis.ticks = element_line())


library(dplyr)

# compute MCSE for AUROC
# Step 1: extract AUROC dataframes from all seeds
auroc_list <- lapply(`CardiacInvestigationParallel`, function(x) x[[5]]) 

# Step 2: for each seed, compute the mean across the 20 repeated CV for each M
auroc_means_list <- lapply(auroc_list, function(df) {
  df <- as.data.frame(df)       # <-- convert matrix to data frame
  colnames(df) <- c("M", "value")  # name the columns
  df %>%
    group_by(M) %>%
    summarise(mean_value = mean(value))
})

# Step 3: combine into one dataframe where each column is a seed
all_M <- sort(unique(auroc_means_list[[1]]$M))  
auroc_matrix <- sapply(auroc_means_list, function(df) df$mean_value)

# Step 4: compute MCSE across seeds for each M
MCSE <- apply(auroc_matrix, 1, function(x) sd(x) / sqrt(length(x)))

# Step 5: make final dataframe for plotting with mean AUROC across seeds
mean_auroc <- rowMeans(auroc_matrix)
auroc_plot_df <- data.frame(M = all_M, mean_AUROC = mean_auroc, MCSE = MCSE)

# compute MCSE for AUPRC
# Step 1: extract AUPRC dataframes from all seeds
auprc_list <- lapply(`CardiacInvestigationParallel`, function(x) x[[5]]) 

# Step 2: for each seed, compute the mean across the 20 repeated CV for each M
auprc_means_list <- lapply(auprc_list, function(df) {
  df <- as.data.frame(df)       # <-- convert matrix to data frame
  colnames(df) <- c("M", "value")  # name the columns
  df %>%
    group_by(M) %>%
    summarise(mean_value = mean(value))
})

# Step 3: combine into one dataframe where each column is a seed
all_M <- sort(unique(auprc_means_list[[1]]$M))  
auprc_matrix <- sapply(auprc_means_list, function(df) df$mean_value)

# Step 4: compute MCSE across seeds for each M
MCSE <- apply(auprc_matrix, 1, function(x) sd(x) / sqrt(length(x)))

# Step 5: make final dataframe for plotting with mean AUROC across seeds
mean_auprc <- rowMeans(auprc_matrix)
auprc_plot_df <- data.frame(M = all_M, mean_AUPRC = mean_auprc, MCSE = MCSE)

# compute MCSE for CITL
# Step 1: extract CITL dataframes from all seeds
citl_list <- lapply(`CardiacInvestigationParallel`, function(x) x[[2]]) 

# Step 2: for each seed, compute the mean across the 20 repeated CV for each M
citl_means_list <- lapply(citl_list, function(df) {
  df <- as.data.frame(df)       # <-- convert matrix to data frame
  colnames(df) <- c("M", "value")  # name the columns
  df %>%
    group_by(M) %>%
    summarise(mean_value = mean(value))
})

# Step 3: combine into one dataframe where each column is a seed
all_M <- sort(unique(citl_means_list[[1]]$M))  
citl_matrix <- sapply(citl_means_list, function(df) df$mean_value)

# Step 4: compute MCSE across seeds for each M
MCSE <- apply(citl_matrix, 1, function(x) sd(x) / sqrt(length(x)))

# Step 5: make final dataframe for plotting with mean AUROC across seeds
mean_citl <- rowMeans(citl_matrix)
citl_plot_df <- data.frame(M = all_M, mean_CITL = mean_citl, MCSE = MCSE)

# compute MCSE for Cal Slope
# Step 1: extract slope dataframes from all seeds
slope_list <- lapply(`CardiacInvestigationParallel`, function(x) x[[3]]) 

# Step 2: for each seed, compute the mean across the 20 repeated CV for each M
slope_means_list <- lapply(slope_list, function(df) {
  df <- as.data.frame(df)       # <-- convert matrix to data frame
  colnames(df) <- c("M", "value")  # name the columns
  df %>%
    group_by(M) %>%
    summarise(mean_value = mean(value))
})

# Step 3: combine into one dataframe where each column is a seed
all_M <- sort(unique(slope_means_list[[1]]$M))  
slope_matrix <- sapply(slope_means_list, function(df) df$mean_value)

# Step 4: compute MCSE across seeds for each M
MCSE <- apply(slope_matrix, 1, function(x) sd(x) / sqrt(length(x)))

# Step 5: make final dataframe for plotting with mean AUROC across seeds
mean_slope <- rowMeans(slope_matrix)
slope_plot_df <- data.frame(M = all_M, mean_slope = mean_slope, MCSE = MCSE)

# compute MCSE for ICI
# Step 1: extract slope dataframes from all seeds
ici_list <- lapply(`CardiacInvestigationParallel`, function(x) x[[4]]) 

# Step 2: for each seed, compute the mean across the 20 repeated CV for each M
ici_means_list <- lapply(ici_list, function(df) {
  df <- as.data.frame(df)       # <-- convert matrix to data frame
  colnames(df) <- c("M", "value")  # name the columns
  df %>%
    group_by(M) %>%
    summarise(mean_value = mean(value))
})

# Step 3: combine into one dataframe where each column is a seed
all_M <- sort(unique(ici_means_list[[1]]$M))  
ici_matrix <- sapply(ici_means_list, function(df) df$mean_value)

# Step 4: compute MCSE across seeds for each M
MCSE <- apply(ici_matrix, 1, function(x) sd(x) / sqrt(length(x)))

# Step 5: make final dataframe for plotting with mean AUROC across seeds
mean_ici <- rowMeans(ici_matrix)
ici_plot_df <- data.frame(M = all_M, mean_ICI = mean_ici, MCSE = MCSE)

# compute MCSE for Spread
# Step 1: extract slope dataframes from all seeds
spread_list <- lapply(`CardiacInvestigationParallel`, function(x) x[[6]]) 

# Step 2: for each seed, compute the mean across the 20 repeated CV for each M
spread_means_list <- lapply(spread_list, function(df) {
  df <- as.data.frame(df)       # <-- convert matrix to data frame
  colnames(df) <- c("M", "value")  # name the columns
  df %>%
    group_by(M) %>%
    summarise(mean_value = mean(value))
})

# Step 3: combine into one dataframe where each column is a seed
all_M <- sort(unique(spread_means_list[[1]]$M))  
spread_matrix <- sapply(spread_means_list, function(df) df$mean_value)

# Step 4: compute MCSE across seeds for each M
MCSE <- apply(spread_matrix, 1, function(x) sd(x) / sqrt(length(x)))

# Step 5: make final dataframe for plotting with mean AUROC across seeds
mean_spread <- rowMeans(spread_matrix)
spread_plot_df <- data.frame(M = all_M, mean_spread = mean_spread, MCSE = MCSE)

