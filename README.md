This GitHub repository contains the code to run both the simulation studies and the data analysis in our manuscript, *"A General Mixture Loss Function to Optimize a Personalized Predictive Model".* The data used in the data analysis is from the eICU collaborative research database. To access this data, please see <https://eicu-crd.mit.edu/>.

Here, we describe each R file. Functions.R contains all the functions used for the project. PSM.cpp is C++ code to calculate the similarity matrix in a more efficient way than just using base R. Both of these files need to be loaded before running any of the other R files.

To conduct the simulation studies, we used three R files: InvestigationParallel-LinModTwenty.R, Main_Parallel.R, and ValidationScript.R. The Investigation file was used for the simulation described in Section 3.2 of the manuscript where we are investigation the relationship between the size of subpopulation, $M$, and various measures of performance. We apply our algorithm (as described in Section 3.3 of the manuscript) using Main_Parallel.R and ValidationScript.R, where the former is the training/testing step and the latter is the validation step. We note that these scripts use parallelization via mclapply().

To conduct the data analysis, we use the CardiacInvestigationParallel.R and dataAnalysisCardiac.R to do the investigation between $M$ and the various performance measures, and to apply our algorithm, respectively. We use ValidationScript.R to validate the personalized predictive models.

Finally, Plotting-Investigation.R is the script showing how we created the plots for this manuscript.
