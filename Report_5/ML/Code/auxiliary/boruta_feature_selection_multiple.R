# A function which takes the training set and runs boruta multiple times, with different seeds

########################################################################################################
#### Old
# The it makes the final selection of all features which were selected in at least 80% of the runs.
########################################################################################################

# New: Output the features in a list


# Input: -training set
#        -a vector of random seeds


boruta_feature_selection_multiple <- function(train_set, seeds = 0){
  source("auxiliary\\feat_select_boruta.R")
  
  predictors_per_run_list <- lapply(seeds, feat_select_boruta, train_set = train_set)
  
  if(length(seeds) == 1){
    predictors_per_run_list <- unlist(predictors_per_run_list)
  }
  return(predictors_per_run_list)
  
  
  
   
  # Old
  # predictors_per_run_vec <-unlist(predictors_per_run_list)
  # occurences <- table(predictors_per_run_vec)
  # 
  # final_selection <- occurences[occurences/length(seeds) >= 0.8]
  # return(names(final_selection))
}