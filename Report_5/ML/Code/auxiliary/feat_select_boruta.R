# Boruta feature selection

feat_select_boruta <- function(train_set, seed = 0){
  library("Boruta")
  
  source("auxiliary\\boruta_importances.R")
  
  
  set.seed(seed)
  
  boruta_res <- Boruta(logCL~., data = train_set, doTrace = 0, maxRuns = 200)
  
  # Handle tentative features
  # boruta_res_w_tent <- TentativeRoughFix(boruta_res)
  
  # Final selection of feats
  boruta_feats <- getSelectedAttributes(boruta_res, withTentative = F)
   
  # Boruta does not automatically add backticks to features with special characters
  # Need to change that:
  ind_spec_char <- grepl("-",boruta_feats)  # Find feats with special characters
  boruta_feats[ind_spec_char] <- paste0("`",  boruta_feats[ind_spec_char], "`")
  
  
  # Plot importances
  boruta_plot <- boruta_importances(boruta_res)
  # if(!is.null(boruta_res_w_tent)){
  # boruta_res_w_tent_plot <- boruta_importances(boruta_res_w_tent)
  # }
  boruta_plot
  # boruta_res_w_tent_plot

  return(list(boruta_feats))
  
}