# Filter unnecessary molecular descriptors

# change how correlated descriptors are removed: stepwise, see comesana22
# https://stackoverflow.com/questions/18275639/remove-highly-correlated-variables

fun_mol_descr_remov <- function(mol_descriptors){
  library("caret")
  
  # Remove mo? with na values
  col_na <- colSums(is.na(mol_descriptors))>0
  sum(col_na)
  mol_descriptors <- mol_descriptors[,!col_na]
  mol_descriptors
  
  # Remove features of MORDRED class "Autocorrelation" (Comesana22)
  auto_corr_class <- c("ATS|AATS|ATSC|AATSC|MATS|GATS")
  indx_auto <- grep(auto_corr_class, colnames(mol_descriptors))
  mol_desc_no_auto <- mol_descriptors[-indx_auto]
  
  # mol_desc_no_auto <- mol_descriptors
  
  # Remove low-variance predictors
  nzv <- nearZeroVar(mol_desc_no_auto, saveMetrics = TRUE)

  mol_desc_var <- mol_desc_no_auto[,!nzv$nzv]

  # Remove descriptors with < 5% non-zero entries
  non_zero_perc <- colSums(mol_desc_var != 0, na.rm = T)/nrow(mol_desc_var)
  mol_desc_non_zero <-  mol_desc_var[,non_zero_perc>=0.05]
  
  
  
  
  # # #### OLD
  # # Correlated predictors
  # pred_cor <-  cor(mol_desc_non_zero, method = "spearman")
  # 
  # # Number of highly corr predictors
  # highCorr <- sum(abs(pred_cor[upper.tri(pred_cor)]) > .85)
  # # Removal of those
  # highlyCorDescr <- findCorrelation(pred_cor, cutoff = .85)
  # mol_desc_low_cor <- mol_desc_non_zero[,-highlyCorDescr]
  # ####
  
  # # Correlated predictors
  # tmp_cor <- cor(mol_desc_non_zero, method = "spearman")
  # tmp_cor[upper.tri(tmp_cor)] <- 0
  # diag(tmp_cor) <- 0
  # 
  # mol_desc_low_cor <- 
  #   mol_desc_non_zero[, apply(tmp_cor, 2, function(x) all(abs(x) <= 0.85, na.rm = TRUE))]

  
  # Corr remov procedure comesana22
  tmp_cor_df <- mol_desc_non_zero
  feats <- c()
  number_of_correlations = T
  correlation = 0.7



  while(number_of_correlations){
    tmp_cor <- cor(tmp_cor_df, method = "spearman")

    n_corr <- colSums(abs(tmp_cor) > correlation)# Find out how with how many other desc a desc is correlated with¨

    number_of_correlations = n_corr[which.max(n_corr)][1] > 1 # Keep running as long this is true, more than this is superfluous

    most_corr <- names(n_corr[which.max(n_corr)][1])# Get the name of the one with the most correlations, taking the first entry if multiple (Mordred order)
    feats <- c(feats, most_corr) # Add to feature set
    # Find the descriptor correlated to most_corr
    tmp_most_corr_col <- tmp_cor[,most_corr]
    non_corr_desc <- names(tmp_most_corr_col[abs(tmp_most_corr_col) < correlation]) # Only leave the desc which don't have corr (the chosen desc is automatically removed here)
    tmp_cor_df <- tmp_cor_df[,non_corr_desc] # Start the process anew
  }
  # Add the rest of the descriptors to the final features
  feats <- unique(c(feats, names(tmp_cor_df)))

  ##########################################################################################
  mol_descriptors_curated <- mol_desc_non_zero[,feats]

  
  return(mol_descriptors_curated)
}