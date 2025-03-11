# log regression for allometric scaling


log_regr_allometric <- function(data, newdata){
  library("tidyverse")
  
  source("auxiliary\\evaluation_metrics.R")
  # Regression
  models <- lapply(split(data, data$Compound), 'lm', formula = logCL ~ logBW)
  pred  <- mapply('predict', models, split(newdata, list(newdata$Compound)))
  
  #### Performance evaluation ####
  # Put together a df such that everything matches
  
  pred_df <- data.frame(as.list(pred), stringsAsFactors = F)
  pred_df <- setNames(stack(pred_df)[2:1], c('Compound','CL_pred')) 
  pred_df$Compound <- gsub("\\..*","",pred_df$Compound) # Rename compounds such that it matches dataset
  
  obs_df <- newdata[c("Compound","logCL")]
  obs_df <- setNames(obs_df, c("Compound",'CL_obs')) 
  
  obs_pred_df <- merge(obs_df, pred_df, by = "Compound")

  metrics <- evaluation_metrics(obs = obs_pred_df$CL_obs, pred = obs_pred_df$CL_pred)
  
  # Calculate adjR2
  AdjR2 <- data %>%
    split(.$Compound) %>%
    map(~lm(logCL ~ logBW, data = .)) %>%
    map(summary) %>%
    map_dbl("adj.r.squared")
  
  
  output <- list(
    obs_vs_pred = obs_pred_df,
    RMSE = metrics$RMSE,
    R2 = metrics$R2,
    AdjR2 = AdjR2
  )
}