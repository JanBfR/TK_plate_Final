# Runs training multiple times, using different seeds each time
# Redundant actually

train_multiple <- function(train_data, test_data, predictors, algorithm, seeds){
  library("doParallel")
  
  source("train_single_iteration.R")
  source("auxiliary/evaluation_metrics.R")
  source("auxiliary/fold_error.R")
  
  c1 <- makePSOCKcluster(3)
  registerDoParallel(c1)
  # print(train_data)
  # print(test_data)
  predictions <- lapply(X = seeds, FUN = train_single_iteration, train_data = train_data, test_data = test_data, predictors = predictors, algorithm = algorithm)
  ############ SHOOULD also add evaluatios metrics like rmse, fold error ,r2####################### (but not a priority)
  # R2 no bueno for non-linear methods
  
  stopCluster(c1)
  
  # Calculate average predictions
  pred_unlist <- unlist(predictions,recursive = F)
  
  # Train
  train_predictions <- pred_unlist[names(pred_unlist) == "p_train"]
  pred_mean_train <- rowMeans(sapply(train_predictions,unlist))
  
  # Test
  test_predictions <- pred_unlist[names(pred_unlist) == "p_test"]
  pred_mean_test <- rowMeans(sapply(test_predictions,unlist))
  
  obs_vs_pred <- data.frame(chemical = test_data$chemical, CL_obs = test_data$logCL, CL_pred = pred_mean_test)
  obs_vs_pred$abs_err <- abs(obs_vs_pred$CL_pred - obs_vs_pred$CL_obs)

  
  # Calculate average RMSE,R2
  # Train
  metrics_train <- evaluation_metrics(obs = train_data$logCL, pred = pred_mean_train)
  print(paste0("Train results ", algorithm))
  print(paste0("n = ", nrow(train_data)))
  print("RMSE:")
  print(round(metrics_train$RMSE,2))
  print("R2:")
  print(round(metrics_train$R2,2))
  
  
  #Test 
  metrics_test <- evaluation_metrics(obs = test_data$logCL, pred = pred_mean_test)

  print(paste0("Test results ", algorithm))
  print(paste0("n = ", nrow(test_data)))
  print("RMSE:")
  print(round(metrics_test$RMSE,2))
  print("R2:")
  print(round(metrics_test$R2,2))
  
  # Fold error
  fold_error_avg <- fold_error(pred = pred_mean_test, obs = test_data$logCL)
  print("Fold error:")
  print(fold_error_avg)
  
  obs_vs_pred$outside_fold2 <-  fold_error_avg$outside_fold2
  obs_vs_pred$outside_fold3 <-  fold_error_avg$outside_fold3
  
  
  return(list(predictions = predictions, 
              pred_mean_train = pred_mean_train,
              pred_mean_test = pred_mean_test,
              obs_vs_pred = obs_vs_pred,
              metrics_test = metrics_test,
              fold_error_avg = fold_error_avg,
              metrics_train = metrics_train))
}
