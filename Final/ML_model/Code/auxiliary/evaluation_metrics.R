# A function that takes observed and predicted values and returns RMSE and R2

evaluation_metrics <- function(obs, pred){
  
  
  # helper variables
  obs_bar <- mean(obs)

  SSres <- sum((obs - pred)^2)
  SStot <- sum((obs - obs_bar)^2)

  # Calculate RMSE
  RMSE <- sqrt(SSres/length(obs))

  # Calculate R2
  R2 <- 1 - SSres/SStot


  # stats <- caret::postResample(pred, obs)
  # RMSE <- stats['RMSE']
  # R2 <- stats['Rsquared']
  
  return(list(RMSE = RMSE, R2 = R2))
}