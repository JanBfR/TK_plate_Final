#Input: A fitted model
# Output: named vector
# -parameter estimates
# -weight coefficient
# AIC
# BIC
# RMSE

eval <- function(fit){
  coefs <- coef(fit)
  sigma <- fit$sigma
  aic <- round(AIC(fit),1)
  bic <- round(BIC(fit),1)
  rmse <- sqrt(mean(resid(fit)^2))
  
  return(c(coefs, sigma=sigma,aic=aic,bic=bic,rmse=rmse))
}