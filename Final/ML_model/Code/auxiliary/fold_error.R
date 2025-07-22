fold_error <- function(pred, obs){
  
  # Convert back from log10
  pred10 <- 10^pred
  obs10 <- 10^obs
  
  error <- pmax(abs(pred10/obs10),abs(obs10/pred10)) #wang19


  max_error <- max(error)
  nfold2 <- sum(error >= 2 & error < 3)
  nfold3 <- sum(error >= 3 & error < 10)
  nfold10 <- sum(error >= 10)
  
  nfold5 <- sum(error >= 5)
  
  fold2 <- error >= 2 & error < 3
  fold3 <- error >= 3 & error < 10
  fold10 <- error >= 10
  
  fold5 <- error >= 5
  
  fold2 <- fold2[fold2 == T]
  fold3 <- fold3[fold3 == T]
  fold10 <- fold10[fold10 == T]

  fold5 <- fold5[fold5 == T]
  
  outside_fold2 <- error >= 2
  # outside_fold3 <- error >= 3
  
  # how many fold errors < 2
  n <- length(obs)
  percentage_fold2 <- (n - (nfold2 + nfold3 + nfold10))/n * 100
  
  # how many fold errors >= 2 & < 3
  percentage_fold3 <- (n - (nfold3 + nfold10))/n * 100
  
  # how many fold errors >= 3 & < 10
  percentage_fold10 <- (n - (nfold10))/n * 100
  
  
  percentage_fold5 <- (n - (nfold5))/n * 100
  
  
  # Average fold error
  avg_fold_error <- 10^(sum(log10(abs(pred10/obs10)))/length(pred)) 
  abs_avg_fold_error <- 10^(sum(abs(log10(pred10/obs10)))/length(pred)) 
  abs_median_fold_error <- 10^(median(abs(log10(pred10/obs10))))
  
  
  fold_errors <- data.frame(
    max_error = round(max_error,2),
    nfold2 = nfold2,
    nfold3 = nfold3,
    nfold5 = nfold5,
    nfold10 = nfold10,
    percentage_fold2 = round(percentage_fold2,2),
    percentage_fold3 = round(percentage_fold3,2),
    percentage_fold5 = round(percentage_fold5,2),
    percentage_fold10 = round(percentage_fold10,2),
    
    # avg_fold_error = round(avg_fold_error,2),
    abs_avg_fold_error = round(abs_avg_fold_error,2),
    abs_median_fold_error = round(abs_median_fold_error,2) 
  )
  

  
  return(list(fold_errors = fold_errors, 
              outside_fold2 = outside_fold2, 
              # outside_fold3 = outside_fold3,
              fold2 = fold2, 
              fold3 = fold3,
              fold5 = fold5,
              fold10 = fold10))
}