# Training

train_single_iteration <- function(train_data, test_data, predictors, algorithm,  seed = 0){
  library("doParallel")
  library("caret")
  library("caretEnsemble")
  library("xgboost")
  library('gbm')
  library(Metrics)
  
  source("auxiliary\\fold_error.R")
  
  

  
  set.seed(seed)
  n_tuning_params <- dplyr::case_when(algorithm %in% "rf" ~ 1,
                                      algorithm %in% "gbm" ~ 3,
                                      algorithm %in% "xgbTree" ~ 7,
                                      algorithm %in% "svmPoly" ~ 3,
                                      T ~ 0)
  
############################################################################################################
  #### Training conditions
  # # Resampling: 10-fold CV
  # 
  nfolds <- 10
  nrepeats <- 10
  
  # nfolds <- 5
  # nrepeats <- 5
  
  
  # Setting seeds
  seeds <- vector(mode = "list", length = nfolds*nrepeats + 1)
  for(i in 1:(nfolds*nrepeats)) seeds[[i]] <- sample.int(1000, n_tuning_params)
  # For last model 
  seeds[[nfolds*nrepeats + 1]] <- sample.int(1000, 1)
  
  
  
  # Use MAE as cost function
  maeSummary <- function (data, lev = NULL, model = NULL) {
    
    out <- Metrics::mae(data$obs, data$pred)  
    names(out) <- "MAE"
    out
  }
  
  
  
  #k fold
  trControl <- trainControl(
    # seeds = seeds,
    method = "repeatedcv",
    number = nfolds,
    # summaryFunction = maeSummary,
    ## repeated 5 times
    repeats = nrepeats
  )
  
  # # LOOCV
  # trControl <- trainControl(
  #   method = "LOOCV",
  #   number = 1,
  # )
  
  
  #### Preprocessing (optional, in general not a good idea for molecular descriptors)

  # preProcValues <- preProcess(train_data[,c(3)], method = c("BoxCox"))
  
  # preProcValues <- preProcess(train_data[,-c(1:4)], method = c("center","scale", "pca"), pcaComp =7)
  
  
  
  #### Hyperparameters (not working properly with multiple iterations) #### 
  # tuneGrid=expand.grid(degree=(2:5), scale=.1, C=c(0.01,0.1,1,3,5,10,20))
  # print(predict(preProcValues, train_data[,-c(1:4)]))
  
  # train_data[,c(3)] <- predict(preProcValues, train_data[,c(3)])
  # train_data <- cbind(train_data[,c(1:4)],predict(preProcValues, train_data[,-c(1:4)]))
  # print(test_data)
  # test_data[,c(3)] <- predict(preProcValues, test_data[,c(3)])
  # test_data <- cbind(test_data[,c(1:4)] ,predict(preProcValues, test_data[,-c(1:4)]))

  # print(test_data)
  #### Training
  print(algorithm)
  
  form <- as.formula(paste0("logCL ~ ", paste(predictors, collapse=" + ")))

  # form <- as.formula(paste0("logCL ~ Species + logBW +PC1 +PC2+PC3+PC4+PC5+PC6+PC7"))
  

  trained_model <- caret::train(form, 
                                data = train_data, 
                                method = algorithm, 
                                trControl = trControl,
                                # metric = "MAE",
                                
                                # preProcess = c("center","scale"), # Cannot really use preprocessing with this version of train(formula, data = ..)
                                verbose = FALSE
                                # ,importance = TRUE
                                # tuneGrid =Grid
                                )
  
  
  # print(trained_model)
  
  
  # RF importances
  # print(varImp(trained_model,scale=F)$importance)
  
  
  # Training performance
  p_train <- predict(trained_model, newdata = train_data)

  # Test performance
  p_test <- predict(trained_model, newdata = test_data)

  # print(test_data$chemical)
  names(p_test) <- test_data$chemical
  
  p_test <- predict(trained_model, newdata = test_data)
  

  return(list(p_train = p_train,
              p_test = p_test))
}
