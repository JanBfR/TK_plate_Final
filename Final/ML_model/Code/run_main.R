####
# Machine learning model for clearance prediction
# 12.02.25 David Inauen

# Input: 'species', 'methods', 'model' control which model to use
# Multiple scenarios can be run after each other by specifying above variables as vectors
# Output: 'res' which contains the predictions, evaluation metrics etc.

# Runs the script 'main_fun.R' which contains the machine learning workflow
####


rm(list = ls())

library(tictoc)


source("main_fun.R")

# species <- c("Cattle","Sheep","Goat","Swine","Horse","Dog","Cat")
species <- "Cattle"

# methods=c('xgbTree','svmPoly','rf','lm','gbm')
methods <- c("gbm")

# model <- c("extrap","aug_AS")
model <- c("extrap")


tic()

#### LOOP THROUGH ALL COMBINATIONS
for (k in seq_along(model)){
  for (i in seq_along(species)){
    for(j in seq_along(methods))
        {
          print(model[k])
          print(species[i])
          print(methods[j])
          
      # RUN THE MAIN CODE    
      res <- main_fun(
        target_species = species[i],
        main_method = methods[j],
        main_seed = 0,
        model = model[k]
          )
      
      
          }
        View(res$df)
        }
}

print("Total time:")
toc()
