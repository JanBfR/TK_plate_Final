rm(list = ls())


library(tidyverse)
library(magrittr)

main_species <- "Cat"
main_method <- "gbm"
model <- "aug_AS"

train_set <- readRDS(paste0("../Results_Rev1/Data_sets/train_set_final_",main_species,"_",main_method,"_",model,".rds"))
test_set <- readRDS(paste0("../Results_Rev1/Data_sets/test_set_final_",main_species,"_",main_method,"_",model,".rds"))

test_set_compounds <- unique(test_set$Compound)

data <- rbind(train_set,test_set)

 # Test set compounds with mre than three species
allo_compounds <- data %>% filter(Compound %in% test_set_compounds) %>% group_by(Compound) %>% filter(n_distinct(Species) > 3)

print(length(unique(allo_compounds$Compound)))

# Multiply by bodyweight
allo_compounds <- allo_compounds %>% select(Compound, Species, logBW, logCL)
allo_compounds <- allo_compounds %>% mutate(logCL_BW = log10(10^logBW*10^logCL))

# Remove target species
allo_compounds_no_target <- allo_compounds %>% filter(!(Species %in% main_species))
allo_compounds_target <- plyr::arrange(allo_compounds %>% filter((Species %in% main_species)), Compound)

form <- as.formula("logCL_BW ~ logBW")
# lm_results <- allo_compounds_no_target %>% group_by(Compound) %>% group_map(~ broom::tidy(lm(formula = form, data=.x) ))


# n species used 
allo_compounds_no_target <- allo_compounds_no_target %>%
  group_by(Compound) %>% mutate(n = n()) %>% ungroup()

compound_n_pairings <- unique(allo_compounds_no_target[,c("Compound",'n')])

# Without target species
result = 
  allo_compounds_no_target %>%
  group_by(Compound) %>%
  do({
    result = lm(logCL_BW ~ logBW, .)
    tibble(r_squared = 
             result %>% 
             summary %>% 
             use_series(r.squared),
           p_value = 
             result %>% 
             anova %>% 
             use_series(`Pr(>F)`) %>% 
             extract2(1))
    # %>%  bind_cols(
        # result %>%
          # coef %>%
          # as.list %>%
          # as.data.frame)
    })

result$obs <- 10^allo_compounds_target$logCL

result <- merge(result,compound_n_pairings, by = 'Compound', all.x = T )

# Predict on target species
pred_target_divided_by_BW <- c()
for (i in 1:nrow(allo_compounds_target)){
  lm_model <- lm(form, data = allo_compounds_no_target%>%filter(Compound %in% allo_compounds_target$Compound[i]))
  pred <- as.numeric(predict.lm(lm_model,allo_compounds_target[i,"logBW"]))
  pred_target_divided_by_BW[i] <- 10^pred/as.numeric(10^allo_compounds_target[i,"logBW"])
}

result$pred_AS <- pred_target_divided_by_BW
# saveRDS(result, file = paste0("..\\Results_Rev1\\res_AS_",main_species,"_final_17_04_24.rds"))



print(result)