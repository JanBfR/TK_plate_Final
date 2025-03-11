main_fun <- function(target_species, main_method,  main_seed, model ){


  unregister_dopar <- function() {
    env <- foreach:::.foreachGlobals
    rm(list=ls(name=env), pos=env)
  }


  set.seed(main_seed)


  
  library(dplyr)
  library(ggplot2)
  library(stringr)
  library(caret)
  library(tictoc)
  library(pdfCluster)
  library(gbm)
  library(doParallel)
  
  source("auxiliary//data_import.R")
  source("auxiliary//mol_descr_remov.R")
  source("auxiliary//create_workbook.R")
  source("auxiliary//boruta_feature_selection_multiple.R")
  source("train_multiple.R")
  # source("visualisation/obs_vs_pred.R")
  # source("visualisation/pca.R")

  
  # Import data
  data_list       <- data_import("..//Data//CL_data.xlsx",sheet = c("CL_data","Molecular_descriptors") ,startRow = 0)
  CL_data_a       <- data_list[[1]]
  mol_desc        <- data_list[[2]]
  
  #########################################################################################################################################################
  # Select relevant columns in CL data
  CL_data_b <- CL_data_a %>%
    dplyr::select(Species,chemical,
                  BW_kg, 
                  CL_converted)
  ####
  # Remove NA from molecular descriptors 
  # (necessary such that test set chemical also get their NA's removed, since mol filtering only applies to train set)
  mol_desc_no_na <- mol_desc[ , colSums(is.na(mol_desc)) == 0]
  cl_mol_desc <- inner_join(CL_data_b, mol_desc_no_na, by = "chemical")
  cl_mol_desc_species <- cl_mol_desc %>% filter(Species %in% target_species) # Target species data
  cl_mol_desc_other_species <- cl_mol_desc %>% filter(!(Species %in% target_species)) # Non-target species
  
  # Chemicals of the target species
  cl_mol_desc_species_chemical <- cl_mol_desc_species %>% dplyr::select(-c(Species,BW_kg,
                                                                           CL_converted)) %>% distinct()


  #### Train test split =============
  # Choosing chemicals in target species test set (75%) vs chemicals which are included in training set (25%)
  n_chemical_target_species <- nrow(cl_mol_desc_species_chemical)
  n_chemical_test <- round(0.75*n_chemical_target_species)
  
  # startset
  startSet <- sample(1:dim(cl_mol_desc_species_chemical)[1], 5)
  samplePool <- cl_mol_desc_species_chemical[-startSet,]
  start <- cl_mol_desc_species_chemical[startSet,]
  newSamp <- caret::maxDissim(start[-1], samplePool[-1], n = n_chemical_test)
  # Test set chemicals are the sampled chemicals
  test_set_chemicals <- c(pull(cl_mol_desc_species_chemical[newSamp,], chemical))
  # Train_set chemicals are the rest
  train_set_species_chemicals <- pull(cl_mol_desc_species_chemical[-newSamp,], chemical)

  # Add saliclylate and phenylbutazone to testing
  if (!('salicylate' %in% test_set_chemicals)){
    test_set_chemicals <- c(test_set_chemicals,'salicylate')
    train_set_species_chemicals <- train_set_species_chemicals[!(train_set_species_chemicals %in% "salicylate")]
    
  }
  
  if (!('phenylbutazone' %in% test_set_chemicals)){
    test_set_chemicals <- c(test_set_chemicals,'phenylbutazone')
    train_set_species_chemicals <- train_set_species_chemicals[!(train_set_species_chemicals %in% "phenylbutazone")]
    
  }

  
  # Check overlap
  intersect(test_set_chemicals, train_set_species_chemicals)
  # If model == "extrap", there should be no overlap
  # model == "aug_AS", overlap is allowed
  
  # Training set
  train_set_species <- cl_mol_desc_species %>% dplyr::filter(!(chemical %in% test_set_chemicals)) # Target species data
  train_set_merged <- rbind(train_set_species,cl_mol_desc_other_species) # Merge with non-target species data for larger training set

  # Test set
  test_set_all <- cl_mol_desc_species %>% filter(chemical %in% test_set_chemicals)
  

  # Check chemical both in training and test set
  duplicated_chemicals <- intersect(train_set_merged$chemical,test_set_all$chemical)
  
  # If extrapolative model, remove the test set compounds from the training set
  if (model == "extrap"){
    train_set_no_dupes <- train_set_merged %>% filter(!(chemical %in% duplicated_chemicals))
      } else {
    train_set_no_dupes <- train_set_merged
  }
  # Safety check:
  print("Overlap: ")
  print(length(intersect(train_set_no_dupes$chemical,test_set_all$chemical))) # Should be 0 if model == 'extrap'
  
                                                               
  

  {
    #### Adjust training and test sets
    # Take mean of each chemical-species combination if there are multiple entries
    # log-transform
    
    #### Training
    train_set_adjusted <- train_set_no_dupes %>%
      dplyr::group_by(chemical, Species) %>%
      dplyr::mutate(meanBW = mean(BW_kg), meanCL = mean(CL_converted)) %>%
      dplyr::mutate(logBW = log10(meanBW), logCL = log10(meanCL)) %>%
      dplyr::ungroup()
    
      # Remove unnecessary columns and leave unique entries
    train_set_adjusted <- train_set_adjusted %>% dplyr::select(-c(BW_kg, CL_converted,meanBW, meanCL)) %>% 
      distinct() %>%
      relocate(logBW,logCL, .after=chemical)
  
    #### Test
    test_set_adjusted <- test_set_all %>%
      dplyr::group_by(chemical, Species) %>% # different than train set
      # dplyr::mutate(CL_times_BW = CL_converted) %>%
      dplyr::mutate(meanBW = mean(BW_kg), meanCL = mean(CL_converted)) %>%
      dplyr::mutate(logBW = log10(meanBW), logCL = log10(meanCL)) %>%  
      dplyr::ungroup()
    
      # Remove unnecessary columns and leave unique entries
    test_set_adjusted <- test_set_adjusted %>% dplyr::select(-c(BW_kg, CL_converted,meanBW, meanCL)) %>% 
      distinct() %>% relocate(logBW,logCL, .after=chemical) 
      
  
  }
  
  ###############################
  #### Filter molecular descriptors
  data_no_mol_desc <- train_set_adjusted %>% dplyr::select(c(Species,chemical,
                                                 logBW,logCL))
  mol_desc_num <- train_set_adjusted %>% dplyr::select(-c(Species,chemical,
                                                   logBW,logCL))
  
  # Filtering  molecular descriptors
  mol_desc_filtered <- fun_mol_descr_remov(mol_desc_num)

  ###############################
  #### Feature selection via Boruta
  feat_cols <- train_set_adjusted %>% dplyr::select(logBW,logCL) 
  boruta_data <- cbind(feat_cols, mol_desc_filtered) # includes logBW and mol. descriptors, but not Species. Target is logCL
  boruta_feats <- boruta_feature_selection_multiple(train_set = boruta_data, seeds = 0)
  final_features <- c('Species',boruta_feats)


  ## Train
  train_set_final <- train_set_adjusted[,c("chemical","logCL",final_features)]   # Manually add species back to features

  ## Test
  test_set_final  <- test_set_adjusted[,c("chemical","logCL",final_features)]
  
  tic()
  results <- train_multiple(train_set_final, test_set_final, predictors = final_features, algorithm = main_method, seeds = main_seed)
  toc()
  
  return(list(results = results, df = cl_mol_desc))
  
}
