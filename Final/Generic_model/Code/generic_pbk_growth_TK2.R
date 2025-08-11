
# rm(list = ls()) # Clear workspace
#===================================================================
# Generic model for TK Plate 2.0 
##### Growth curves of animal species are included ####
# Leonie S. Lautz, David Inauen
#
# Important: Compartment 'Other' is mammary glands (mammals) or ovaries (birds)
#           It is NOT a rest compartment.
#           No rest compartment included.
#
# Datasets for input
# - input_substance_parameters_exposure.csv: - scenarios (species, chemical, experimental details)
#                                            - physico-chemical parameters specific to species-chemical combination
# - phys_params_species.xlsx is used as population of respective species
# - phys_params_additional.xlsx is for additional physiological parameters not in the population sheet
# - growth_curve_params.xlsx contains the default growth curve parameters

#### Options
# Total_clearance == 0 -> use intrinsic hepatic clearance + renal clearance, Total_clearance == 1 -> Total clearance L/h/kg
# Total_clearance always supersedes Michaelis_Menten_Metabolism
# Michaelis_Menten_Metabolism == 0 ->  cl_liver L/h, Michaelis_Menten_Metabolism == 1 -> Michaelis-menten kinetics (Vmax, Km)
# Inflammation: Modulates phys parameters, not yet implemented
#==================================================================

#install.packages("rxode2")
#install.packages("dplyr")
#install.packages("openxlsx")
#install.packages("tidyr")
#install.packages("ggplot2)

library("dplyr")
library("rxode2")
library("openxlsx")
library("tidyr")
library("ggplot2")
library('pracma') # 'Ceil' function

#### For users: Change following inputs to simulate different scenarios
# Inputs are species, substance, exposure, dose
# Multiple scenarios can be simulated sequentially
# see 'input_substance_parameters_exposure.csv'
# feel free to add additional scenarios in the .csv file, if data is available


species<- c(
            'cattle_dairy'
            # 'goat'
            # 'sheep'
            # 'cattle_beef'
            # 'swine'
            # 'broiler'
            # 'laying_hen'
            )

substances<-c(
              # 'pfos'
              'anagyrine',
              "TCDD"
              )

exposure<-c(
            'oral'
            # 'iv'
            )

# Dose 
dose <- c(
        # 0.098,
        #0.02
        # 0.0221,
        0.03055
  )

#### Auxiliary functions ####
# Richards <- function(x, A, W0, kU, d) {A*(1+((W0/A)^(1-d) - 1)*exp(-kU*(x)/(d^(d/(1-d)))))^(1/(1-d))} # Richards
# Gompertz <- function(x, A, W0, kU) {A*(W0/A)^exp(-exp(1)*kU*(x))} # Gompertz
# COnvert to C
# rxFun('Richards', c('x','A','W0','kU','d'),Richards)
# rxFun('Gompertz', c('x','A','W0','kU'),Gompertz)
#####


# Inputs=====
scenario <- read.csv("..\\Data\\input_substance_parameters_exposure.csv", sep = ";")

scenario <- subset(scenario, subset = (Species %in% species & Substance %in% substances & Exposure %in% exposure & Dose %in% dose))

# Preallocate results
pbk_results <- vector(nrow(scenario), mode = 'list')


for (k in 1:nrow(scenario)) {
  if(!(scenario$Species[k] %in% c(
    'cattle_dairy',
    'goat',
    'sheep',
    'cattle_beef',
    'swine',
    'broiler',
    'laying_hen'
  ))) stop('Enter a valid species: cattle_beef, cattle_dairy, sheep, goat, swine, broiler, laying_hen')
  
  # Print the species-substance-exposureroute-dosing combination
  print(paste0(scenario$Species[k],"_",scenario$Substance[k],"_",scenario$Exposure[k],"_",scenario$Dose[k]))
  
  ####
  # Simulation parameters===============
  time.units  <- "h"
  time.step   <-  1          # time step
  ####
  
  ###### ###### ###### ###### ######
  #### Assign scenario specific parameters
  # Species encoding
  species_encoding <- c('cattle_beef' = 1, 'cattle_dairy' = 2, 'sheep' = 3, 'goat' = 4, 'swine' = 5, 'broiler' = 6, 'laying_hen' = 7)
  Species        <- species_encoding[scenario$Species[k]]
  # Dosing event
  dose           <- scenario$Dose[k]
  amount.units   <- scenario$amount.units[k]
  time.start     <- scenario$time.start[k]
  time.end       <- scenario$time.end[k]
  nbr.doses      <- scenario$nbr.doses[k]             #number of doses
  interval       <- scenario$interval[k]      # interval between doses
  

  #### Physico-chemical parameters
  FA                  <- scenario$FA[k]                  #fractional absorption from gut
  KA                  <- scenario$KA[k]                   #absorption rate constant from lumen into gut (h-1)
  BP                  <- scenario$BP[k]             # blood plasma ratio default is 1
  fup                 <- scenario$fup[k]               #default unbound plasma concentration is 1, this value is from qivivetool.wur.nl
  Kresorp             <- scenario$Kresorp[k]              #L/h re-absorption from urine back to kidney
  cl_liver            <- scenario$cl_liver[k]       # L/h
  cl_total            <- scenario$cl_total          # L/h/kg
  #### Michaelis Menten
  Km                  <- scenario$Km[k]             # mol/L
  Vmax                <- scenario$Vmax[k]           # mol/min
  MW                  <- scenario$MW[k]         # Molecular weight g/mol
  #### Partition coefficients
  PC_adipose  <- scenario$PC_adipose[k]                # partition coefficient adipose:blood
  PC_bone     <- scenario$PC_bone[k]                  # partition coefficient bone:blood
  PC_brain    <- scenario$PC_brain[k]                # partition coefficient brain:blood
  PC_gut      <- scenario$PC_gut[k]                    # partition coefficient gut:blood
  PC_heart    <- scenario$PC_heart[k]                  # partition coefficient heart:blood
  PC_kidney   <- scenario$PC_kidney[k]                 # partition coefficient kidney:blood
  PC_liver    <- scenario$PC_liver[k]                   # partition coefficient liver:blood
  PC_lung     <- scenario$PC_lung[k]                   # partition coefficient lung:blood
  PC_muscle   <- scenario$PC_muscle[k]                # partition coefficient muscle:blood
  PC_other    <- scenario$PC_other[k]                  # partition coefficient mammary gland:blood  and ovary:blood
  
  # Options
  Michaelis_Menten_Metabolism        <- as.logical(scenario$Michaelis_Menten_Metabolism[k])                # Michaelis_Menten_Metabolism == False -> cl_liver L/h, Michaelis_Menten_Metabolism == True -> Michaelis menten
  Total_clearance                    <- as.logical(scenario$Total_clearance[k])                # Total_clearance == False -> use intrinsic hepatic clearance + renal clearance, Total_clearance == True -> Total clearance L/h
  Bile_flow                          <- as.logical(scenario$Bile_flow[k])              # Bile_flow == False -> Qbile = 0 thus no enterohepatic recycling
  Food_prod_tissue                   <- as.logical(scenario$Food_prod_tissue[k])        # Food_prod_tissue == False -> No inclusion of mammary/ovary
  Growth                             <- as.logical(scenario$Growth[k])                # Growth == FALSE -> Use BW_study as constant BW, Growth == TRUE -> BW gain according to growth curve parameters
  Gompertz                           <- as.logical(scenario$Gompertz[k])              # Gompertz == TRUE -> Use Gompertz curve instead of Richards, Von Bertalanffy, etc
  # Inflammation not implemented yet
  
  if(Food_prod_tissue & PC_other <= 0) stop("Error: PC_other must be greater than zero or Food_prod_tissue == FALSE")
  
  ###### Population of animals ===================
  # Load dataset physiology
  physiological_data <- read.xlsx(xlsxFile = "..\\Data\\phys_params_species.xlsx", sheet = scenario$Species[k])
  physiological_data <- data.frame(as.list(colMeans(physiological_data)))
  
  # Add mammary/Food_prod parameters for species without such and set to zero
  if(!('other.mass' %in% names(physiological_data))) physiological_data$other.mass <- rep(0, times = nrow(physiological_data))
  if(!('other.flow' %in% names(physiological_data))) physiological_data$other.flow <- rep(0, times = nrow(physiological_data))
  
  
  #### Assign physiological parameters


  
  QGUT_init      <- physiological_data$gut.flow                # L/h
  VGUT_init      <- physiological_data$gut.mass                # L
  QLIVER_init    <- physiological_data$liver.flow            # L/h
  VLIVER_init    <- physiological_data$liver.mass            # L
  QADIPOSE_init  <- physiological_data$adipose.flow        # L/h
  VADIPOSE_init  <- physiological_data$adipose.mass        # L
  QBONE_init     <- physiological_data$bone.flow              # L/h
  VBONE_init     <- physiological_data$bone.mass              # L
  QBRAIN_init    <- physiological_data$brain.flow            # L/h
  VBRAIN_init    <- physiological_data$brain.mass            # L
  QHEART_init    <- physiological_data$heart.flow            # L/h
  VHEART_init    <- physiological_data$heart.mass            # L
  QKIDNEY_init   <- physiological_data$kidney.flow          # L/h
  VKIDNEY_init   <- physiological_data$kidney.mass          # L
  QMUSCLE_init   <- physiological_data$muscle.flow          # L/h
  VMUSCLE_init   <- physiological_data$muscle.mass          # L
  QLUNG_init     <- physiological_data$lung.flow              # L/h
  VLUNG_init     <- physiological_data$lung.mass              # L
  QOTHER_init    <- physiological_data$other.flow * Food_prod_tissue # L/h # True/False inclusion of Food_productive tissue
  VOTHER_init    <- physiological_data$other.mass * Food_prod_tissue # L # True/False inclusion of Food_productive tissue
  VBLOOD_init    <- physiological_data$blood.mass            # L

  # Sum up flows to cardiac output, and tissues weights to body weight
  # This is a safety measure since the values from the input dataset do not always add up completely due to rounding
  BW_pop      <- VGUT_init + VLIVER_init  + VADIPOSE_init + VBONE_init + VBRAIN_init + VHEART_init + VKIDNEY_init + VMUSCLE_init + VLUNG_init + VOTHER_init# L (technically kg)
  QCARD_pop   <- QGUT_init + QLIVER_init  + QADIPOSE_init + QBONE_init + QBRAIN_init + QHEART_init + QKIDNEY_init + QMUSCLE_init + QLUNG_init + QOTHER_init# L (technically kg)

  #### Load additional parameters which are not varied in the population
  params_additional <- read.xlsx(xlsxFile = "..\\Data\\phys_params_additional.xlsx", sheet = "phys_params")
  par_add_species   <- params_additional %>% dplyr::filter(Species %in% scenario$Species[k])
  
  # Additional parameters which are not varied in the population
  cl_renal            <- rep(par_add_species$cl_renal, times = nrow(physiological_data))                 #L/h/kg
  Qurine              <- rep(par_add_species$Qurine, times = nrow(physiological_data))                    #L/h 
  Qproduct            <- rep(par_add_species$Qproduct, times = nrow(physiological_data))                  #L/h
  Qbile               <- rep(par_add_species$Qbile, times = nrow(physiological_data))                     #L/h
  
  ### Important: ===========================================
  # if Qproduct > 0, the PC_other must be > 0
  
  
  ############ Variability of chemo-physiological parameters ===================
  n_pop <- scenario$n_pop[k]
  
  coeff_variation <- cbind(
    CV.FA             = scenario$CV.FA[k],
    CV.KA             = scenario$CV.KA[k],
    CV.BP             = scenario$CV.BP[k],
    CV.cl_liver       = scenario$CV.cl_liver[k],
    CV.cl_total       = scenario$CV.cl_total[k],
    CV.fup            = scenario$CV.fup[k],
    CV.PC_adipose     = scenario$CV.PC_adipose[k],
    CV.PC_bone        = scenario$CV.PC_bone[k],
    CV.PC_brain       = scenario$CV.PC_brain[k],
    CV.PC_gut         = scenario$CV.PC_gut[k],
    CV.PC_heart       = scenario$CV.PC_heart[k],
    CV.PC_kidney      = scenario$CV.PC_kidney[k],
    CV.PC_liver       = scenario$CV.PC_liver[k],
    CV.PC_lung        = scenario$CV.PC_lung[k],
    CV.PC_muscle      = scenario$CV.PC_muscle[k],
    CV.PC_other       = scenario$CV.PC_other[k],
    CV.Kresorp        = scenario$CV.Kresorp[k],
    CV.Vmax           = scenario$CV.Vmax[k],
    CV.Km             = scenario$CV.Km[k]
  )
  
  lnorm_var <- sapply(coeff_variation, function(x) exp(sqrt(log(((x)^2)+1))))
  names(lnorm_var) = c('FA','KA','BP','cl_liver','cl_total','fup','PC_adipose', 'PC_bone', 'PC_brain','PC_gut',
                       'PC_heart','PC_kidney','PC_liver','PC_lung','PC_muscle','PC_other','Kresorp','Vmax','Km')
  
  set.seed(100)
  
  FA_var              <- rlnorm(n_pop,log(FA),log(lnorm_var['FA']))
  KA_var              <- rlnorm(n_pop,log(KA),log(lnorm_var['KA']))
  BP_var              <- rlnorm(n_pop,log(BP),log(lnorm_var['BP']))
  cl_liver_var        <- rlnorm(n_pop,log(cl_liver),log(lnorm_var['cl_liver']))
  cl_total_var        <- rlnorm(n_pop,log(cl_total),log(lnorm_var['cl_total']))
  fup_var             <- rlnorm(n_pop,log(fup),log(lnorm_var['fup']))
  PC_adipose_var      <- rlnorm(n_pop,log(PC_adipose),log(lnorm_var['PC_adipose']))
  PC_bone_var         <- rlnorm(n_pop,log(PC_bone),log(lnorm_var['PC_bone']))
  PC_brain_var        <- rlnorm(n_pop,log(PC_brain),log(lnorm_var['PC_brain']))
  PC_gut_var          <- rlnorm(n_pop,log(PC_gut),log(lnorm_var['PC_gut']))
  PC_heart_var        <- rlnorm(n_pop,log(PC_heart),log(lnorm_var['PC_heart']))
  PC_kidney_var       <- rlnorm(n_pop,log(PC_kidney),log(lnorm_var['PC_kidney']))
  PC_liver_var        <- rlnorm(n_pop,log(PC_liver),log(lnorm_var['PC_liver']))
  PC_lung_var         <- rlnorm(n_pop,log(PC_lung),log(lnorm_var['PC_lung']))
  PC_muscle_var       <- rlnorm(n_pop,log(PC_muscle),log(lnorm_var['PC_muscle']))
  PC_other_var        <- rlnorm(n_pop,log(PC_other),log(lnorm_var['PC_other']))
  Kresorp_var         <- rlnorm(n_pop,log(Kresorp),log(lnorm_var['Kresorp']))
  Vmax_var            <- rlnorm(n_pop,log(Vmax),log(lnorm_var['Vmax']))
  Km_var              <- rlnorm(n_pop,log(Km),log(lnorm_var['Km']))
  
  # Parameters with max value
  FA_var    <- pmin(1,FA_var)
  fup_var   <- pmin(1,fup_var)
  
  ############ Growth curves ================================
  # BW at study begin
  BW_study       <-   scenario$BW_study[k]
  
  #### Growth curve parameters Richards curve
  ### Default parameters
  growth_params <- read.xlsx(xlsxFile = "..\\Data\\growth_curve_params.xlsx", sheet = "default_growth_params")
  growth_params_species <- subset(growth_params, subset = (Species %in% species)
                          , select = c(A,W0,kU,d))
  
  
  
  if(!is.na(scenario$A[k])){
    A              <- scenario$A[k] # User input parameters
  } else {
    A              <- growth_params_species$A # Default parameters
  }
  
  if(!is.na(scenario$W0[k])){
    W0              <- scenario$W0[k]
  } else {
    W0              <- growth_params_species$W0
  }  
  
  if(!is.na(scenario$kU[k])){
    kU              <- scenario$kU[k]
  } else {
    kU              <- growth_params_species$kU
  }  
  
  if(!is.na(scenario$d[k])){
    d              <- scenario$d[k]
  } else {
    d              <- growth_params_species$d
  }
  
  ##### IMPORTANT: IF ERROR HERE THEN CHECK THAT BW_study IS NOT EMPTY AND W0 < BW_study < A
  if(BW_study < W0 | BW_study > A) stop("Error: Adjust BW_study to be inbetween (default) values of W0 and A.")
  
  ############ Age estimation of average individual at study begin ################
  # Time needs to be in'days' for the growth curve to work properly
  if(!Gompertz){
      age_est <- pracma::bisect(function(x) A*(1+((W0/A)^(1-d) - 1)*exp(-kU*(x/24 )/(d^(d/(1-d)))))^(1/(1-d)) - BW_study,
                            a= 0,
                            b= 24*100000)
    } else if (Gompertz){
      age_est <- pracma::bisect(function(x) A*(W0/A)^exp(-exp(1)*kU*(time/24 + AGE/24 )) - BW_study, #Gompertz
                              a= 0,
                              b= 24*100000)
  }
  
  AGE <- round(age_est$root,2)   # Age in hours

  
  ############ PBK Simulation ================================
  ####  Input into PBK
  #### Physiological parameters are divided by adult population BW and then rescaled by growth inside the model
  
  params.all <- data.frame(FA = FA_var ,                    # fractional absorption from gut
                      KA = KA_var ,                    # absorption rate from lumen into portal vein (h-1)
                      BP = BP_var ,                    # blood:plasma ratio
                      fup = fup_var ,                  # fraction unbound in plasma
                      cl_liver = cl_liver_var,         # intrinsic liver clearance (L/h)
                      Km = Km_var,                     # mol/L
                      Vmax = Vmax_var,                 # mol/min
                      MW = MW,                     # mass/mol
                      cl_renal = cl_renal,            # GFR (L/h/kg)
                      cl_total = cl_total_var,         # systemic clearance L/h/kg 
                      Kresorp = Kresorp_var,             # tubular resorption L/h
                      BW_study = BW_study ,                    # body weight of study animals (kg)
                      fQCARD_init = QCARD_pop/BW_pop  ,             # cardiac output (L/h)
                      fQGUT_init = QGUT_init/BW_pop ,                # L/h/kg
                      fVGUT_init = VGUT_init/BW_pop  ,               # L/kg
                      fQLIVER_init = QLIVER_init/BW_pop ,            # L/h/kg
                      fVLIVER_init = VLIVER_init/BW_pop  ,           # L/kg
                      fQADIPOSE_init = QADIPOSE_init/BW_pop ,        # L/h/kg
                      fVADIPOSE_init = VADIPOSE_init/BW_pop ,        # L/kg
                      fQBONE_init = QBONE_init/BW_pop ,              # L/h/kg
                      fVBONE_init = VBONE_init/BW_pop ,              # L/kg
                      fQBRAIN_init = QBRAIN_init/BW_pop,             # L/h/kg
                      fVBRAIN_init = VBRAIN_init/BW_pop,             # L/kg
                      fQHEART_init = QHEART_init/BW_pop ,            # L/h/kg
                      fVHEART_init = VHEART_init/BW_pop ,            # L/kg
                      fQKIDNEY_init = QKIDNEY_init/BW_pop,           # L/h/kg
                      fVKIDNEY_init = VKIDNEY_init/BW_pop  ,         # L/kg
                      fQLUNG_init = QLUNG_init/BW_pop,               # L/h/kg
                      fVLUNG_init = VLUNG_init/BW_pop  ,             # L/kg
                      fQMUSCLE_init = QMUSCLE_init/BW_pop ,          # L/h/kg
                      fVMUSCLE_init = VMUSCLE_init/BW_pop  ,         # L/kg
                      fQOTHER_init = QOTHER_init/BW_pop ,            # L/h/kg
                      fVOTHER_init = VOTHER_init/BW_pop  ,           # L/kg
                      fVBLOOD_init = VBLOOD_init/BW_pop ,            # L/kg
                      Qproduct = Qproduct ,              # L/h
                      Qurine = Qurine ,            # L/h
                      Qbile = Qbile,              # L/h
                      PC_liver = PC_liver   ,      # partition coefficient liver:blood
                      PC_kidney = PC_kidney   ,    # partition coefficient kidney:blood
                      PC_adipose = PC_adipose   ,  # partition coefficient adipose:blood
                      PC_bone = PC_bone ,          # partition coefficient bone:blood
                      PC_brain = PC_brain ,        # partition coefficient brain:blood
                      PC_heart = PC_heart ,        # partition coefficient heart:blood
                      PC_gut = PC_gut,             # partition coefficient gut:blood
                      PC_lung = PC_lung,           # partition coefficient lung:blood
                      PC_muscle = PC_muscle,       # partition coefficient muscle:blood
                      PC_other = PC_other,         # partition coefficient mammary/ovary organ :blood
                      time.step = time.step,       # for Vurine, Vproduct
                      Michaelis_Menten_Metabolism = Michaelis_Menten_Metabolism,     # Boolean
                      Total_clearance = Total_clearance,                             # Boolean
                      Bile_flow = Bile_flow,                                         # Boolean
                      Food_prod_tissue = Food_prod_tissue,                           # Boolean
                      Growth = Growth,                                               # Boolean
                      Gompertz = Gompertz,                                           # Boolean
                      AGE = AGE,                   # h
                      kU = kU,                     # Growth curve parameter
                      A = A,                       # Growth curve parameter
                      W0 = W0,                     # Growth curve parameter
                      d = d,                        # Growth curve parameter
                      Species = Species,
                      row.names = NULL
  )
  
  #### Inital amounts
  inits <- c(
    "ALUMEN"     = 0,
    "AFECALex"   = 0,
    "ABSORB"     = 0,
    "AGUT"       = 0,
    "ALIVER"     = 0,
    "AMET"       = 0,
    "AADIPOSE"   = 0,
    "ABONE"      = 0,
    "ABRAIN"     = 0,
    "AHEART"     = 0,
    "ALUNG"      = 0,
    "AKIDNEY"    = 0,
    "AURINE"     = 0,
    "AURINEex"   = 0,
    "AMUSCLE"    = 0,
    "AOTHER"     = 0, # mammary gland / ovaries
    "APRODUCT"   = 0, # milk/egg
    "APRODUCTex" = 0,
    "ABLOOD"     = 0,
    "ABLOOD2"    = 0, # For massbalance IV
    "MassBal"    = 0,
    "MassBalIV"  = 0,
    "AUC_CV"     = 0
  )
  
  
  #### Exposure
  # Important: taking the mean body weight of the population because argument 'dose' takes only the first entry of a vector
  if(scenario$Exposure[k]=="iv"){
    ev <- eventTable(amount.units = amount.units, time.units = time.units) %>%
      et(dose = scenario$Dose[k]*mean(params.all[,"BW_study"]), cmt = "ABLOOD", nbr.doses = nbr.doses, dosing.interval = interval) %>%
      et(seq(from = time.start, to = time.end, by = time.step))
  } else { #oral
    ev <- eventTable(amount.units = amount.units, time.units = time.units) %>%
      #et(dose = scenario$Dose[k]*mean(params.all[,"BW_init"])*params.all[,"FA"], cmt = "ALUMEN", nbr.doses = nbr.doses, dosing.interval = interval) %>%
      # Default dosing compartment in rxode is the by default the first listed compartment
      
      et(seq(from = time.start, to = time.end, by = time.step))
    phase_length =c(28, 148, 28, 95)
    doses = c(17, 0, 18.33, 0)
    current_time = 0
    for (i in 1:4){
      for (j in 1:phase_length[i]){
        current_time <- current_time + 1
        ev <- ev %>%
          et(time = current_time*24, dose = doses[i], cmt = "ALUMEN")
      }
    }
  } 
  
  
  #### Model code
  PBK <- rxode2({ 

    #### GROWTH ####
    # Growth curve 
    # time needs to be in days for the growth curve to work, that is why time/24, as default [time] = h
    if(Growth){
      if(!Gompertz){
          BW_growth = A*(1+((W0/A)^(1-d) - 1)*exp(-kU*((time + AGE)/24)/(d^(d/(1-d)))))^(1/(1-d)) # Richards
        } else if(Gompertz) {
          BW_growth = A*(W0/A)^exp(-exp(1)*kU*(time/24 + AGE/24 ))
        }
    } else {
      BW_growth = BW_study
    }
    
    # ##### Adjustments in fat tissue due to lactation #####
    if(Species == 2 & Food_prod_tissue){                 # cattle_dairy
      t1          = 2*365*24                    # First lactation
      lact_dur    = 300*24                      # Duration lactation period
      dry_dur     = 65*24                       # Duration dry period
      lact_cycle  = lact_dur + dry_dur          # Lactation cycle = lactation period + dry period


      n_lacts = max(0,ceil((time + AGE - t1)/(lact_cycle))) # Number of completed lactation cycles up to time point

      if (n_lacts == 0){
        VADIPOSE_growth = fVADIPOSE_init*BW_growth            # Growth as given by Richards/Gompertz curve
        Qproduct = 0                                                # No milk production before first lact
      } else if (n_lacts > 0){
        tn = t1 + (n_lacts - 1)*lact_cycle                                                 # Time end of previous lact cycle
        if(!Gompertz){
          BW_lact_cycle_start =  A*(1+((W0/A)^(1-d) - 1)*exp(-kU*((tn)/24)/(d^(d/(1-d)))))^(1/(1-d))             # BW at the start of current lactation cycle
          BW_lact_cycle_end   =  A*(1+((W0/A)^(1-d) - 1)*exp(-kU*((tn+lact_cycle)/24)/(d^(d/(1-d)))))^(1/(1-d))  # BW at the end of current lactation cycle
        } else if (Gompertz){
          # Gomp
        }
          
        delta_lact = -0.25*(lact_dur)/24 + 0.00076*((lact_dur)/24)^2                     # Difference in adipose tissue volumes over lactation span

        slope = (BW_lact_cycle_end*fVADIPOSE_init-BW_lact_cycle_start*fVADIPOSE_init-delta_lact)/(dry_dur)
        time_in_cycle = time + AGE - tn
        if(time + AGE - tn <= lact_dur){
          growth_since_start_lact_cycle = -0.25*(time + AGE - tn)/24 + 0.00076*((time + AGE - tn)/24)^2
        } else if(time + AGE - tn > lact_dur & time + AGE - tn  <= lact_cycle){
          growth_since_start_lact_cycle = delta_lact + (time + AGE - tn - lact_dur)*slope
        }
        VADIPOSE_growth = BW_lact_cycle_start*fVADIPOSE_init + growth_since_start_lact_cycle

        # Adjustment to milk production dependent on time in current lact
        if(time + AGE - tn <= lact_dur){
          Qproduct = (25.7*((time + AGE - tn)/24)^0.195)*exp(-0.003243*(time + AGE - tn)/24)/24# L/h
        } else if (time + AGE - tn > lact_dur & time + AGE - tn  <= lact_cycle){
          Qproduct = 0
        }
      }
    } else if(Species == 2 & !Food_prod_tissue){
      VADIPOSE_growth = fVADIPOSE_init*BW_growth            # Growth as given by Richards/Gompertz curve
      Qproduct = 0
    }



    
    
    # Special case dairy animals energy balance
    if (Species == 2) {
      VADIPOSE    = VADIPOSE_growth #cattle_dairy
    } else {
      VADIPOSE    = fVADIPOSE_init*BW_growth
    }
    VGUT          = fVGUT_init*BW_growth                            
    VLIVER        = fVLIVER_init*BW_growth
    VBONE         = fVBONE_init*BW_growth                     
    VBRAIN        = fVBRAIN_init*BW_growth                        
    VHEART        = fVHEART_init*BW_growth           
    VKIDNEY       = fVKIDNEY_init*BW_growth         
    VLUNG         = fVLUNG_init*BW_growth               
    VMUSCLE       = fVMUSCLE_init*BW_growth
    VOTHER        = fVOTHER_init*BW_growth           
    VBLOOD        = fVBLOOD_init*BW_growth            
    BW_recal      = VADIPOSE + VGUT + VLIVER + VBONE + VBRAIN + VHEART + VKIDNEY + VLUNG + VMUSCLE + VOTHER
    
    frac_adipose = VADIPOSE/BW_recal

    
    if (Species == 2) {
      QADIPOSE    = fQADIPOSE_init*BW_recal    
    } else {
      QADIPOSE    = fQADIPOSE_init*BW_growth
    }
    QGUT          = fQGUT_init*BW_growth 
    QLIVER        = fQLIVER_init*BW_growth
    QBONE         = fQBONE_init*BW_growth              
    QBRAIN        = fQBRAIN_init*BW_growth             
    QHEART        = fQHEART_init*BW_growth                   
    QKIDNEY       = fQKIDNEY_init*BW_growth          
    QLUNG         = fQLUNG_init*BW_growth               
    QMUSCLE       = fQMUSCLE_init*BW_growth          
    QOTHER        = fQOTHER_init*BW_growth            
    QCARD_recal   = QADIPOSE + QGUT + QLIVER + QBONE + QBRAIN + QHEART + QKIDNEY + QLUNG + QMUSCLE + QOTHER
  
    
    C_gut               = AGUT/VGUT ;
    CV_gut              = C_gut/PC_gut*BP ;
    
    C_liver             = ALIVER/VLIVER ;
    CV_liver            = C_liver/PC_liver*BP ;

    C_adipose           = AADIPOSE/VADIPOSE  ;
    CV_adipose          = C_adipose/PC_adipose*BP ;
    
    C_bone              = ABONE/VBONE  ;
    CV_bone             = C_bone/PC_bone*BP ;
    
    C_brain             = ABRAIN/VBRAIN  ;
    CV_brain            = C_brain/PC_brain*BP ;
    
    C_heart             = AHEART/VHEART  ;
    CV_heart            = C_heart/PC_heart*BP ;
    
    C_muscle            = AMUSCLE/VMUSCLE  ;
    CV_muscle           = C_muscle/PC_muscle*BP ;
    
    C_kidney            = AKIDNEY/VKIDNEY  ;
    CV_kidney           = C_kidney/PC_kidney*BP ;
    
    C_lung              = ALUNG/VLUNG  ;
    CV_lung             = C_lung/PC_lung*BP ;
    
    C_other             = AOTHER/VOTHER ;
    CV_other            = C_other/PC_other*BP ;
    
    product             = Qproduct*C_other; #*fup ;
    Vproduct            = Qproduct*time.step  # volume per time step
    C_product           = APRODUCT/Vproduct ;
    product_ex          = C_product*Qproduct ;
    
    CV = (
      QADIPOSE*CV_adipose 
        + (QLIVER + QGUT)*CV_liver
        + QBONE*CV_bone
        + QBRAIN*CV_brain
        + QHEART*CV_heart
        + QKIDNEY*CV_kidney
        + QLUNG*CV_lung
        + QMUSCLE*CV_muscle
        + QOTHER*CV_other
        )/QCARD_recal;
    
    CV_plasma          = CV/BP ; 
    CV_plasma_free     = CV_plasma * fup ; 
    CA                 = ABLOOD/VBLOOD ; 
    
    cl_ren_BW          = cl_renal*BW_growth 
    Vurine             = Qurine*time.step # volume per time step
    C_urine            = AURINE/Vurine ;
    

    ## Total_clearance == FALSE -> use intrinsic hepatic clearance + renal clearance, Total_clearance == TRUE -> Total clearance L/h
    if (!Total_clearance){
      cl_sys         = 0
      ## Michaelis_Menten_Metabolism == FALSE -> Intrinsic clearance cl_liver L/h
      ## Michaelis_Menten_Metabolism == TRUE -> Michaelis-menten kinetics
      if (!Michaelis_Menten_Metabolism){
        met = cl_liver*C_liver*fup
      } else {
        met = Vmax*MW*60*C_liver*fup/(Km*MW+C_liver*fup) # Michaelis menten
        # [C_liver] = mass/L
        # [Vmax*MW] = mol/min*mass/mol = mass/min
        # [Km*MW] = mol/L*mass/mol = mass/L
      } 
      urine              = cl_renal*BW_growth*CV_plasma_free ; # L/h/kg *kg * mass/L = mass/h
      ur_ex              = C_urine*Qurine ;
      urine_resorp       = Kresorp*C_urine # Kresorp L/h 
      
    } else {
      cl_sys        = cl_total*CV_plasma*BW_growth
      met           = 0
      urine         = 0
      ur_ex         = 0
      urine_resorp  = 0
    }
    
    
    bile              = Qbile*CV_liver*Bile_flow # [Qbile] = L/h, [CV_liver] = mass/L -> [bile] = mass/h

    # ODEs
    d/dt(ALUMEN)      = - FA * KA * ALUMEN + bile - (1 - FA) * KA * ALUMEN ;
    d/dt(AFECALex)    = (1 - FA) * KA * ALUMEN
    d/dt(ABSORB)      = FA * KA * ALUMEN - bile     ; # For mass balance
    d/dt(AGUT)        = QGUT * (CA - CV_gut) + FA * KA * ALUMEN;
    d/dt(ALIVER)      = QLIVER*(CA-CV_liver) + QGUT*(CV_gut-CV_liver) - met - bile;
    d/dt(AMET)        = met ; # For mass balance
    d/dt(AADIPOSE)    = QADIPOSE*(CA-CV_adipose) ;
    d/dt(ABONE)       = QBONE*(CA-CV_bone) ;
    d/dt(ABRAIN)      = QBRAIN*(CA-CV_brain) ;
    d/dt(AHEART)      = QHEART*(CA-CV_heart) ;
    d/dt(ALUNG)       = QLUNG*(CA-CV_lung) ;
    d/dt(AMUSCLE)     = QMUSCLE*(CA-CV_muscle) ;       #+ KS * INSITE ;
    d/dt(AKIDNEY)     = QKIDNEY*(CA-CV_kidney) - urine + urine_resorp;
    d/dt(AURINE)      = urine - ur_ex - urine_resorp  ;
    d/dt(AURINEex)    = ur_ex  ; # For mass balance
    d/dt(AOTHER)      = QOTHER*(CA-CV_other) - product ; # mammary gland / ovary
    d/dt(APRODUCT)    = product - product_ex ; # milk/egg  #product_ex: constant excretion of milk or egg
    d/dt(APRODUCTex)  = product_ex ; # For mass balance
    d/dt(ABLOOD)      = QCARD_recal*(CV-CA) - cl_sys;
    d/dt(SYSCL)       = cl_sys; # systemic clearance, for mass balance
    d/dt(ABLOOD2)     = -QCARD_recal*(CV-CA) + cl_sys ; #For IV mass balance
    d/dt(MassBal)     = ABSORB - (AMET+AGUT+ALIVER+AADIPOSE+ABRAIN+ABONE+AKIDNEY+AURINE+AURINEex+AMUSCLE+AHEART+ALUNG+ABLOOD+SYSCL+AOTHER+APRODUCT+APRODUCTex) ; # Oral exposure
    d/dt(MassBalIV)   = ABLOOD2 - (AMET+AGUT+ALIVER+AADIPOSE+ABRAIN+ABONE+AKIDNEY+AURINE+AURINEex+AMUSCLE+AHEART+ALUNG+AOTHER+APRODUCT+APRODUCTex+ALUMEN+SYSCL) ;# IV
    d/dt(AUC_CV)      = CV;
  })

  print(PBK)

  # Store PBK results in a list, for each scenario
  pbk_results[[k]]        <- rxSolve(PBK, params.all, ev)
  names(pbk_results)[k]   <- paste0(scenario$Species[k],'_',scenario$Substance[k],'_',scenario$Exposure[k],'_',scenario$Dose[k])
}


# #######################################
# #######################################
# #### Plot and save data
selected<-"C_product" #"BW_growth"  # select what to save/plot, see also:  names(pbk_results[[j]])
####

plot_list <- vector(mode='list', length=length(pbk_results))

# Plot each scenario with the selected variable on the y-axis

for(j in seq_along(pbk_results)){
  print('New_scenario')
  selected<-"C_product"
  measurement_results <- read.xlsx(xlsxFile = "..\\Data\\TCDD_measurements.xlsx")
  name_scenario <- paste0(scenario$Species[j],"_",scenario$Substance[j],"_",scenario$Exposure[j],"_",scenario$Dose[j],"_",selected)
  
  # Save median and quantiles of selected variable in .csv 
  tab = pbk_results[[j]] %>%
    dplyr::select(c(time, selected)) %>% 
    dplyr::rename("variable" = selected) %>%
    dplyr::group_by(time) %>% 
    dplyr::summarise(P2.5  = round(quantile(variable, probs = 0.025),4),
                     P50   = round(quantile(variable, probs = 0.5),4),
                     P97.5 = round(quantile(variable, probs = 0.975),4)) %>%
    dplyr::ungroup()
  
  # Saving if necessary
  # write.csv(tab,paste0("..\\Results\\",scenario$Species[j],"\\",name_scenario,".csv",sep=","),row.names = FALSE)
  
  # 
  ########## Comment this section out if want to save time
  #### Plot selected variable over time
  print("Plotting...")
  
  plot_data <- tab
  plot_data$day <- plot_data$time/24
  plot_res <-  
    ggplot()+
    theme_classic() +
    # geom_line(data = plot_data, aes(x=time/24, y=P2.5), linetype = "dashed")+
    geom_line(data = plot_data, aes(x=time/24, y=P50), color = "green", size = 1.2)+
    # geom_line(data = plot_data, aes(x=time/24, y=P97.5), linetype = "dashed") +
    labs(y = "Conc. in milk [ng/kg]",
         x = "Time (d)")  +
    theme(axis.text = element_text(size=22),
          axis.title = element_text(size=24))  +
    ggtitle("TCDD, 18.33 ng/d")# +
  #scale_y_log10()
  
  sheet_names <- getSheetNames("..\\Data\\TCDD_measurements.xlsx")
  for (l in sheet_names[1:1]){
    measurement_results <- read.xlsx(xlsxFile = "..\\Data\\TCDD_measurements.xlsx", sheet = l)
    measurement_results <- measurement_results[measurement_results$Day > 0, ]
    plot_res <- plot_res + geom_point(data = measurement_results, aes(x=Day, y=Conc_milk), color = "red", size = 3)
    
    this_merged_df <- merge(plot_data, measurement_results, by.x = "day", by.y = "Day")
    if (exists("all_milk_merged_df")) {
      all_milk_merged_df <- rbind(all_milk_merged_df, this_merged_df)
    }else{
      all_milk_merged_df <- this_merged_df
    }
  }
  all_milk_merged_df$fold_error <- all_milk_merged_df$P50  / all_milk_merged_df$Conc_milk 
  #plot_res <- scale_y_log10()
  print("milk")
  print(quantile(all_milk_merged_df$fold_error, na.rm = TRUE, probs = c(0.05, 0.5, 0.95)))
  write.xlsx(all_milk_merged_df, file = paste0(j,"_milk.xlsx"), sheetName = "Sheet1", asTable = TRUE)
  print(plot_res)
  rm(all_milk_merged_df)
  
  selected<-"CV_plasma"#"BW_growth"#"CV_plasma"#"CV"
  measurement_results <- read.xlsx(xlsxFile = "..\\Data\\TCDD_measurements_blood.xlsx")
  name_scenario <- paste0(scenario$Species[j],"_",scenario$Substance[j],"_",scenario$Exposure[j],"_",scenario$Dose[j],"_",selected)
  
  # Save median and quantiles of selected variable in .csv 
  tab = pbk_results[[j]] %>%
    dplyr::select(c(time, selected)) %>% 
    dplyr::rename("variable" = selected) %>%
    dplyr::group_by(time) %>% 
    dplyr::summarise(P2.5  = round(quantile(variable, probs = 0.025),4),
                     P50   = round(quantile(variable, probs = 0.5),4),
                     P97.5 = round(quantile(variable, probs = 0.975),4)) %>%
    dplyr::ungroup()
  
  print("Plotting...")
  
  plot_data <- tab
  
  plot_res <-  
    ggplot()+
    theme_classic() +
    # geom_line(data = plot_data, aes(x=time/24, y=P2.5), linetype = "dashed")+
    geom_line(data = plot_data, aes(x=time/24, y=P50), color = "green", size = 1.2)+
    # geom_line(data = plot_data, aes(x=time/24, y=P97.5), linetype = "dashed") +
    labs(y = "Conc. in blood [ng/kg]",
         x = "Time [d]")  +
    theme(axis.text = element_text(size=22),
          axis.title = element_text(size=24))  +
    ggtitle("TCDD, 18.33 ng/d")# +
  #scale_y_log10()
  plot_data$day <- plot_data$time/24
  sheet_names <- getSheetNames("..\\Data\\TCDD_measurements_blood.xlsx")
  for (l in sheet_names[1:1]){
    measurement_results <- read.xlsx(xlsxFile = "..\\Data\\TCDD_measurements_blood.xlsx", sheet = l)
    measurement_results <- measurement_results[measurement_results$Day > 0, ]
    plot_res <- plot_res + geom_point(data = measurement_results, aes(x=Day, y=Conc_Blood), color = "red", size = 3)
    this_merged_df <- merge(plot_data, measurement_results, by.x = "day", by.y = "Day")
    if (exists("all_plasma_merged_df")) {
      all_plasma_merged_df <- rbind(all_plasma_merged_df, this_merged_df)
    }else{
      all_plasma_merged_df <- this_merged_df
    }
  }
  #plot_res <- scale_y_log10()
  print("blood")
  all_plasma_merged_df$fold_error <-all_plasma_merged_df$P50 /  all_plasma_merged_df$Conc_Blood  
  print(quantile(all_plasma_merged_df$fold_error, probs = c(0.05, 0.5, 0.95)))
  write.xlsx(all_plasma_merged_df, file = paste0(j,"_plasma.xlsx"), sheetName = "Sheet1", asTable = TRUE)
  print(plot_res)
  rm(all_plasma_merged_df)
  
  for (selected in c("C_adipose", "C_muscle", "C_brain", "C_lung", "C_kidney", "C_liver", "C_heart")){  #
    
    measurement_results <- read.xlsx(xlsxFile = "..\\Data\\TCDD_measurements_blood.xlsx")
    name_scenario <- paste0(scenario$Species[j],"_",scenario$Substance[j],"_",scenario$Exposure[j],"_",scenario$Dose[j],"_",selected)
    
    # Save median and quantiles of selected variable in .csv 
    tab = pbk_results[[j]] %>%
      dplyr::select(c(time, selected)) %>% 
      dplyr::rename("variable" = selected) %>%
      dplyr::group_by(time) %>% 
      dplyr::summarise(P2.5  = round(quantile(variable, probs = 0.025),4),
                       P50   = round(quantile(variable, probs = 0.5),4),
                       P97.5 = round(quantile(variable, probs = 0.975),4)) %>%
      dplyr::ungroup()
    
    print("Plotting...")
    
    plot_data <- tab
    plot_data$day <- plot_data$time/24
    
    plot_res <-  
      ggplot()+
      theme_classic() +
      # geom_line(data = plot_data, aes(x=time/24, y=P2.5), linetype = "dashed")+
      geom_line(data = plot_data, aes(x=time/24, y=P50), color = "green", size = 1.2)+
      # geom_line(data = plot_data, aes(x=time/24, y=P97.5), linetype = "dashed") +
      labs(y = paste("Conc. in",substr(selected, 3,10), "(ng/kg)"),#substr(selected, 3)
           x = "Time (d)")  +
      theme(axis.text = element_text(size=22),
            axis.title = element_text(size=24))  +
      ggtitle("TCDD")# +
    #scale_y_log10()
    
    measurement_results <- read.xlsx(xlsxFile = "..\\Data\\TCDD_measurements_tissue.xlsx", sheet = selected)
    measurement_results <- measurement_results[measurement_results$Day > 0, ]
    #plot_res <- plot_res + geom_point(data = measurement_results, aes(x=Day, y=Conc), color = "red", size = 3)
    print(plot_res)
    
    merged_df <- merge(plot_data, measurement_results, by.x = "day", by.y = "Day")
    merged_df$fold_error <- merged_df$P50 /  merged_df$Conc
    
    print(selected)
    if (length(merged_df$fold_error) >4){
      print(quantile(merged_df$fold_error, probs = c(0.05, 0.5, 0.95)))
      
    }else{
      print(merged_df$fold_error)
    }
    write.xlsx(merged_df, file = paste0(j,selected,".xlsx"), sheetName = "Sheet1", asTable = TRUE)
    print(sapply(plot_data, max, na.rm = TRUE))
 
  }
}
