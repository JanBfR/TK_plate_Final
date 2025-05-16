
rm(list = ls()) # Clear workspace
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


#### Options
# Clearance == 0 -> use intrinsic hepatic clearance + renal clearance, Clearance == 1 -> Total clearance L/h (/kg)?
# Clearance always supersedes Metabolism
# Metabolism == 0 ->  cl_liver L/h, Metabolism == 1 -> Michaelis-menten kinetics (Vmax, Km)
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


#### For users: Change following inputs to simulate different scenarios
# Inputs are species, substance, exposure, dose
# Multiple scenarios can be simulated sequentially
# see 'input_substance_parameters_exposure.csv'
# feel free to add additional scenarios in the .csv file, if data is available

species<- c(
            #'cattle_dairy'
            # 'goat'
            # 'sheep_dairy'
            #'cattle_beef'
            'swine'
            # 'broiler'
            # 'laying_hen'
            )

substances<-c(
              # 'pfos'
              #'anagyrine'
              'TCDD'
              )

exposure<-c(
            'oral'
            # 'iv'
            )

# Dose 
dose <- c(
        # 0.098,
        #0.02
        # 0.0221
        #0.02830
        0.2424
  )



####
# Simulation parameters===============
time.units  <- "h"
time.step   <- 2            # time step
####

# Inputs=====
scenario <- read.csv("..\\Data\\input_substance_parameters_exposure.csv", sep = ";")

scenario <- subset(scenario, subset = (Species %in% species & Substance %in% substances & Exposure %in% exposure & Dose %in% dose)
                , select = c(
                  'Species',
                  'Substance',
                  'Exposure',
                  'Dose',
                  'amount.units',
                  'BW_study',
                  'time.start',
                  'time.end',
                  'nbr.doses',
                  'interval',
                  'FA',
                  'KA',
                  'BP',
                  'cl_liver',
                  'Km',
                  'Vmax',
                  'MW',
                  'cl_total',
                  'fup',
                  'pc_adipose',
                  'pc_bone',
                  'pc_brain',
                  'pc_gut',
                  'pc_heart',
                  'pc_kidney',
                  'pc_liver',
                  'pc_lung',
                  'pc_muscle',
                  'pc_other',
                  'Kresorp',
                  'Metabolism',
                  'Clearance',
                  'Inflammation'
                ))

# Preallocate results
pbk_results <- vector(nrow(scenario), mode = 'list')


for (k in 1:nrow(scenario)) {

  # Print the species-substance-exposureroute-dosing combination
  print(paste0(scenario$Species[k],"_",scenario$Substance[k],"_",scenario$Exposure[k],"_",scenario$Dose[k]))

  ###### ###### ###### ###### ######
  #### Assign scenario specific parameters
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
  cl_liver            <- scenario$cl_liver[k]
  Km                  <- scenario$Km[k]
  Vmax                <- scenario$Vmax[k]
  cl_total            <- scenario$cl_total
  ####
  MW                  <- scenario$MW[k]         # Molecular weight g/mol
  #partition coefficients
  PC_adipose  <- scenario$pc_adipose[k]                # partition coefficient adipose:blood
  PC_bone     <- scenario$pc_bone[k]                  # partition coefficient bone:blood
  PC_brain    <- scenario$pc_brain[k]                # partition coefficient brain:blood
  PC_gut      <- scenario$pc_gut[k]                    # partition coefficient gut:blood
  PC_heart    <- scenario$pc_heart[k]                  # partition coefficient heart:blood
  PC_kidney   <- scenario$pc_kidney[k]                 # partition coefficient kidney:blood
  PC_liver    <- scenario$pc_liver[k]                   # partition coefficient liver:blood
  PC_lung     <- scenario$pc_lung[k]                   # partition coefficient lung:blood
  PC_muscle   <- scenario$pc_muscle[k]                # partition coefficient muscle:blood
  PC_other    <- scenario$pc_other[k]                  # partition coefficient mammary gland:blood  and reprod:blood
  
  # Options
  Metabolism  <- scenario$Metabolism[k]                # Metabolism == 0 -> cl_liver L/h, Metabolism == 1 -> Michaelis menten
  Clearance   <- scenario$Clearance[k]                # Clearance == 0 -> use intrinsic hepatic clearance + renal clearance, Clearance == 1 -> Total clearance L/h
  
  ###### Population of animals ===================
  # Load dataset physiology
  physiological_data <- read.xlsx(xlsxFile = "..\\Data\\phys_params_species.xlsx", sheet = scenario$Species[k])
  
  # Add mammary/reprod parameters for species without such and set to zero
  if(!('other.mass' %in% names(physiological_data))) physiological_data$other.mass <- rep(0, times = nrow(physiological_data))
  if(!('other.flow' %in% names(physiological_data))) physiological_data$other.flow <- rep(0, times = nrow(physiological_data))

  
  
  #### Assign physiological parameters
  
  # Sum up flows to cardiac output, and tissues weights to body weight
  # This is a safety measure since the values from the input dataset do not always add up completely due to rounding
  BW      <- rowSums(physiological_data[,grepl(".mass", colnames(physiological_data))])                       # L (technically kg)
  QCARD   <- rowSums(physiological_data[,grepl(".flow", colnames(physiological_data))])                       # L/h
  
  QGUT      <- physiological_data$gut.flow                # L/h
  VGUT      <- physiological_data$gut.mass                # L
  QLIVER    <- physiological_data$liver.flow            # L/h
  VLIVER    <- physiological_data$liver.mass            # L
  QADIPOSE  <- physiological_data$adipose.flow        # L/h
  VADIPOSE  <- physiological_data$adipose.mass        # L
  QBONE     <- physiological_data$bone.flow              # L/h
  VBONE     <- physiological_data$bone.mass              # L
  QBRAIN    <- physiological_data$brain.flow            # L/h
  VBRAIN    <- physiological_data$brain.mass            # L
  QHEART    <- physiological_data$heart.flow            # L/h
  VHEART    <- physiological_data$heart.mass            # L
  QKIDNEY   <- physiological_data$kidney.flow          # L/h
  VKIDNEY   <- physiological_data$kidney.mass          # L
  QMUSCLE   <- physiological_data$muscle.flow          # L/h
  VMUSCLE   <- physiological_data$muscle.mass          # L
  QLUNG     <- physiological_data$lung.flow              # L/h
  VLUNG     <- physiological_data$lung.mass              # L
  QOTHER    <- physiological_data$other.flow            # L/h
  VOTHER    <- physiological_data$other.mass            # L
  VBLOOD    <- physiological_data$blood.mass            # L

  #### Load additional parameters which are not varied in the population
  params_additional <- read.xlsx(xlsxFile = "..\\Data\\phys_params_additional.xlsx", sheet = "phys_params")
  par_add_species   <- params_additional %>% dplyr::filter(Species %in% scenario$Species[k])
  
  # Additional parameters which are not varied in the population
  cl_renal            <- rep(par_add_species$cl_renal, times = nrow(physiological_data))                 #L/h/kg
  Qurine              <- rep(par_add_species$Qurine, times = nrow(physiological_data))                    #L/h 
  Qproduct            <- rep(par_add_species$Qproduct, times = nrow(physiological_data))                  #L/h
  Qbile               <- rep(par_add_species$Qbile, times = nrow(physiological_data))                     #L/h
  
  ### Important: ===========================================
  # if Qproduct > 0, the pc_other must be > 0

  # Variation of physiological parameters ===================
  set.seed(10) # Reproducibility
  
  GSD1    <- exp(sqrt(log(((0.3)^2)+1))) # 30% variability
  # GSD3  <- exp(sqrt(log(((0.3)^2)+1))) # different variabilities as required
  
  cl_liver_var  <- rlnorm(nrow(physiological_data),log(cl_liver),log(GSD1))
  # cl_liver      <- cl_liver_var
  
  ka_var        <- rlnorm(nrow(physiological_data),log(KA),log(GSD1))
  # KA            <- ka_var
  
  Kresorp_var   <- rlnorm(nrow(physiological_data),log(Kresorp),log(GSD1))
  # Kresorp       <- Kresorp_var

  ####
  ############ Growth curves ================================
  # BW at study begin
  BW_init       <-   scenario$BW_study[k]
  
  #### Growth curve parameters 
  growth_params <- read.xlsx(xlsxFile = "..\\Data\\growth_curve_params.xlsx", sheet = "default_growth_params")
  growth_params_species <- subset(growth_params, subset = (Species %in% species)
                          , select = c(A,W0,kU,d))
  
  
  A              <- growth_params_species$A
  W0             <- growth_params_species$W0
  kU             <- growth_params_species$kU
  d              <- growth_params_species$d
  
  
  # Age estimation of average individual at study begin
  # Time needs to be in'days' for the growth curve to work properly
  ##### IMPORTANT: IF ERROR HERE THEN CHECK THAT BW_study IS NOT EMPTY AND W0 < BW_study < A
  age_est <- pracma::bisect(function(x) A*(1+((W0/A)^(1-d) - 1)*exp(-kU*(x/24 )/(d^(d/(1-d)))))^(1/(1-d)) - BW_init,
                            a= 0,
                            b= 24*100000)
  AGE <- round(age_est$root,2)   # Age in hours

  
  ############ PBK Simulation ================================
  ####  Input into PBK
  #### Physiological parameters are divided by adult population BW and then rescaled by growth inside the model
  
  params.all <- cbind(FA = FA ,                    # fractional absorption from gut
                      KA = KA ,                    # absorption rate from lumen into portal vein (h-1)
                      BP = BP ,                    # blood:plasma ratio
                      fup = fup ,                  # fraction unbound in plasma
                      cl_liver = cl_liver,            # clearance (L/h)
                      Km = Km,
                      Vmax = Vmax,
                      cl_renal = cl_renal ,            # GFR (L/h/kg)
                      cl_total = cl_total,         # systemic clearance L/h/kg 
                      Kresorp = Kresorp,             # tubular resorption
                      BW_init = BW_init ,                    # body weight (kg)
                      QCARD_init = QCARD/BW  ,             # cardiac output (L/h)
                      QGUT_init = QGUT/BW ,                # L/h
                      VGUT_init = VGUT/BW  ,               # L
                      QLIVER_init = QLIVER/BW ,            # L/h
                      VLIVER_init = VLIVER/BW  ,           # L
                      QADIPOSE_init = QADIPOSE/BW ,        # L/h
                      VADIPOSE_init = VADIPOSE/BW ,        # L
                      QBONE_init = QBONE/BW ,              # L
                      VBONE_init = VBONE/BW ,              # L/h
                      QBRAIN_init = QBRAIN/BW,             # L
                      VBRAIN_init = VBRAIN/BW,             # L/h
                      QHEART_init = QHEART/BW ,            # L/h
                      VHEART_init = VHEART/BW ,           # L
                      QKIDNEY_init = QKIDNEY/BW ,          # L/h
                      VKIDNEY_init = VKIDNEY/BW  ,         # L
                      QLUNG_init = QLUNG/BW ,              # L/h
                      VLUNG_init = VLUNG/BW  ,             # L
                      QMUSCLE_init = QMUSCLE/BW ,          # L/h
                      VMUSCLE_init = VMUSCLE/BW  ,         # L
                      QOTHER_init = QOTHER/BW ,            # L/h
                      VOTHER_init = VOTHER/BW  ,           # L
                      VBLOOD_init = VBLOOD/BW ,            # L
                      Qproduct = Qproduct ,              # L/h
                      Qurine = Qurine ,            # L/h
                      Qbile = Qbile,
                      PC_liver = PC_liver   ,      # partition coefficient liver:blood
                      PC_kidney = PC_kidney   ,    # partition coefficient kidney:blood
                      PC_adipose = PC_adipose   ,  # partition coefficient adipose:blood
                      PC_bone = PC_bone ,          # partition coefficient bone:blood
                      PC_brain = PC_brain ,        # partition coefficient brain:blood
                      PC_heart = PC_heart ,        # partition coefficient heart:blood
                      PC_gut = PC_gut,             # partition coefficient gut:blood
                      PC_lung = PC_lung,           # partition coefficient lung:blood
                      PC_muscle = PC_muscle,       # partition coefficient muscle:blood
                      PC_other = PC_other,         # partition coefficient mammary/reproductive organ :blood
                      time.step = time.step,       # for Vurine, Vproduct
                      Metabolism = Metabolism,     # 
                      Clearance = Clearance,
                      MW = MW,
                      AGE = AGE,                   # h
                      kU = kU,                     # Growth curve parameter
                      A = A,                       # Growth curve parameter
                      W0 = W0,                     # Growth curve parameter
                      d = d                        # Growth curve parameter
  )
  
  #### Inital amounts
  inits <- c(
    "ALUMEN"     = 0,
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
      et(dose = scenario$Dose[k]*mean(params.all[,"BW_init"]), cmt = "ABLOOD", nbr.doses = nbr.doses, dosing.interval = interval) %>%
      et(seq(from = time.start, to = time.end, by = time.step))
  } else { #oral
    ev <- eventTable(amount.units = amount.units, time.units = time.units) %>%
      #et(dose = scenario$Dose[k]*mean(params.all[,"BW_init"])*params.all[,"FA"], cmt = "ALUMEN", nbr.doses = nbr.doses, dosing.interval = interval) %>%
      # Default dosing compartment in rxode is the by default the first listed compartment
      
      et(seq(from = time.start, to = time.end, by = time.step))
    phase_length = c(14,14,21,14,14)
    doses = c(1.874, 2.409, 3.613, 4.550, 5.353)*params.all[,"FA"]
    current_time = 13
    for (i in 1:5){
      for (j in 1:phase_length[i]){
        current_time <- current_time + 1
        ev <- ev %>%
         et(time = current_time*24, dose = doses[i]*params.all[,"FA"], cmt = "ALUMEN")
      }
    }
  }
  
  #### Model code
  PBK <- RxODE({ 
    #### GROWTH
    # Growth curve (time needs to be in days for the growth curve to work)
    BW_growth =  A*(1+((W0/A)^(1-d) - 1)*exp(-kU*(time/24 + AGE/24 )/(d^(d/(1-d)))))^(1/(1-d))
    
    # SCALE BY DYNAMIC BW:
    # Proportionally rescale with growth
    QCARD         = QCARD_init*BW_growth           
    QGUT          = QGUT_init*BW_growth  
    VGUT          = VGUT_init*BW_growth                
    QLIVER        = QLIVER_init*BW_growth            
    VLIVER        = VLIVER_init*BW_growth            
    QADIPOSE      = QADIPOSE_init*BW_growth        
    VADIPOSE      = VADIPOSE_init*BW_growth        
    QBONE         = QBONE_init*BW_growth              
    VBONE         = VBONE_init*BW_growth          
    QBRAIN        = QBRAIN_init*BW_growth             
    VBRAIN        = VBRAIN_init*BW_growth             
    QHEART        = QHEART_init*BW_growth            
    VHEART        = VHEART_init*BW_growth           
    QKIDNEY       = QKIDNEY_init*BW_growth          
    VKIDNEY       = VKIDNEY_init*BW_growth         
    QLUNG         = QLUNG_init*BW_growth               
    VLUNG         = VLUNG_init*BW_growth               
    QMUSCLE       = QMUSCLE_init*BW_growth          
    VMUSCLE       = VMUSCLE_init*BW_growth         
    QOTHER        = QOTHER_init*BW_growth            
    VOTHER        = VOTHER_init*BW_growth           
    VBLOOD        = VBLOOD_init*BW_growth            
    
    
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
    
    product             = Qproduct*C_other;#*fup ;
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
        )/QCARD;
    
    CV_plasma          = CV/BP ; 
    CV_plasma_free     = CV_plasma * fup ; 
    CA                 = ABLOOD/VBLOOD ; 
    
    cl_ren_BW          = cl_renal*BW_growth 
    Vurine             = Qurine*time.step # volume per time step
    C_urine            = AURINE/Vurine ;
    

    ## Clearance == 0 -> use intrinsic hepatic clearance + renal clearance, Clearance == 1 -> Total clearance L/h
    if (Clearance == 0){
      cl_sys         = 0
      ## Metabolism == 0 ->  cl_liver L/h
      ## Metabolism == 1 -> Michaelis-menten kinetics
      if (Metabolism == 0){
        met = cl_liver*ALIVER#C_liver*fup
      } else {
        met = Vmax*MW/60*C_liver*fup/(Km*MW+C_liver*fup) # Michaelis menten
        # [C_liver] = mass/L
        # [Vmax*MW/60] = mol/min*mass/mol/60 = mass/min/60 = mass/h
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
    
  

    
    bile               = Qbile*CV_liver # [Qbile] = L/h, [CV_liver] = mass/L -> [bile] = mass/h

    # ODEs
    d/dt(ALUMEN)      = - KA * ALUMEN + bile  ;
    d/dt(ABSORB)      = KA * ALUMEN - bile     ; # For mass balance
    d/dt(AGUT)        = QGUT * (CA - CV_gut) + KA * ALUMEN;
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
    d/dt(AOTHER)      = QOTHER*(CA-CV_other) - product; # mammary gland / ovary
    d/dt(APRODUCT)    = product - product_ex ; # milk/egg  #product_ex: constant excretion of milk or egg
    d/dt(APRODUCTex)  = product_ex ; # For mass balance
    d/dt(ABLOOD)      = QCARD*(CV-CA) - cl_sys;
    d/dt(SYSCL)       = cl_sys; # systemic clearance, for mass balance
    d/dt(ABLOOD2)     = -QCARD*(CV-CA) + cl_sys ; #For IV mass balance
    d/dt(MassBal)     = ABSORB - (AMET+AGUT+ALIVER+AADIPOSE+ABRAIN+ABONE+AKIDNEY+AURINE+AURINEex+AMUSCLE+AHEART+ALUNG+ABLOOD+SYSCL+AOTHER+APRODUCT+APRODUCTex) ; # Oral exposure
    d/dt(MassBalIV)   = ABLOOD2 - (AMET+AGUT+ALIVER+AADIPOSE+ABRAIN+ABONE+AKIDNEY+AURINE+AURINEex+AMUSCLE+AHEART+ALUNG+AOTHER+APRODUCT+APRODUCTex+ALUMEN+SYSCL) ;# IV
    d/dt(AUC_CV)      = CV;
  })

  print(PBK)

  # Store PBK results in a list, for each scenario
  pbk_results[[k]]        <- rxSolve(PBK, params.all, ev)
  names(pbk_results)[k]   <- paste0(scenario$Species[k],'_',scenario$Substance[k],'_',scenario$Exposure[k],'_',scenario$Dose[k])

}


#######################################
#######################################
#### Plot and save data

####

plot_list <- vector(mode='list', length=length(pbk_results))

# Plot each scenario with the selected variable on the y-axis


for(j in seq_along(pbk_results)){
  selected<-"C_liver"  # select what to save/plot, see also:  names(pbk_results[[j]])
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
  
  plot_res <-  
    ggplot()+
    theme_classic() +
    # geom_line(data = plot_data, aes(x=time/24, y=P2.5), linetype = "dashed")+
    geom_line(data = plot_data, aes(x=time/24, y=P50), color = "green", size = 1.2)+
    # geom_line(data = plot_data, aes(x=time/24, y=P97.5), linetype = "dashed") +
    labs(y = "Conc. in liver [ng/kg]",
         x = "Time (d)")  +
    theme(axis.text = element_text(size=22),
          axis.title = element_text(size=24))  +
    geom_point(aes(x = 161, y = 2.62*0.1), color = "red", size = 4) +
    ggtitle("TCDD, DG 10")
  print(plot_res)
  
  selected<-"C_adipose"  # select what to save/plot, see also:  names(pbk_results[[j]])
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
  
  plot_res <-  
    ggplot()+
    theme_classic() +
    # geom_line(data = plot_data, aes(x=time/24, y=P2.5), linetype = "dashed")+
    geom_line(data = plot_data, aes(x=time/24, y=P50), color = "green", size = 1.2)+
    # geom_line(data = plot_data, aes(x=time/24, y=P97.5), linetype = "dashed") +
    labs(y = "Conc. in adipose [ng/kg]",
         x = "Time (d)")  +
    theme(axis.text = element_text(size=22),
          axis.title = element_text(size=24))  +
    geom_point(aes(x = 91, y = 8.01*0.93), color = "red", size = 4) +
    geom_point(aes(x = 126, y = 1.55*0.93), color = "red", size = 4) +
    geom_point(aes(x = 161, y = 0.64 *0.93), color = "red", size = 4) +
    ggtitle("TCDD, DG 10")
  print(plot_res)
  print(sapply(plot_data, max, na.rm = TRUE))
  
  # 
  # Save if desired 
  # saveRDS(plot_data, paste0("..\\Figures\\",scenario$Species[j],"\\",name_scenario,".rds"))
}
