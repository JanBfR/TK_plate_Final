
rm(list = ls()) # Clear workspace
#===================================================================
# Generic model for TK Plate 2.0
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
            'cattle_dairy'
            # 'goat'
            # 'sheep_dairy'
            # 'cattle_beef'
            # 'swine'
            # 'broiler',
            # 'laying_hen'
            )

substances<-c(
              # 'pfos'
              # 'anagyrine'
  'TCDD'
              )

exposure<-c(
            'oral'
            # 'iv'
            )

# Dose: 
dose <- c(
        # 9.09,
        # 0.02
  '0.00118'
  )



####
# Simulation parameters===============
time.units  <- "h"
time.step   <- 1            # time step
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
                  'pc_skin',
                  'pc_rest',
                  'pc_other',
                  'Kresorp',
                  'Metabolism',
                  'Clearance',
                  'Inflammation' # not implemented yet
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
  KA                  <- scenario$KA[k]                   #absorption rate constant from lumen into portal vein (h-1)
  BP                  <- scenario$BP[k]             # blood plasma ratio default is 1
  fup                 <- scenario$fup[k]               #default unbound plasma concentration is 1, this value is from qivivetool.wur.nl
  Kresorp             <- scenario$Kresorp[k]              #L/h re-absorption from urine back to kidney
  cl_liver            <- scenario$cl_liver[k]         # L/h
  Km                  <- scenario$Km[k]               # mol/L
  Vmax                <- scenario$Vmax[k]           # mol/min
  cl_total            <- scenario$cl_total[k]       # L/h/kg
  ####
  MW                  <- scenario$MW[k]         # Molecular weight g/mol
  ####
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
  PC_skin     <- scenario$pc_skin[k]                  # partition coefficient skin:blood
  PC_rest     <- scenario$pc_rest[k]
  PC_other    <- scenario$pc_other[k]                  # partition coefficient mammary gland:blood  and reprod:blood
  
  # Options
  Metabolism     <- scenario$Metabolism[k]                # Metabolism == 0 -> cl_liver L/h, Metabolism == 1 -> Michaelis menten
  Clearance      <- scenario$Clearance[k]                # Clearance == 0 -> use intrinsic hepatic clearance + renal clearance, Clearance == 1 -> Total clearance L/h
  Inflammation   <- scenario$Inflammation[k]                # Not implemented yet
  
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
  QSKIN     <- physiological_data$skin.flow           # L/h
  VSKIN     <- physiological_data$skin.mass           # L
  QLUNG     <- physiological_data$lung.flow              # L/h
  VLUNG     <- physiological_data$lung.mass              # L
  QREST     <- physiological_data$rest.flow              # L/h
  VREST     <- physiological_data$rest.mass              # L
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
  cl_liver      <- cl_liver_var
  
  ka_var        <- rlnorm(nrow(physiological_data),log(KA),log(GSD1))
  KA            <- ka_var
  
  Kresorp_var   <- rlnorm(nrow(physiological_data),log(Kresorp),log(GSD1))
  Kresorp       <- Kresorp_var

  ####
  
  ############ PBK Simulation ================================
  ####  Input into PBK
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
                      BW = BW ,                    # body weight (kg)
                      QCARD = QCARD  ,             # cardiac output (L/h)
                      QGUT = QGUT ,                # L/h
                      VGUT = VGUT  ,               # L
                      QLIVER = QLIVER ,            # L/h
                      VLIVER = VLIVER  ,           # L
                      QADIPOSE = QADIPOSE ,        # L/h
                      VADIPOSE = VADIPOSE ,        # L
                      QBONE = QBONE ,              # L
                      VBONE = VBONE ,              # L/h
                      QBRAIN = QBRAIN,             # L
                      VBRAIN = VBRAIN,             # L/h
                      QHEART = QHEART ,            # L/h
                      VHEART = VHEART  ,           # L
                      QKIDNEY = QKIDNEY ,          # L/h
                      VKIDNEY = VKIDNEY  ,         # L
                      QLUNG = QLUNG ,              # L/h
                      VLUNG = VLUNG  ,             # L
                      QMUSCLE = QMUSCLE ,          # L/h
                      VMUSCLE = VMUSCLE  ,         # L
                      QSKIN = QSKIN,               # L/h
                      VSKIN = VSKIN,               # L
                      QREST = QREST,               # L/h
                      VREST = VREST,               # L
                      QOTHER = QOTHER ,            # L/h
                      VOTHER = VOTHER  ,           # L
                      VBLOOD = VBLOOD ,            # L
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
                      PC_skin = PC_skin,           # partition coefficient skin:blood
                      PC_rest = PC_rest,           # partition coefficient rest:blood
                      PC_other = PC_other,         # partition coefficient mammary/reproductive organ :blood
                      time.step = time.step,       # for Vurine, Vproduct
                      Metabolism = Metabolism,     # 0 or 1
                      Clearance = Clearance,       # 0 or 1
                      Inflammation = Inflammation, # 0 or 1
                      MW = MW                      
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
    "ASKIN"      = 0,
    "AREST"      = 0,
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
      et(dose = scenario$Dose[k]*mean(params.all[,"BW"]), cmt = "ABLOOD", nbr.doses = nbr.doses, dosing.interval = interval) %>%
      et(seq(from = time.start, to = time.end, by = time.step))

    
  }else{ #oral
    ev <- eventTable(amount.units = amount.units, time.units = time.units) %>%
      et(dose = scenario$Dose[k]*mean(params.all[,"BW"])*params.all[,"FA"], cmt = "ALUMEN", nbr.doses = nbr.doses, dosing.interval = interval) %>%
      # Default dosing compartment in rxode is the by default the first listed compartment
      et(seq(from = time.start, to = time.end, by = time.step))
  } 
  
  
  #### Model code
  PBK <- RxODE({ 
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
    
    C_skin              = ASKIN/VSKIN
    CV_skin             = C_skin/PC_skin*BP
    
    C_kidney            = AKIDNEY/VKIDNEY  ;
    CV_kidney           = C_kidney/PC_kidney*BP ;
    
    C_lung              = ALUNG/VLUNG  ;
    CV_lung             = C_lung/PC_lung*BP ;
    
    C_rest              = AREST/VREST
    CV_rest             = C_rest/PC_rest*BP
    
    C_other             = AOTHER/VOTHER ;
    CV_other            = C_other/PC_other*BP ;
    
    product             = Qproduct*C_other*fup ;
    Vproduct            = Qproduct*time.step  # volume per time step
    C_product           = APRODUCT/Vproduct ;
    product_ex          = C_product*Qproduct ;
    
    CV = ((QLIVER + QGUT)*CV_liver
        + QADIPOSE*CV_adipose 
        + QBONE*CV_bone
        + QBRAIN*CV_brain
        + QHEART*CV_heart
        + QKIDNEY*CV_kidney
        + QLUNG*CV_lung
        + QMUSCLE*CV_muscle
        + QSKIN*CV_skin
        + QREST*CV_rest
        + QOTHER*CV_other
        )/QCARD;
    
    CV_plasma          = CV/BP ; 
    CV_plasma_free     = CV_plasma * fup ; 
    CA                 = ABLOOD/VBLOOD ; 
    
    Vurine             = Qurine*time.step # volume per time step
    C_urine            = AURINE/Vurine ;
    

    ## Clearance == 0 -> use intrinsic hepatic clearance + renal clearance, Clearance == 1 -> Total clearance L/h
    if (Clearance == 0){
      cl_sys         = 0
      ## Metabolism == 0 ->  cl_liver L/h
      ## Metabolism == 1 -> Michaelis-menten kinetics
      if (Metabolism == 0){
        met = cl_liver*C_liver*fup
      } else {
        met = Vmax*MW*60*C_liver*fup/(Km*MW+C_liver*fup) # Michaelis menten
                                                                  # [C_liver] = mass/L
                                                                  # [Vmax*MW] = mol/min*mass/mol * min/min = 60*mass/h
                                                                  # [Km*MW] = mol/L*mass/mol = mass/L
      } 
      urine              = cl_renal*BW*CV_plasma_free ; # L/h/kg *kg * mass/L = mass/h
      ur_ex              = C_urine*Qurine ;
      urine_resorp       = Kresorp*C_urine # Kresorp L/h 
      
    } else {
      cl_sys        = cl_total*CV_plasma*BW
      met           = 0
      urine         = 0
      ur_ex         = 0
      urine_resorp  = 0
    }
    

    
    bile               = Qbile*CV_liver # [Qbile] = L/h, [CV_liver] = mass/L -> [bile] = mass/h

    # ODEs
    d/dt(ALUMEN)      = - KA * ALUMEN + bile   ;
    d/dt(ABSORB)      = KA * ALUMEN - bile  ; # For mass balance
    d/dt(AGUT)        = QGUT * (CA - CV_gut) + KA * ALUMEN;
    d/dt(ALIVER)      = QLIVER*(CA-CV_liver) + QGUT*(CV_gut-CV_liver) - met - bile;
    d/dt(AMET)        = met ; # For mass balance
    d/dt(AADIPOSE)    = QADIPOSE*(CA-CV_adipose) ;
    d/dt(ABONE)       = QBONE*(CA-CV_bone) ;
    d/dt(ABRAIN)      = QBRAIN*(CA-CV_brain) ;
    d/dt(AHEART)      = QHEART*(CA-CV_heart) ;
    d/dt(ALUNG)       = QLUNG*(CA-CV_lung) ;
    d/dt(AMUSCLE)     = QMUSCLE*(CA-CV_muscle) ;       #+ KS * INSITE ;
    d/dt(ASKIN)       = QSKIN*(CA-CV_skin) 
    d/dt(AREST)       = QSKIN*(CA-CV_rest)
    d/dt(AKIDNEY)     = QKIDNEY*(CA-CV_kidney) - urine + urine_resorp;
    d/dt(AURINE)      = urine - ur_ex - urine_resorp  ;
    d/dt(AURINEex)    = ur_ex  ; # For mass balance
    d/dt(AOTHER)      = QOTHER*(CA-CV_other) - product ; # mammary gland / ovary
    d/dt(APRODUCT)    = product - product_ex ; # milk/egg  #product_ex: constant excretion of milk or egg
    d/dt(APRODUCTex)  = product_ex ; # For mass balance
    d/dt(ABLOOD)      = QCARD*(CV-CA) - cl_sys;
    d/dt(SYSCL)       = cl_sys; # systemic clearance, for mass balance
    d/dt(ABLOOD2)     = -QCARD*(CV-CA) + cl_sys ; #For IV mass balance
    d/dt(MassBal)     = ABSORB - (AMET+AGUT+ALIVER+AADIPOSE+ABRAIN+ABONE+AKIDNEY+AURINE+AURINEex+AMUSCLE+ASKIN+AHEART+ALUNG+ABLOOD+SYSCL+AOTHER+APRODUCT+APRODUCTex) ; # Oral exposure
    d/dt(MassBalIV)   = ABLOOD2 - (AMET+AGUT+ALIVER+AADIPOSE+ABRAIN+ABONE+AKIDNEY+AURINE+AURINEex+AMUSCLE+ASKIN+AHEART+ALUNG+AOTHER+APRODUCT+APRODUCTex+ALUMEN+SYSCL) ;# IV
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
selected<-"MassBal"  # select what to save/plot, see also:  names(pbk_results[[j]])
####

plot_list <- vector(mode='list', length=length(pbk_results))

# Plot each scenario with the selected variable on the y-axis

for(j in seq_along(pbk_results)){
  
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
  
  plot_res <-  ggplot()+
    theme_classic() +
    # geom_line(data = plot_data, aes(x=time/24, y=P2.5), linetype = "dashed")+
    geom_line(data = plot_data, aes(x=time/24, y=P50), color = "red", size = 1.2)+
    # geom_line(data = plot_data, aes(x=time/24, y=P97.5), linetype = "dashed") +
    labs(y = selected,
         x = "Time (d)")  +
    theme(axis.text = element_text(size=22),
          axis.title = element_text(size=24))  +
    ggtitle(name_scenario)
  
  print(plot_res)
  # 
  # Save if desired 
  # saveRDS(plot_data, paste0("..\\Figures\\",scenario$Species[j],"\\",name_scenario,".rds"))
}
