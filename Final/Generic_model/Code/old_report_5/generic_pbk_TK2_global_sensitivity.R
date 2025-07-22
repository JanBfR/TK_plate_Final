
rm(list = ls()) # Clear workspace
#===================================================================
# Generic model for TK Plate 2.0
# Global sensitivity analysis for a number of parameters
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
library("sensitivity") # For sensitivity analysis

#### For users: Change following inputs to simulate different scenarios
# Inputs are species, substance, exposure, dose
# Multiple scenarios can be simulated sequentially
# see 'input_substance_parameters_exposure.csv'
# feel free to add additional scenarios in the .csv file, if data is available

species<- c(
            # 'cattle_dairy'
            # 'goat'
            # 'sheep_dairy'
            'cattle_beef'
            # 'swine'
            # 'broiler',
            # 'laying_hen'
            )

substances<-c(
              # 'pfos'
              'anagyrine'
              )

exposure<-c(
            'oral'
            # 'iv'
            )

# Dose (per kg)
dose <- c(
        # 0.098,
        0.02
        # 0.0221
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
  Vmax                <- scenario$Vmax[k]           # 
  cl_total            <- scenario$cl_total[k]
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

  ############### GLOBAL SENSITIVITY ANALYSIS #############################
  #### Parameters to be varied
  # Don't vary tissue specific flows since they are dependent on QCARD, and already fixed through the imported population
  # Qurine, Qbile, Qproduct are not dependent on Qcard
  # Other parameters can be added as desired
  
  pars_gsa <- cbind(                   
    KA = KA ,                    # absorption rate from lumen into portal vein (h-1) 
    fup = fup ,                  # fraction unbound in plasma
    cl_liver = cl_liver ,            # clearance (L/h)
    cl_renal = cl_renal ,            # GFR (L/h)
    Kresorp = Kresorp,
    Qurine = Qurine ,            # L/h
    Qbile = Qbile,
    Qproduct = Qproduct                        # L/h milk/egg
  )
  
  
  #### Sobol matrices
  columnnames <- c(colnames(pars_gsa))

  #We should check the values of parameters that have an upper bound
  #e.g. fractional gut absorption, fraction unbound
  # plusminus 10%
  Mean<-pars_gsa
  Lower<-Mean-0.1*Mean
  Upper <- Mean + 0.1*Mean
  
  #create data frames for population
  
  n_sim<- 1000 #number of iterations
  
  
  X1 <- matrix(NA,n_sim, length(columnnames))
  # Add column names for every variable
  colnames(X1) <- c(paste(columnnames))
  X1 <- as.data.frame(X1)
  
  X2 <- matrix(NA,n_sim, length(columnnames))
  # Add column names for every variable
  colnames(X2) <- c(paste(columnnames))
  X2 <- as.data.frame(X2)
  
  
  
  for(i in 1:length(columnnames)){
    set.seed(10) # Reproducibility
    
    X1[,i] <- runif(n_sim, min = Lower[,i], max = Upper[,i])
    
    X2[,i] <- runif(n_sim, min = Lower[,i], max = Upper[,i])
    
  }
  
  
  #Sobol design
  nboot = 1000
  sa <- soboljansen(model = NULL, X1, X2, nboot, conf = 0.95)
  # nrows sa$X = n_sim*(number of par + 2)
  params.SA <- sa$X
  params.SA2 <- sa$X
  
  #################################################################
  ############ PBK Simulation ================================
  ####  Input into PBK
  #### All parameters with 'params.SA' are varied by GSA
  params.all <- cbind(FA = FA ,                    # fractional absorption from gut
                      KA = params.SA$KA ,                    # absorption rate from lumen into portal vein (h-1)
                      BP = BP ,                    # blood:plasma ratio
                      fup = params.SA$fup ,                  # fraction unbound in plasma
                      cl_liver = params.SA$cl_liver,            # clearance (L/h)
                      Km = Km,
                      Vmax = Vmax,
                      cl_renal = params.SA$cl_renal ,            # GFR (L/h/kg)
                      cl_total = cl_total,         # systemic clearance L/h/kg 
                      Kresorp = params.SA$Kresorp,             # tubular resorption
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
                      QOTHER = QOTHER ,            # L/h
                      VOTHER = VOTHER  ,           # L
                      VBLOOD = VBLOOD ,            # L
                      Qproduct = params.SA$Qproduct ,              # L/h
                      Qurine = params.SA$Qurine ,            # L/h
                      Qbile = params.SA$Qbile,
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
                      Inflammation = Inflammation, 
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
      # et(dose = scenario$Dose[k]*mean(params.all[,"BW_init"])*params.all[,"FA"], cmt = "ALUMEN", nbr.doses = nbr.doses) %>%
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
    
    C_kidney            = AKIDNEY/VKIDNEY  ;
    CV_kidney           = C_kidney/PC_kidney*BP ;
    
    C_lung              = ALUNG/VLUNG  ;
    CV_lung             = C_lung/PC_lung*BP ;
    
    C_other             = AOTHER/VOTHER ;
    CV_other            = C_other/PC_other*BP ;
    
    product             = Qproduct*C_other*fup ;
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
    
    cl_ren_BW          = cl_renal*BW 
    Vurine             = Qurine*time.step # volume per time step
    C_urine            = AURINE/Vurine ;
    

    ## Clearance == 0 -> use intrinsic hepatic clearance + renal clearance, Clearance == 1 -> Total clearance L/h
    if (Clearance == 0){
      cl_sys           = 0
      ## Metabolism == 0 ->  cl_liver L/h
      ## Metabolism == 1 -> Michaelis-menten kinetics
      if (Metabolism == 0){
        met = cl_liver*C_liver*fup
      } else {
        met = Vmax*MW/60*C_liver*fup/(Km*MW+C_liver*fup) # Michaelis menten
        # [C_liver] = mass/L
        # [Vmax*MW/60] = mol/min*mass/mol/60 = mass/min/60 = mass/h
        # [Km*MW] = mol/L*mass/mol = mass/L
      } 
      urine              = cl_ren_BW*CV_plasma_free ; # L/h * mass/L = mass/h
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
    d/dt(ALUMEN)      = - KA * ALUMEN + bile  ;
    d/dt(ABSORB)      = KA * ALUMEN - bile     ; # For mass balance
    d/dt(AGUT)        = QGUT * (CA - CV_gut) + KA * ALUMEN ;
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


for(j in seq_along(pbk_results)){
 
  #### Graphs sensitivity ####
  # solve.pbk$vec_t=rep(seq(time.start,time.end,time.step),times=(nrow(params.SA2)))
  solve.pbk.sa <- pbk_results[[k]][c("time","CV_plasma")]
  
  
  # Sobol analysis plot blood
  # Set extraction time points
  # Must be multiples of time step
  # Starting time needs to be > 0
  t_A <- seq(time.step,time.end,10*time.step)
  
  par(mfrow=c(1,1), las=2, cex=0.7)
  FOI          = TI          = TI.borninf           = TI.bornsup          = matrix(NA, nrow = length(columnnames), ncol = length(t_A))
  rownames(FOI)= rownames(TI)= rownames(TI.borninf) = rownames(TI.bornsup)= columnnames
  
  
  
  
  for(i in seq_along(t_A)){
    print(i)
    # Manipulates 'sa'
    tell(x = sa, y = solve.pbk.sa[which(solve.pbk.sa[,"time"]==t_A[i]),][,2], nboot = nboot, conf = 0.95)
    FOI[,i]       = sa$S[,1]    #First order indices
    TI[,i]        = sa$T[,1]    #Total indices
    TI.borninf[,i] = sa$T[,4]   #Lower CL total indices
    TI.bornsup[,i] = sa$T[,5]   #Upper CL total indices
    
  }
  
  # First order indices as function of time steps
  FOI<-FOI[order(FOI[,1], decreasing = T),]
  FOI_plot_dat <- reshape::melt(as.matrix(FOI))
  FOI_plot <- ggplot2::ggplot(FOI_plot_dat,aes(x=X2, y= value)) + ggplot2::geom_line(aes(colour = factor(X1)
                                                                                         # , linetype = Pct, size = Pct
  )) + ggplot2::theme(legend.position="none") +facet_wrap(~X1)  + ggtitle("FOI")
  print(FOI_plot)
  
  
  # Total indices as function of time steps
  TI<-TI[order(TI[,1], decreasing = T),]
  TI_plot_dat <- reshape::melt(as.matrix(TI))
  
  TI_plot <- ggplot2::ggplot(TI_plot_dat,aes(x=X2, y= value)) + ggplot2::geom_line(aes(colour = factor(X1)
  )) +
    facet_wrap(~X1) + ggplot2::theme(legend.position="none") + ggtitle("TI")
  
  print(TI_plot)
  
}
