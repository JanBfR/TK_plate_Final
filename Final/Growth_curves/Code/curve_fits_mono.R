rm(list = ls())


#### Import various growth data curves from data
library(ggplot2)
library(ggpubr)
library(dplyr)
library(purrr)
library(aomisc)
library(nlstools)
library(nlme)
source("auxiliary\\data_import.R")
source('auxiliary\\eval.R')



RMSE <- function(x) sqrt(mean(resid(x)^2))


func_mono <- function(x, kU, A, W0) A*(1+((W0/A)^(1-0) - 1)*exp(-kU*x/(0^(0/(1-0)))))^(1/(1-0))


# species <- c( "dairy_cattle", 'beef_cattle', 'swine', 'broiler_chicken_M', 'broiler_chicken_F', "laying_hen", "sheep" )
species <- 'dairy_cattle'


{
  data_species <- data_import("..\\Data\\growth_data_all.xlsx", sheets = species)[[1]]
  
  data_species <- data_species %>% group_by(Breed) %>% filter(n()>5) %>% ungroup()
  
  data_species_x_y <- data_species %>% dplyr::select(Species, Breed, Time_days, Mean_BW_kg) %>% dplyr::rename(x = Time_days, y = Mean_BW_kg) 
  
  if(species %in% 'dairy_cattle') data_species_x_y <- data_species_x_y %>% filter(x <= 800)
  if(species %in% 'sheep') data_species_x_y <- data_species_x_y %>% filter(x <= 500)
  
  
  ggplot(data_species_x_y) + geom_point(aes(x,y,color=Breed))
  
  
  
  
  
  ##### Initial values from function nlsList
  nls_list_mono <- readRDS(paste0('..//Data//Initial_fits//nlslist_negExp_',species,'.rds'))

  
  

  inits_mono <- coef(nls_list_mono)


  
  # mono
  for(i in 1:ncol(inits_mono)){
    inits_mono[is.na(inits_mono[,i]), i] <- mean(inits_mono[,i], na.rm = TRUE)
  }
  
  
}

###### EXCLUDE JERSEY CATTLE
inits_mono <- inits_mono %>% filter(!(row.names(inits_mono) %in% 'Jersey') )
if(species %in% 'dairy_cattle') species <- paste0(species, '_no_jersey')



# mono
mono_unweighted <- gnls(y ~ func_mono(x,kU,A,W0),
              data = data_species_x_y %>% filter(Breed %in% row.names(inits_mono)),
              params = list(kU ~ 1, A  ~1, W0 ~1),
              start=
                c(mean(inits_mono$kU), 
                  mean(inits_mono$A), 
                  mean(inits_mono$W0)
                )
              ,control = gnlsControl(
                nlsTol = 0.1, 
                                     maxIter = 1000)
)


model_mono_pooled <- update(mono_unweighted  
                       ,weights= varPower(form=~fitted(.))
)

# Plot
coefs_mono_pooled <- coef(model_mono_pooled)
coefs_mono_pooled_df <- data.frame(
  Breed = row.names(inits_mono),
  kU = unname(rep(coefs_mono_pooled['kU'], nrow(inits_mono))),
  A = unname(rep(coefs_mono_pooled['A'], nrow(inits_mono))),
  W0 = unname(rep(coefs_mono_pooled['W0'], nrow(inits_mono))),
  d = unname(rep(coefs_mono_pooled['d'], nrow(inits_mono)))
)

function_layer_mono_pooled <- coefs_mono_pooled_df %>%
  purrr::pmap(function(kU,A, W0, Breed, ...) {
    geom_function(data = dplyr::mutate(coefs_mono_pooled_df, Breed = .env$Breed),
                  fun = func_mono,
                  args = list(kU,A, W0),
                  size = 0.6
                  
                  , mapping = aes(linetype = '3')
                  )
  })

# saveRDS(model_mono_pooled, paste0('..\\Results\\Modelfits\\Optimal_fits_pooled\\mono_',species,'_pooled.rds'))
# saveRDS(coefs_mono_pooled_df, paste0('..\\Results\\Modelfits\\Optimal_fits_pooled\\mono_',species,'_pooled_coefs.rds'))

ggplot() + 
  geom_point(data = data_species_x_y, aes(x,y,color=Breed), size = 0.5)+
  function_layer_mono_pooled

plot(model_mono_pooled, residuals(.,type='p')~fitted(.))
plot(Variogram(model_mono_pooled, form = ~x, maxDist = 600))
qqnorm(model_mono_pooled, ~resid(.,type='n'), abline = c(0,1))



# Breed specific
model_mono_breed_specific <- gnls(y ~ func_mono(x,kU,A,W0),
                    data = data_species_x_y %>% filter(Breed %in% row.names(inits_mono)),
                    params = list(kU ~ Breed-1, A  ~ Breed-1, W0 ~ Breed-1),
                    start=
                      c(inits_mono[,1],inits_mono[,2], inits_mono[,3])
                    ,control = gnlsControl(
                      nlsTol = 0.1
                                           # , tolerance = 100
                    )
)
{
  coefs_mono_breed_specific <- coef(model_mono_breed_specific)
  coefs_mono_breed_specific_df <- data.frame(
    Breed = row.names(inits_mono),
    kU = unname(coefs_mono_breed_specific[grepl( "kU.", names(coefs_mono_breed_specific), fixed = TRUE)]),
    A = unname(coefs_mono_breed_specific[grepl( "A.", names(coefs_mono_breed_specific), fixed = TRUE)]),
    W0 = unname(coefs_mono_breed_specific[grepl( "W0.", names(coefs_mono_breed_specific), fixed = TRUE)])
  )
  
  function_layer_mono_breed_specific <- coefs_mono_breed_specific_df %>%
    purrr::pmap(function(kU,A, W0, Breed, ...) {
      geom_function(data = dplyr::mutate(coefs_mono_breed_specific_df, Breed = .env$Breed),
                    fun = func_mono,
                    args = list(kU,A, W0),
                    size = 0.4,
                    mapping = aes(linetype = '3')
      )
    })
  
  
  
  ggplot() + 
    geom_point(data = data_species_x_y, aes(x,y,color=Breed))+
    function_layer_mono_breed_specific +
    facet_wrap(~Breed, nrow = 5) +
    xlim(0, 900)
  
  
  # saveRDS(model_mono_breed_specific, paste0('..\\Results\\Modelfits\\Optimal_fits_breed_specific\\mono_',species,'_breed.rds'))
  # saveRDS(coefs_mono_breed_specific_df, paste0('..\\Results\\Modelfits\\Optimal_fits_breed_specific\\mono_',species,'_breed_coefs.rds'))
}

