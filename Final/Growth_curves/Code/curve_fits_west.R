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


func_west <- function(x, kU, A, W0) A*(1+((W0/A)^(1-3/4) - 1)*exp(-kU*x/((3/4)^(3/4/(1-3/4)))))^(1/(1-3/4))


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
  nls_list_west <- readRDS(paste0('..//Data//Initial_fits//nlslist_west_',species,'.rds'))

  
  

  inits_west <- coef(nls_list_west)


  
  # west
  for(i in 1:ncol(inits_west)){
    inits_west[is.na(inits_west[,i]), i] <- mean(inits_west[,i], na.rm = TRUE)
  }
  
  
}

###### EXCLUDE JERSEY CATTLE
inits_west <- inits_west %>% filter(!(row.names(inits_west) %in% 'Jersey') )
if(species %in% 'dairy_cattle') species <- paste0(species, '_no_jersey')



# west
west_unweighted <- gnls(y ~ func_west(x,kU,A,W0),
              data = data_species_x_y %>% filter(Breed %in% row.names(inits_west)),
              params = list(kU ~ 1, A  ~1, W0 ~1),
              start=
                c(mean(inits_west$kU), 
                  mean(inits_west$A), 
                  mean(inits_west$W0)
                )
              ,control = gnlsControl(
                nlsTol = 0.1, 
                                     maxIter = 1000)
)


model_west_pooled <- update(west_unweighted  
                       ,weights= varPower(form=~fitted(.))

)

# Plot
coefs_west_pooled <- coef(model_west_pooled)
coefs_west_pooled_df <- data.frame(
  Breed = row.names(inits_west),
  kU = unname(rep(coefs_west_pooled['kU'], nrow(inits_west))),
  A = unname(rep(coefs_west_pooled['A'], nrow(inits_west))),
  W0 = unname(rep(coefs_west_pooled['W0'], nrow(inits_west))),
  d = unname(rep(coefs_west_pooled['d'], nrow(inits_west)))
)

function_layer_west_pooled <- coefs_west_pooled_df %>%
  purrr::pmap(function(kU,A, W0, Breed, ...) {
    geom_function(data = dplyr::mutate(coefs_west_pooled_df, Breed = .env$Breed),
                  fun = func_west,
                  args = list(kU,A, W0),
                  size = 0.6
                  
                  , mapping = aes(linetype = '3')
                  )
  })

# saveRDS(model_west_pooled, paste0('..\\Results\\Modelfits\\Optimal_fits_pooled\\west_',species,'_pooled.rds'))
# saveRDS(coefs_west_pooled_df, paste0('..\\Results\\Modelfits\\Optimal_fits_pooled\\west_',species,'_pooled_coefs.rds'))

ggplot() + 
  geom_point(data = data_species_x_y, aes(x,y,color=Breed), size = 0.5)+
  function_layer_west_pooled



plot(model_west_pooled, residuals(.,type='p')~fitted(.))
plot(Variogram(model_west_pooled, form = ~x, maxDist = 600))
qqnorm(model_west_pooled, ~resid(.,type='n'), abline = c(0,1))



# Breed specific
model_west_breed_specific <- gnls(y ~ func_west(x,kU,A,W0),
                    data = data_species_x_y %>% filter(Breed %in% row.names(inits_west)),
                    params = list(kU ~ Breed-1, A  ~ Breed-1, W0 ~ Breed-1),
                    start=
                      c(inits_west[,1],inits_west[,2], inits_west[,3])
                    ,control = gnlsControl(
                      nlsTol = 0.1
                                           # , tolerance = 100
                    )
)
{
  coefs_west_breed_specific <- coef(model_west_breed_specific)
  coefs_west_breed_specific_df <- data.frame(
    Breed = row.names(inits_west),
    kU = unname(coefs_west_breed_specific[grepl( "kU.", names(coefs_west_breed_specific), fixed = TRUE)]),
    A = unname(coefs_west_breed_specific[grepl( "A.", names(coefs_west_breed_specific), fixed = TRUE)]),
    W0 = unname(coefs_west_breed_specific[grepl( "W0.", names(coefs_west_breed_specific), fixed = TRUE)])
  )
  
  function_layer_west_breed_specific <- coefs_west_breed_specific_df %>%
    purrr::pmap(function(kU,A, W0, Breed, ...) {
      geom_function(data = dplyr::mutate(coefs_west_breed_specific_df, Breed = .env$Breed),
                    fun = func_west,
                    args = list(kU,A, W0),
                    size = 0.4,
                    mapping = aes(linetype = '3')
      )
    })
  
  
  
  ggplot() + 
    geom_point(data = data_species_x_y, aes(x,y,color=Breed))+
    function_layer_west_breed_specific +
    facet_wrap(~Breed, nrow = 5) +
    xlim(0, 900)
  
  
  # saveRDS(model_west_breed_specific, paste0('..\\Results\\Modelfits\\Optimal_fits_breed_specific\\west_',species,'_breed.rds'))
  # saveRDS(coefs_west_breed_specific_df, paste0('..\\Results\\Modelfits\\Optimal_fits_breed_specific\\west_',species,'_breed_coefs.rds'))
}

