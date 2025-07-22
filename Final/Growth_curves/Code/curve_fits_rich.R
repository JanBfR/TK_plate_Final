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


func_rich <- function(x, kU, A, W0, d) A*(1+((W0/A)^(1-d) - 1)*exp(-kU*x/(d^(d/(1-d)))))^(1/(1-d))


# species <- c( "dairy_cattle", 'beef_cattle', 'swine', 'broiler_chicken_M', 'broiler_chicken_F', "laying_hen", "sheep" )
species <- 'laying_hen'


{
  data_species <- data_import("..\\Data\\growth_data_all.xlsx", sheets = species)[[1]]
  
  data_species <- data_species %>% group_by(Breed) %>% filter(n()>5) %>% ungroup()
  
  data_species_x_y <- data_species %>% dplyr::select(Species, Breed, Time_days, Mean_BW_kg) %>% dplyr::rename(x = Time_days, y = Mean_BW_kg) 
  
  if(species %in% 'dairy_cattle') data_species_x_y <- data_species_x_y %>% filter(x <= 800)
  if(species %in% 'sheep') data_species_x_y <- data_species_x_y %>% filter(x <= 500)
  
  
  ggplot(data_species_x_y) + geom_point(aes(x,y,color=Breed))
  
  
  
  
  
  ##### Initial values from function nlsList
  nls_list_rich <- readRDS(paste0('..//Data//Initial_fits//nlslist_richards_',species,'.rds'))

  
  

  inits_rich <- coef(nls_list_rich)


  
  # rich
  for(i in 1:ncol(inits_rich)){
    inits_rich[is.na(inits_rich[,i]), i] <- mean(inits_rich[,i], na.rm = TRUE)
  }
  
  
}

###### EXCLUDE JERSEY CATTLE
inits_rich <- inits_rich %>% filter(!(row.names(inits_rich) %in% 'Jersey') )
if(species %in% 'dairy_cattle') species <- paste0(species, '_no_jersey')



# rich
rich_unweighted <- gnls(y ~ func_rich(x,kU,A,W0, d),
              data = data_species_x_y %>% filter(Breed %in% row.names(inits_rich)),
              params = list(kU ~ 1, A  ~1, W0 ~1, d ~ 1),
              start=
                c(
                  mean(inits_rich$kU, na.rm = TRUE),
                  mean(inits_rich$A, na.rm = TRUE),
                  mean(inits_rich$W0, na.rm = TRUE),
                  mean(inits_rich$d, na.rm = TRUE)
                )
              ,control = gnlsControl(
                nlsTol = 0.1
                ,tolerance = 0.5
                ,maxIter = 1000)
)



model_rich_pooled <- update(rich_unweighted 
                       ,weights= varPower(form=~fitted(.))
)

# Plot
coefs_rich_pooled <- coef(model_rich_pooled)
coefs_rich_pooled_df <- data.frame(
  Breed = row.names(inits_rich),
  kU = unname(rep(coefs_rich_pooled['kU'], nrow(inits_rich))),
  A = unname(rep(coefs_rich_pooled['A'], nrow(inits_rich))),
  W0 = unname(rep(coefs_rich_pooled['W0'], nrow(inits_rich))),
  d = unname(rep(coefs_rich_pooled['d'], nrow(inits_rich)))
)

function_layer_rich_pooled <- coefs_rich_pooled_df %>%
  purrr::pmap(function(kU,A, W0, d, Breed, ...) {
    geom_function(data = dplyr::mutate(coefs_rich_pooled_df, Breed = .env$Breed),
                  fun = func_rich,
                  args = list(kU,A, W0,d),
                  size = 0.6
                  ,mapping = aes(linetype = c('1'))
                  
    ) 
  }) 

# saveRDS(model_rich_pooled, paste0('..\\Results\\Modelfits\\Optimal_fits_pooled\\rich_',species,'_pooled.rds'))
# saveRDS(coefs_rich_pooled_df, paste0('..\\Results\\Modelfits\\Optimal_fits_pooled\\rich_',species,'_pooled_coefs.rds'))

ggplot() + 
  geom_point(data = data_species_x_y, aes(x,y,color=Breed), size = 0.5)+
  function_layer_rich_pooled


plot(model_rich_pooled, residuals(.,type='p')~fitted(.))
plot(Variogram(model_rich_pooled, form = ~x, maxDist = 600))
qqnorm(model_rich_pooled, ~resid(.,type='n'), abline = c(0,1))



# Breed specific
model_rich_breed_specific <- gnls(y ~ func_rich(x,kU,A,W0,d),
                    data = data_species_x_y %>% filter(Breed %in% row.names(inits_rich)),
                    params = list(kU ~ Breed-1, A  ~ Breed-1, W0 ~ Breed-1, d ~ 1),
                    start=
                      c(inits_rich[,1],inits_rich[,2], inits_rich[,3],
                        mean(inits_rich[,4])
                      )
                    ,control = gnlsControl(
                      # nlsTol = 0.1
                      # , tolerance = 10000000
                    )
)

{
  coefs_rich_breed_specific <- coef(model_rich_breed_specific)
  coefs_rich_breed_specific_df <- data.frame(
    Breed = row.names(inits_rich),
    kU = unname(coefs_rich_breed_specific[grepl( "kU.", names(coefs_rich_breed_specific), fixed = TRUE)]),
    A = unname(coefs_rich_breed_specific[grepl( "A.", names(coefs_rich_breed_specific), fixed = TRUE)]),
    W0 = unname(coefs_rich_breed_specific[grepl( "W0.", names(coefs_rich_breed_specific), fixed = TRUE)]),
    d = rep(unname(coefs_rich_breed_specific[names(coefs_rich_breed_specific)=='d']), nrow(inits_rich))
    
  )
  
  function_layer_rich_breed_specific <- coefs_rich_breed_specific_df %>% 
    purrr::pmap(function(kU,A, W0, d, Breed, ...) {
      geom_function(data = dplyr::mutate(coefs_rich_breed_specific_df, Breed = .env$Breed),
                    fun = func_rich,
                    args = list(kU,A, W0, d),
                    mapping = aes(linetype = '1')
      )
    })
  
  
  
  ggplot() + 
    geom_point(data = data_species_x_y, aes(x,y,color=Breed))+
    function_layer_rich_breed_specific +
    facet_wrap(~Breed, nrow = 5) +
    xlim(0, 900)
  
  
  # saveRDS(model_rich_breed_specific, paste0('..\\Results\\Modelfits\\Optimal_fits_breed_specific\\rich_',species,'_breed.rds'))
  # saveRDS(coefs_rich_breed_specific_df, paste0('..\\Results\\Modelfits\\Optimal_fits_breed_specific\\rich_',species,'_breed_coefs.rds'))
}
  
  
  
  # Richards breed_d
  model_rich_breed_specific.1 <- gnls(y ~ func_rich(x,kU,A,W0,d),
                        data = data_species_x_y %>% filter(Breed %in% row.names(inits_rich)),
                        params = list(kU ~ Breed-1, A  ~ Breed-1, W0 ~ Breed-1, d ~ Breed - 1),
                        start=
                          c(inits_rich[,1],inits_rich[,2], inits_rich[,3], inits_rich[,4])

                        ,control = gnlsControl(
                          nlsTol = 0.1
                          # , tolerance = 0.5
                        )
  )
  
  
  {
    coefs_rich_breed_specific.1 <- coef(model_rich_breed_specific.1)
    coefs_rich_breed_specific.1_df <- data.frame(
      Breed = row.names(inits_rich),
      kU = unname(coefs_rich_breed_specific.1[grepl( "kU.", names(coefs_rich_breed_specific.1), fixed = TRUE)]),
      A = unname(coefs_rich_breed_specific.1[grepl( "A.", names(coefs_rich_breed_specific.1), fixed = TRUE)]),
      W0 = unname(coefs_rich_breed_specific.1[grepl( "W0.", names(coefs_rich_breed_specific.1), fixed = TRUE)]),
      d = unname(coefs_rich_breed_specific.1[grepl( "d.", names(coefs_rich_breed_specific.1), fixed = TRUE)])
    )
    
    
    # saveRDS(model_rich_breed_specific.1, paste0('..\\Results\\Modelfits\\Optimal_fits_breed_specific\\rich_',species,'_breed_d.rds'))
    # saveRDS(coefs_rich_breed_specific.1_df, paste0('..\\Results\\Modelfits\\Optimal_fits_breed_specific\\rich_',species,'_breed_d_coefs.rds'))
    
    function_layer_rich_breed_specific.1 <- coefs_rich_breed_specific.1_df %>%
      purrr::pmap(function(kU,A, W0, d, Breed, ...) {
        geom_function(data = dplyr::mutate(coefs_rich_breed_specific_df, Breed = .env$Breed),
                      fun = func_rich,
                      args = list(kU,A, W0, d),
                      mapping = aes(linetype = '2')
        )
      })
    
    
    
    plot5 <-  ggplot() + theme_bw() +
      geom_point(data = data_species_x_y , aes(x,y,color=Breed), size =0.9)+
      function_layer_rich_breed_specific +
      scale_linetype_manual(
        values = c(
          'solid'
          # ,'dashed'
          # ,'dotted'
          # ,'longdash'
          # ,'dotdash'
        )
        ,labels = c(
          'Richards2',
          'Richards2.1'
          
          # ,'West'
          # ,'Von Bertalanffy'
          # ,'Monomolecular'
          # ,'Gompertz'
        ) 
      ) +
      guides(color = guide_legend(order = 1), 
             linetype=guide_legend(title="Curve", order = 2)) +
      labs(x ="Time (days)", y = "Body weight (kg)") +
      facet_wrap(~Breed, nrow = 5) +
      xlim(0, 900)
    
    
}

