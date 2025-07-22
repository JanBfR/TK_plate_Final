####
Machine learning model for clearance prediction
12.02.25 David Inauen
####

run_main.R is the main script to run the model

Following variables can be modified in the script:

-'species'
Possible values: "Cattle","Sheep","Goat","Swine","Horse","Dog","Cat"

-'methods'
Possible values: 'xgbTree','svmPoly','rf','lm','gbm'


-'models'
Possible values: "extrap","aug_AS"
'extrap' is the extrapolative model
'aug_AS' is the augmented allometric scaling model