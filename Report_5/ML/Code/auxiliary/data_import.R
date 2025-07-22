# Import data sheet into data frame

# Output: list of data frames

data_import <- function(data, sheets = "Sheet1", startRow = 1){
library(openxlsx)

drug_data <- list()

for (i in seq_along(sheets)){
  drug_data[[i]] <- openxlsx::read.xlsx(data, sheets[i], startRow = startRow)
}
drug_data.names <- sheets



return(drug_data)
}