# Input: list of dataframes, name of workbook
# name argument should end in ".xlsx"
# Uses listnames for sheet names
# 

create_workbook <- function(df_list, name){
wb <- createWorkbook()

  for (i in seq_along(df_list)){
    addWorksheet(wb, names(df_list)[i] )
    writeData (wb, sheet = names(df_list)[i], x = df_list[[i]], rowNames = F)
  }

saveWorkbook(wb, name, overwrite = TRUE)

}