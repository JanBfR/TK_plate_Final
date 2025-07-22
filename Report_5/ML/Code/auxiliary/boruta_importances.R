boruta_importances <- function(boruta_res){
  
  plot(boruta_res, xlab = "", xaxt = "n")
  
  lz<-lapply(1:ncol(boruta_res$ImpHistory),function(i)
    boruta_res$ImpHistory[is.finite(boruta_res$ImpHistory[,i]),i])
  
  names(lz) <- colnames(boruta_res$ImpHistory)
  
  Labels <- sort(sapply(lz,median))
  
  print(sort(Labels, decreasing = T))
  sorted_median_importances <- sort(Labels, decreasing = T)
  # saveRDS(round(sorted_median_importances,2), "..\\Results_Boruta\\sorted_median_importances_cat.rds")
  
  axis(side = 1,las=2,labels = names(Labels),
       at = 1:ncol(boruta_res$ImpHistory), cex.axis = 0.7)
}