library(parallel)
library(data.table)

river_fun <- function(basin_id){
  #dir.create("/public4/home/a0s000325/majiageng/run/river-dl_data_prep/")
  dataout <- paste0("/public4/home/a0s000325/r1/", basin_id, "_data_out/")
  df_sntemp <- arrow::read_feather(paste0(dataout,"sntemp_inputs_outputs_drb.feather"))
  df_sntemp$month <- substr(df_sntemp$date,1,7)
  df1 <- df_sntemp[,c("seg_id_nat","month","t_water")]
  df1 <- na.omit(df1)
  colnames(df1)[3] <- "t_water1"
  df_sntemp <- merge(df_sntemp, df1, by=c("seg_id_nat","month"), all.x=T)
  
  arrow::write_feather(df_sntemp, paste0(dataout,"sntemp_inputs_outputs_drb1.feather"))
  # file.remove(paste0("/public4/home/a0s000325/data_all/",basin_id,"_input.feather"))
  rm(df_sntemp); gc()
  
}



# basin_id_list <- list.files("/public4/home/a0s000325/Tropics_all/")
# basin_id_list <- basin_id_list[-which(basin_id_list %in% c("6040280410",
#                                                            "4040029530",
#                 "6040285990","6040280400","1041156960","4040960480",
#                 "4040023810","1041213640",
#                 "6040814820","1040024080","6040262110","6040239820",
#                 "4040018350","5040017830","4040012990","6040032290",
#                 "1041156950","1040036870","7040050930","1040034260"))]
# print(basin_id_list)
# cl <- makeCluster(10)
# clusterEvalQ(cl, 
#              {
#                library(data.table)
#              })
# clusterExport(cl=cl, c())
# parLapply(cl, basin_id_list, river_fun)
# stopCluster(cl)



# basin_id_list <-  c("4040029530",
#                "1041156950","1040036870","7040050930","1040034260",
#                "6040285990","6040280400","1041156960","4040960480",
#                "4040023810","1041213640",
#                "6040814820","1040024080","6040262110","6040239820",
#                "4040018350","5040017830","4040012990","6040032290")
# cl <- makeCluster(3)
# clusterEvalQ(cl, 
#              {
#                library(data.table)
#              })
# clusterExport(cl=cl, c())
# parLapply(cl, basin_id_list, river_fun)
# stopCluster(cl)
basin_id_list <- c("2040081250")
lapply(basin_id_list, river_fun)
