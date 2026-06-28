library(parallel)
library(data.table)

river_fun <- function(basin_id){
  dir.create("/public4/home/a0s000325/river-dl_data_prep/")
  dataout <- paste0("/public4/home/a0s000325/river-dl_data_prep/", basin_id, "_data_out/")
  
  # 去除缺失值河段
  df_sntemp <- arrow::read_feather(paste0("/public4/home/a0s000325/data_all/",basin_id,"_input.feather"))
  colnames(df_sntemp)[32] <- "dem"
  colnames(df_sntemp)[1] <- "seg_id_nat"
  df_sntemp1 <- df_sntemp[,-2:-5]
  df_sntemp1 <- aggregate(df_sntemp1[,-1], by=list(df_sntemp1$seg_id_nat), FUN=mean)
  colnames(df_sntemp1)[1] <- "seg_id_nat"
  # 转换为data.table格式（原地修改，高效）
  setDT(df_sntemp1)
  
  # 遍历所有列，替换"NAN"为NA
  for (col in names(df_sntemp1)) {
    set(df_sntemp1, i = which(df_sntemp1[[col]] == "NaN"), j = col, value = NA)
  }
  df_sntemp1 <- na.omit(df_sntemp1)
  df_sntemp <- df_sntemp[which(df_sntemp$seg_id_nat %in% df_sntemp1$seg_id_nat),]
  
  df_sntemp1 <- df_sntemp[,c("seg_id_nat","date","t_water")]
  df_sntemp1 <- na.omit(df_sntemp1)
  if(length(rownames(df_sntemp1))>1){
    df_sntemp1 <- aggregate(df_sntemp1$seg_id_nat, by= list(df_sntemp1$seg_id_nat), length)
    colnames(df_sntemp1) <- c("seg_id_nat", "n")
    df_sntemp1 <- df_sntemp1[which(df_sntemp1$n == 168),]
    df_sntemp <- df_sntemp[which(df_sntemp$seg_id_nat %in% df_sntemp1$seg_id_nat),]
    # date <- as.character(unique(df_sntemp$date))
    # if(file.exists(paste0(dataout,"sntemp_inputs_outputs_drb.csv"))){
    #   file.remove(paste0(dataout,"sntemp_inputs_outputs_drb.csv"))
    # }
    dir.create(dataout)
    arrow::write_feather(df_sntemp, paste0(dataout,"sntemp_inputs_outputs_drb.feather"))
    df_sntemp <- df_sntemp[which(substr(df_sntemp$date,6,10) != "02-29"),]
    arrow::write_feather(df_sntemp, paste0(dataout,"sntemp_inputs_outputs_drb_365.feather"))
    file.remove(paste0("/public4/home/a0s000325/data_all/",basin_id,"_input.feather"))
    rm(df_sntemp); gc()
    id <- unique(df_sntemp1$seg_id_nat)
    
    # # 修正矩阵
    # data11 <- fread(paste0("/public4/home/a0s000325/Tropics_all/",basin_id,"/distance_matrix_drb.csv"))
    # data11 <- data11[,c("from",as.character(id)) , with = FALSE]
    # data11 <- data11[which(data11$from %in% id),]
    # id2 <- data11$from[1]
    # fwrite(data11, paste0("/data/sdl/majiageng/run_global/river-dl_data_prep/",basin_id,"_data_out/distance_matrix_drb.csv"))
    # rm(data11); gc()
    dataout1 <- paste0("/public4/home/a0s000325/river-dl_data_prep1/", basin_id, "_data_out/")
    # 修正水温观测
    if(file.exists(paste0(dataout1,"temperature_observations_drb.csv"))){
      data12 <- fread(paste0(dataout1,"temperature_observations_drb.csv"))
      id1 <- unique(data12$seg_id_nat)[-which(unique(data12$seg_id_nat) %in% id)]
      if(length(id1) != 0){
        data12 <- data12[-which(data12$seg_id_nat %in% id1),]
        
      }
      data12 <- data12[which(substr(as.character(data12$date),1,4) > 1999 & substr(as.character(data12$date),1,4) < 2025),]
      if(length(rownames(data12))>0){
        data12 <- aggregate(data12$temp_c, by=list(data12$date, data12$seg_id_nat), FUN=mean)
        colnames(data12) <- c("date", "seg_id_nat", "temp_c")
        
        data12$temp_c <- data12$temp_c + 273.15
      }else{
        data12 <- data.frame(cbind(date = "2000-01-01", seg_id_nat = id[1], temp_c = NA))
      }
    }else{
      data12 <- data.frame(cbind(date = "2000-01-01", seg_id_nat = id[1], temp_c = NA))
    }
    
    
    fwrite(data12, paste0(dataout,"temperature_observations_drb.csv"))
    rm(data12); gc()
    
    # flow
    data_flow <- data.frame(cbind(date = "2000-01-01", seg_id_nat = id[1], discharge_cms = NA))
    fwrite(data_flow, paste0(dataout,"flow_observations_drb.csv"))
    rm(data_flow);gc()
  }
  # # 修正矩阵
  # data11 <- fread(paste0("/data/sdl/majiageng/run_GM_nosd/river-dl_data_prep/",basin_id,"/distance_matrix_drb.csv"))
  # fwrite(data11, paste0("/data/sdl/majiageng/run/river-dl_data_prep/",basin_id,"/distance_matrix_drb.csv"))
  # rm(data11); gc()
  # 
  # # 修正水温观测
  # data12 <- fread(paste0("/data/sdl/majiageng/run_GM_nosd/river-dl_data_prep/",basin_id,"/temperature_observations_drb.csv"))
  # fwrite(data12, paste0("/data/sdl/majiageng/run/river-dl_data_prep/",basin_id,"/temperature_observations_drb.csv"))
  # rm(data12); gc()
  # 
  # # flow
  # data_flow <- fread(paste0("/data/sdl/majiageng/run_GM_nosd/river-dl_data_prep/",basin_id,"/flow_observations_drb.csv"))
  # fwrite(data_flow, paste0("/data/sdl/majiageng/run/river-dl_data_prep/",basin_id,"/flow_observations_drb.csv"))
  # rm(data_flow);gc()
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



basin_id_list <-  c("4040029530",
               "1041156950","1040036870","7040050930","1040034260",
               "6040285990","6040280400","1041156960","4040960480",
               "4040023810","1041213640",
               "6040814820","1040024080","6040262110","6040239820",
               "4040018350","5040017830","4040012990","6040032290")
cl <- makeCluster(3)
clusterEvalQ(cl, 
             {
               library(data.table)
             })
clusterExport(cl=cl, c())
parLapply(cl, basin_id_list, river_fun)
stopCluster(cl)
# lapply(basin_id_list, river_fun)
dir.create("/public4/home/a0s000325/river-dl_data_prep/logs_out")


