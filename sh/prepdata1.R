library(parallel)
library(data.table)
library(arrow)
library(dplyr)

river_fun <- function(basin_id){
  dir.create("/public4/home/a0s000325/river-dl_data_prep/")
  dataout <- paste0("/public4/home/a0s000325/river-dl_data_prep/", basin_id, "_data_out/")

  # 定义文件路径
  input_path <- paste0(dataout, "sntemp_inputs_outputs_drb.feather")
  output_path <- paste0(dataout, "sntemp_inputs_outputs_drb_365.feather")

  
  d <- read_feather(output_path)
  print(unique(d$date))
  print(length(colnames(d)))
  # d$date <- substr(as.character(d$date),1,10)
  # write_feather(d, output_path)
  # rm(d);gc()
  # 1. 打开数据集并显式转换date列为date64类型（关键修复）
  # ds <- open_dataset(input_path, format = "feather")%>%
  #   mutate(date = as.character(date))   # 转为date64[ms]类型，兼容Arrow日期函数

  # # 2. 重新过滤（确保month/day函数作用于日期类型）
  # ds_filtered <- ds %>%
  #   filter(!(substr(date,6,10) == "02-29"))

  # # 3. 写入单个Feather文件（避免文件夹输出）
  # ds_filtered %>%
  #   collect() %>%  # 执行过滤并加载到内存（内存不足则用方案2分块）
  #   write_feather(output_path, compression = "zstd")
  
  # # 清理
  # rm(ds, ds_filtered)
  # gc()
  # # 定义文件路径
  # input_path <- paste0(dataout, "sntemp_inputs_outputs_drb.feather")
  # output_path <- paste0(dataout, "sntemp_inputs_outputs_drb_365.feather")
  # temp_dir <- paste0(dataout, "temp_feather_chunks/")
  # # 1. 以Arrow数据集形式打开文件（不加载到内存）
  # ds <- open_dataset(input_path, format = "feather")

  # # 2. 用Arrow原生函数过滤（避免substr，直接解析日期）
  # # 关键：filter操作是「懒执行」，仅在写入时才处理数据
  # ds_filtered <- ds %>%
  #   filter(!(substr(date,6,10) ==  "02-29"))  # 直接按日期字段过滤，比substr更高效

  # # 分块写入临时文件（每个文件100万行）
  # write_dataset(
  #   ds_filtered,
  #   temp_dir,
  #   format = "feather",
  #   max_rows_per_file = 1e6
  # )

  # # 2. 合并临时分块文件为单个Feather文件
  # # 读取所有临时分块
  # temp_files <- list.files(temp_dir, pattern = "*.feather", full.names = TRUE)
  # combined_df <- lapply(temp_files, read_feather) %>%  # 逐块读取
  #   bind_rows()  # 合并为单个数据框

  # # 写入最终单个文件
  # write_feather(combined_df, output_path, compression = "zstd")

  # # 3. 清理临时文件/目录
  # #unlink(temp_dir, recursive = TRUE, force = TRUE)
  # rm(ds, ds_filtered, combined_df, temp_files)
  # gc()


  # df_sntemp <- arrow::read_feather(paste0(dataout,"sntemp_inputs_outputs_drb.feather"))
  # id <- unique(df_sntemp$seg_id_nat)
  # rm(df_sntemp); gc()
  
  
  # # # 修正矩阵
  # # data11 <- fread(paste0("/public4/home/a0s000325/Tropics_all/",basin_id,"/distance_matrix_drb.csv"))
  # # data11 <- data11[,c("from",as.character(id)) , with = FALSE]
  # # data11 <- data11[which(data11$from %in% id),]
  # # id2 <- data11$from[1]
  # # fwrite(data11, paste0("/data/sdl/majiageng/run_global/river-dl_data_prep/",basin_id,"_data_out/distance_matrix_drb.csv"))
  # # rm(data11); gc()
  # dataout1 <- paste0("/public4/home/a0s000325/river-dl_data_prep1/", basin_id, "_data_out/")
  # # 修正水温观测
  # if(file.exists(paste0(dataout1,"temperature_observations_drb.csv"))){
  #   data12 <- fread(paste0(dataout1,"temperature_observations_drb.csv"))
  #   id1 <- unique(data12$seg_id_nat)[-which(unique(data12$seg_id_nat) %in% id)]
  #   if(length(id1) != 0){
  #     data12 <- data12[-which(data12$seg_id_nat %in% id1),]
      
  #   }
  #   data12 <- data12[which(substr(as.character(data12$date),1,4) > 1999 & substr(as.character(data12$date),1,4) < 2025),]
  #   if(length(rownames(data12))>0){
  #     data12 <- aggregate(data12$temp_c, by=list(data12$date, data12$seg_id_nat), FUN=mean)
  #     colnames(data12) <- c("date", "seg_id_nat", "temp_c")
      
  #     data12$temp_c <- data12$temp_c + 273.15
  #   }else{
  #     data12 <- data.frame(cbind(date = "2000-01-01", seg_id_nat = id[1], temp_c = NA))
  #   }
  # }else{
  #   data12 <- data.frame(cbind(date = "2000-01-01", seg_id_nat = id[1], temp_c = NA))
  # }
  
  
  # fwrite(data12, paste0(dataout,"temperature_observations_drb.csv"))
  # rm(data12); gc()
  
  # # flow
  # data_flow <- data.frame(cbind(date = "2000-01-01", seg_id_nat = id[1], discharge_cms = NA))
  # fwrite(data_flow, paste0(dataout,"flow_observations_drb.csv"))
  # rm(data_flow);gc()
  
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
basin_id_list <- c("6040280410")
lapply(basin_id_list, river_fun)
dir.create("/public4/home/a0s000325/river-dl_data_prep/logs_out")


