library(terra)
library(sf)
library(dplyr)
library(parallel)
library(data.table)
#"D:/majiageng/river/riverdata/upload/withobs2040008490/inputs.csv"

river_fun <- function(basin_id){
  # 1、读取河网shp
  river_path <- "/public4/home/a0s000325/rivernet/riverdata/upload/withobs"
  era5_path <- "/public4/home/a0s000325/"
  river <- st_read(paste0(river_path, basin_id, "/rivers_", basin_id, ".shp"))
  target_date <- seq(as.Date("1982-01-01"), as.Date("2022-12-01"), by = "month") %>% format(., "%Y%m")
  
  
  data_water <- fread(paste0(river_path, basin_id, "/inputs.csv"))
  data_water <- data_water[order(data_water$seg_id_nat, data_water$date),]
  mete_list <- c("ssrd")
  if(length(unique(river$HYRIV_ID)) == length(unique(data_water$seg_id_nat))){
    for(mete in mete_list){
      files_mete <- paste0(era5_path, mete,"/",target_date,".tif")
      rast_mete <- rast(files_mete)
      # 按照河段信息提取值
      extracted_mete <- extract(rast_mete, river)
      rm(rast_mete)
      extracted_mete <- aggregate(extracted_mete[,-1], list(extracted_mete$ID), mean)
      list <- as.data.frame(unlist(extracted_mete[-1.]))
      colnames(list) <- mete
      list$id <- rep(river$HYRIV_ID, 492)
      list$date <- rep(as.numeric(target_date), each=length(unique(river$HYRIV_ID)))
      list <- list[order(list$id, list$date),]
      data_water <- cbind(data_water, list$ssrd)
      colnames(data_water)[34] <- "ssrd"
      rm(list);rm(extracted_mete);rm(river);gc()
      
    }
    
    fwrite(data_water, paste0("/public4/home/a0s000325/rivernet/riverdata/upload_new/ssrd_",basin_id,".csv"))
  }
  rm(data_water);gc()
  
}
dir.create("/public4/home/a0s000325/rivernet/riverdata/upload_new")
basin_id_list <- list.files("/public4/home/a0s000325/rivernet/riverdata/upload/")
basin_id_list <- substr(basin_id_list,8,17)
basin_id_list <- c("2040028310", "2040031070", "2040543160", "2040548700")
basin_id <- basin_id_list[1]
cl <- makeCluster(4)
clusterEvalQ(cl, 
             {
               library(terra)
               library(sf)
               library(dplyr)
               library(parallel)
               library(data.table)
             })
clusterExport(cl=cl, c())
parLapply(cl, basin_id_list, river_fun)
stopCluster(cl)

