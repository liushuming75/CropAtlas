library(terra)
library(sf)
library(parallel)
library(dplyr)
library(data.table)
library(lubridate)

dir.create(paste0("/public4/home/a0s000325/data_mete_without/"))
basin_id <- "4040027950"
river_fun <- function(basin_id){
  dir.create(paste0("/public4/home/a0s000325/data_mete_without/",basin_id))
  
  
  v_path <- "/public4/home/a0s000325/generate_rivernet/"
  era5_path <- "/public4/home/a0s000325/ERA5/"
  river_path <- "/public4/home/a0s000325/Tropics_without/"
  
  
  river <- vect(paste0(river_path,  basin_id, "/major_rivers.shp"))
  
  ################mete########################
  
  date_month <- seq(as.Date(paste0(2021,"-01-01")), as.Date(paste0(2024,"-12-31")), by = "month") %>% format(., "%Y%m")
  date1 <- seq(as.Date(paste0(2021,"-01-01")), as.Date(paste0(2024,"-12-31")), by = "day") %>% format(., "%Y-%m-%d")
             
  
  
  mete_list <- c("pev", "sro", "ssrd", "ssro", "tp")
  mete <- mete_list[2]
  date <- rep(date1, each=length(river$HYRIV_ID))
  id <- rep(river$HYRIV_ID, times=length(date1))
  data_mete <- as.data.frame(cbind(id,date))
  data_mete$t_water <- NA
  data_mete$t_water1 <- NA
  for(mete in mete_list){
    
    files_mete <- paste0(era5_path, mete,"/",2021:2024,".tif")
    
    
    rast_mete <- rast(files_mete)
    # 按照河段信息提取值
    extracted_mete <- terra::extract(
      x = rast_mete,
      y = river,  # 转换为terra格式（比sf更快）
      fun = mean,       # 提取时直接计算均值，无需后续aggregate
      ID = FALSE        # 不保留默认ID，直接用河段ID
    )
    rm(rast_mete);gc()
    # 转换为长格式并与主表合并（利用data.table的快速索引）
    list <- as.data.frame(unlist(extracted_mete))
    colnames(list) <- mete
    data_mete <- cbind(data_mete, list)
    rm(list);rm(extracted_mete);gc()
    print(mete)
  }
  
  mete_list <- c("t2m", "u10", "v10", "lblk", "stl1", "stl2", "stl3", "stl4", "sd")
  for(mete in mete_list){
    files_mete <- paste0(era5_path, mete,"/",date_month,".tif")
    rast_mete <- rast(files_mete)
    # 按照河段信息提取值
    extracted_mete <- terra::extract(
      x = rast_mete,
      y = river,  # 转换为terra格式（比sf更快）
      fun = mean,       # 提取时直接计算均值，无需后续aggregate
      ID = FALSE        # 不保留默认ID，直接用河段ID
    )
    rm(rast_mete);gc()
    # 转换为长格式并与主表合并（利用data.table的快速索引）
    list <- as.data.frame(unlist(extracted_mete))
    colnames(list) <- mete
    data_mete <- cbind(data_mete, list)
    rm(list);rm(extracted_mete);gc()
    print(mete)
  }
  
  
  rm(river)
  
  arrow::write_feather(data_mete, paste0("/public4/home/a0s000325/data_mete_without/", basin_id,"/",1, "_input.feather"))
  rm(data_water)
  gc()
  
}
dir.create("/public4/home/a0s000325/data_mete_without/")
river_list <- list.files("/public4/home/a0s000325/Tropics_without/")
river_list1 <- list.files("/public4/home/a0s000325/data_all_without_new/")
river_list1 <- substr(river_list1, 1, 10)
river_list <- river_list[-which(river_list %in% river_list1)]
print(river_list)
#river_list <- "4040032880"

cl <- makeCluster(40)
clusterEvalQ(cl,
             {
               library(terra)
               library(sf)
               library(dplyr)
               library(data.table)
               library(lubridate)
               library(parallel)
             })
clusterExport(cl=cl, c())
parLapply(cl, river_list, river_fun)
stopCluster(cl)

river_fun <- function(basin_id){
  
  
  # 1、读取河网shp
  river_path <- "/public4/home/a0s000325/Tropics_without/"
  river <- st_read(paste0(river_path,  basin_id, "/major_rivers.shp"))
  
  # soil
  soil_list <- list.files("/public4/home/a0s000325/soildata")
  length_soil <- nchar(soil_list)
  soil_list <- substr(soil_list, 1, length_soil-4)
  
  soil_rast <- rast(paste0("/public4/home/a0s000325/soildata/", soil_list, "1.nc"))
  extracted_temp <- terra::extract(soil_rast, river)
  
  
  
  rm(soil_rast); gc()
  extracted_temp <- aggregate(extracted_temp[,-1], list(extracted_temp$ID), mean)
  for(i in 1:12){
    extracted_temp[which(extracted_temp[,i] == 156), i] <- 0
    extracted_temp[which(is.na(extracted_temp[,i])), i] <- 0
  }
  extracted_temp[,1] <- river$HYRIV_ID
  colnames(extracted_temp)[1] <- "id"
  # 读取mete数据
  data_mete <- arrow::read_feather(paste0("/public4/home/a0s000325/data_mete_without/", basin_id,"/",1, "_input.feather"))
  data_mete <- merge(as.data.frame(data_mete), extracted_temp, by="id", all.x=T)
  #fwrite(data_mete, paste0("/public4/home/a0s000325/data_soil/", basin_id, "_input.csv"))
  rm(extracted_temp);gc()
  
  
  
  # GlOBGM
  dem_path <- "/public4/home/a0s000325/GLOBGM/"
  dem_rast <- rast(paste0(dem_path, "globgm-wtd-ss.tif"))
  extracted_temp <- terra::extract(dem_rast, river)
  
  
  
  rm(dem_rast); gc()
  extracted_temp <- aggregate(extracted_temp[,-1], list(extracted_temp$ID), mean)
  extracted_temp[,1] <- river$HYRIV_ID
  colnames(extracted_temp) <- c("id", "groundwater")
  # 读取之前数据
  data_mete <- merge(as.data.frame(data_mete), extracted_temp, by="id", all.x=T)
  
  # dem
  dem_path <- "/public4/home/a0s000325/dem/"
  dem_rast <- rast(paste0(dem_path, "na_con_3s.tif"))
  extracted_temp <- terra::extract(dem_rast, river)
  
  
  
  rm(dem_rast); gc()
  extracted_temp <- aggregate(extracted_temp[,-1], list(extracted_temp$ID), mean)
  extracted_temp[,1] <- river$HYRIV_ID
  colnames(extracted_temp)[1] <- c("id")
  # 读取之前数据
  data_mete <- merge(as.data.frame(data_mete), extracted_temp, by="id", all.x=T)
  
  df <- arrow::read_feather(paste0("/public4/home/a0s000325/data_all_without/", basin_id, "_input.feather"))
  df <- df[-which(substr(df$date,1,4)<2000),]
  df <- df[,-which(colnames(df)%in%c("order","month","lai"))]
  data_mete <- data_mete[,-which(colnames(data_mete)%in%c("t_water1"))]
  df <- rbind(data_mete, df)
  arrow::write_feather(df, paste0("/public4/home/a0s000325/data_all_without_new/", basin_id, "_input.feather"))
  rm(df);rm(data_mete);gc()
}

dir.create("/public4/home/a0s000325/data_all_without_new/")
# river_list <- list.files("/public4/home/a0s000325/Tropics_with/")
cl <- makeCluster(4)
clusterEvalQ(cl, 
             {
               library(terra)
               library(sf)
               library(dplyr)
               library(data.table)
               library(lubridate)
             })
clusterExport(cl=cl, c())
parLapply(cl, river_list, river_fun)
stopCluster(cl)
