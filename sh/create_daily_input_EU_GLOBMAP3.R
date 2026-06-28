library(terra)
library(sf)
library(parallel)
library(dplyr)
library(data.table)

dir.create(paste0("/public4/home/a0s000325/data_all_EU_discharge/"))
dir.create(paste0("/public4/home/a0s000325/data_EU_discharge3/"))
river_fun <- function(basin_id){
  # 1、读取河网shp
  fun <- function(bb){
    basin_id <- substr(bb, 1, 10)
    b <- as.numeric(substr(bb, 11, 12))
    river_path <- "/public4/home/a0s000325/eu_shp/"
    river <- st_read(paste0(river_path,  basin_id, "/major_rivers.shp"))
    basin <- st_read(paste0(river_path,  basin_id, "/basin.shp"))
    
    if(b < 25){
      begin <- 1982 + 3*(b-11)
      end <- 1984 + 3*(b-11)
    }else{
      begin <- 2024
      end <- 2024
    }
    date <- seq(as.Date(paste0(begin,"-01-01")), as.Date(paste0(end,"-12-31")), by = "day") %>% format(., "%Y-%m-%d")
    # discharge
    # 读取lai数据
    lai_rast <- rast(paste0("/public4/home/a0s000325/river_discharge/discharge_daily_", begin:end, ".nc"))
    lai_rast <- crop(lai_rast, basin)
    extracted_temp <- terra::extract(lai_rast, river)
    rm(lai_rast); gc()
    extracted_temp <- aggregate(extracted_temp[,-1], list(extracted_temp$ID), mean)
    
    list <- as.data.frame(unlist(extracted_temp[,-1]))
    # 处理日期数据，加入“-”
    date1 <- rep(date, each=length(rownames(extracted_temp)))
    # 建立三列的数据集
    id <- rep(river$HYRIV_ID, times=length(date))
    data_lai <- as.data.table(cbind(id,date1,list))
    colnames(data_lai) <- c("id", "date", "discharge")
    rm(date); rm(id); rm(extracted_temp);gc()
    arrow::write_feather(data_lai, paste0("/public4/home/a0s000325/data_EU_discharge3/", basin_id,"/",b, "_input.feather"))
    rm(date); rm(id); rm(extracted_temp);rm(data_lai);gc()  
  }
  dir.create(paste0("/public4/home/a0s000325/data_EU_discharge3/",basin_id))
  cl1 <- makeCluster(15)
  clusterEvalQ(cl1,
               {
                 library(terra)
                 library(dplyr)
                 library(data.table)
                 library(sf)
               })
  clusterExport(cl=cl1, c())
  river_list1 <- paste0(basin_id, 11:25)
  parLapply(cl1, river_list1, fun)
  stopCluster(cl1)
  data_lai <- c()
  for(i in 11:25){
    df <- arrow::read_feather(paste0("/public4/home/a0s000325/data_EU_discharge3/", basin_id,"/",i, "_input.feather"))
    data_lai <- rbind(data_lai, df)
    file.remove(paste0("/public4/home/a0s000325/data_EU_discharge3/", basin_id,"/",i, "_input.feather"))
  }
  
  # 读取数据
  data_mete <- arrow::read_feather(paste0("/public4/home/a0s000325/data_all_EU_GLOBMAP/", basin_id, "_input.feather"))
  data_mete$date <- as.character(data_mete$date)
  data_mete <- merge(data_mete, data_lai, by=c("id","date"), all.x=T)
  
  #fwrite(data_mete, paste0("/public4/home/a0s000325/data_soil/", basin_id, "_input.csv"))
  rm(extracted_temp);gc()
  
  
  arrow::write_feather(data_mete, paste0("/public4/home/a0s000325/data_all_EU_discharge/", basin_id, "_input.feather"))
  #file.remove(paste0("/public4/home/a0s000325/data_all_without_new/", basin_id, "_input.feather"))
  rm(data_mete);rm(river);gc()
  
}

#dir.create("/public4/home/a0s000325/data_all/")
river_list <- list.files("/public4/home/a0s000325/data_all_EU_GLOBMAP/")[121:172]
river_list <- substr(river_list,1,10)
river_list1 <- list.files("/public4/home/a0s000325/data_all_EU_discharge/")
river_list1 <- substr(river_list1,1,10)
river_list <- river_list[-which(river_list %in% river_list1)]
print(river_list)
# river_list <- c("2040006590")
cl <- makeCluster(4)
clusterEvalQ(cl, 
             {
               library(terra)
               library(sf)
               library(dplyr)
               library(data.table)
               library(parallel)
             })
clusterExport(cl=cl, c())
parLapply(cl, river_list, river_fun)
stopCluster(cl)
