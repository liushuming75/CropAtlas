library(terra)
library(sf)
library(parallel)
library(dplyr)
library(data.table)

dir.create(paste0("/public4/home/a0s000325/data_all/"))
dir.create(paste0("/public4/home/a0s000325/data_modis_with/"))
river_fun <- function(basin_id){
  # 1、读取河网shp
  fun <- function(bb){
    basin_id <- substr(bb, 1, 10)
    b <- as.numeric(substr(bb, 11, 12))
    river_path <- "/public4/home/a0s000325/Tropics_with/"
    river <- st_read(paste0(river_path,  basin_id, "/major_rivers.shp"))
    if(b < 19){
      begin <- 2000 + 3 * (b-11)
      final <- 1999 + 3 * (b-10)
      date <- c()
      date1 <- paste0(rep(begin:final, each=46),rep(sprintf("%03d", seq(1,365,8)), 3))
      for(y in begin:final){
        d <- seq(as.Date(paste0(y,"-01-01")), as.Date(paste0(y,"-12-31")), by = "day") %>% format(., "%Y-%m-%d")
        d <- d[seq(1,365,8)]
        date <- c(date, d)
      }
    }else{
      date <- c()
      date1 <- paste0(rep(2024, each=46),rep(sprintf("%03d", seq(1,365,8)), 1))
      for(y in 2024){
        d <- seq(as.Date(paste0(y,"-01-01")), as.Date(paste0(y,"-12-31")), by = "day") %>% format(., "%Y-%m-%d")
        d <- d[seq(1,365,8)]
        date <- c(date, d)
      }
    }
    
    
    # MODIS lai
    # 读取lai数据
    lai_rast <- rast(paste0("/public4/home/a0s000325/MODIS_LAI/", date1, ".tif"))
    
    extracted_temp <- terra::extract(lai_rast, river)
    rm(lai_rast); gc()
    extracted_temp <- aggregate(extracted_temp[,-1], list(extracted_temp$ID), mean)
    
    list <- as.data.frame(unlist(extracted_temp[,-1]))
    # 处理日期数据，加入“-”
    month <- rep(date, each=length(rownames(extracted_temp)))
    # 建立三列的数据集
    id <- rep(river$HYRIV_ID, times=length(date))
    data_lai <- as.data.table(cbind(id,month,list))
    colnames(data_lai) <- c("id", "month", "lai")
    rm(date); rm(id); rm(extracted_temp);gc()
    arrow::write_feather(data_lai, paste0("/public4/home/a0s000325/data_modis_with/", basin_id,"/",b, "_input.feather"))
    rm(date); rm(id); rm(extracted_temp);rm(data_lai);gc()  
  }
  dir.create(paste0("/public4/home/a0s000325/data_modis_with/",basin_id))
  cl1 <- makeCluster(9)
  clusterEvalQ(cl1,
               {
                 library(terra)
                 library(dplyr)
                 library(data.table)
                 library(sf)
               })
  clusterExport(cl=cl1, c())
  river_list1 <- paste0(basin_id, 11:19)
  parLapply(cl1, river_list1, fun)
  stopCluster(cl1)
  data_lai <- c()
  for(i in 11:19){
    df <- arrow::read_feather(paste0("/public4/home/a0s000325/data_modis_with/", basin_id,"/",i, "_input.feather"))
    data_lai <- rbind(data_lai, df)
    file.remove(paste0("/public4/home/a0s000325/data_modis_with/", basin_id,"/",i, "_input.feather"))
  }
  date <- c()
  date1 <- paste0(rep(2000:2024, each=46),rep(sprintf("%03d", seq(1,365,8)), 25))
  for(y in 2000:2024){
    d <- seq(as.Date(paste0(y,"-01-01")), as.Date(paste0(y,"-12-31")), by = "day") %>% format(., "%Y-%m-%d")
    d <- d[seq(1,365,8)]
    date <- c(date, d)
  }
  # 读取数据
  data_mete <- arrow::read_feather(paste0("/public4/home/a0s000325/data_all/", basin_id, "_input.feather"))
  match_indices <- findInterval(
    x = data_mete$date,
    vec = as.Date(date),
    rightmost.closed = TRUE  # 包含目标日期本身（如2020-09-13匹配自身）
  )
  data_mete$month <- date[match_indices]
  data_mete <- merge(as.data.frame(data_mete), data_lai, by=c("id","month"), all.x=T)
  
  #fwrite(data_mete, paste0("/public4/home/a0s000325/data_soil/", basin_id, "_input.csv"))
  rm(extracted_temp);gc()
  
  
  arrow::write_feather(data_mete, paste0("/public4/home/a0s000325/data_all_MODIS/", basin_id, "_input.feather"))
  rm(data_mete);rm(river);gc()
  
}

#dir.create("/public4/home/a0s000325/data_all/")
river_list <- list.files("/public4/home/a0s000325/data_all/")
river_list <- substr(river_list,1,10)
river_list1 <- list.files("/public4/home/a0s000325/data_all_MODIS/")
river_list1 <- substr(river_list1, 1, 10)
river_list <- river_list[-which(river_list %in% river_list1)]
print(river_list)
cl <- makeCluster(7)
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
