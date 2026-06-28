library(terra)
library(sf)
library(parallel)
library(dplyr)
library(data.table)
library(lubridate)

dir.create(paste0("/public4/home/a0s000325/data_mete_without1/"))
basin_id <- "7040014200"
river_fun <- function(basin_id){

  
  dir.create(paste0("/public4/home/a0s000325/data_mete_without1/",basin_id))
  fun <- function(bb){
    basin_id <- substr(bb, 1, 10)
    b <- as.numeric(substr(bb, 11, 12))
    year_all <- seq(2000 + b - 11, 2024, 13)
    
    safe_crop <- function(raster_obj, vector_obj) {
      # 获取两者的范围
      rast_ext <- ext(raster_obj)
      vec_ext <- ext(vector_obj)
      
      # 计算交集范围
      intersect_ext <- intersect(rast_ext, vec_ext)
      
      cropped_rast <- raster_obj
      # 仅用交集范围裁剪（而非直接用river的范围）
      tryCatch({
        cropped_rast <- crop(raster_obj, intersect_ext)
      },error = function(e) {print(1)})
      # 可选：如果需要按river矢量掩码进一步裁剪（而非仅范围），用mask函数
      # cropped_rast <- mask(cropped_rast, vector_obj)
      
      return(cropped_rast)
    }
    v_path <- "/public4/home/a0s000325/generate_rivernet/"
    era5_path <- "/public4/home/a0s000325/ERA5/"
    river_path <- "/public4/home/a0s000325/CONUS/river_shp/"
    
    
    river <- vect(paste0(river_path,  basin_id, "/rivers.shp"))
    # 提取河段的级数
    order_range <- unique(river$ORD_STRA)
    #order_range <- order_range[which(order_range>2)]
    data_water <- data.table()
    for(order in order_range){
      print(order)
      
      river_order <- river[river$ORD_STRA == order,]
      if(order>7){order<-7}
      if(b>11){
        files_temp <- c(paste0("intplt_",
                               seq(as.Date(paste0(year_all[1],"-01-01")), 
                                   as.Date(paste0(year_all[1],"-12-31")), by = "month") %>% format(., "%Y-%m-"),
                               order-1,".tif"))
      }else{
        files_temp <- c(paste0("intplt_",
                               seq(as.Date(paste0(year_all[1],"-01-01")), 
                                   as.Date(paste0(year_all[1],"-12-31")), by = "month") %>% format(., "%Y-%m-"),
                               order-1,".tif"),
                        paste0("intplt_",seq(as.Date(paste0(year_all[2],"-01-01")), 
                                             as.Date(paste0(year_all[2],"-12-31")), by = "month") %>% format(., "%Y-%m-"),
                               order-1,".tif"))
      }
      
      
      rast_temp <- rast(paste0(v_path, files_temp))
      rast_temp <- terra::crop(rast_temp, ext(river))
      # 按照河段信息提取值
      extracted_temp <- terra::extract(rast_temp, river_order)
      rm(rast_temp);gc()
      extracted_temp <- aggregate(extracted_temp[,-1], list(extracted_temp$ID), mean)
      list <- as.data.frame(unlist(extracted_temp[-1.]))
      date <- paste0(substr(files_temp, 8, 14),"-15")
      id <- rep(river_order$HYRIV_ID, times=length(date))
      date <- rep(date, each=length(river_order$HYRIV_ID))
      #length <- rep(river_order$LENGTH_KM, times=length(files_temp))
      df <- data.table(cbind(id, order, date, list))
      colnames(df) <- c("id", "order", "date", "t_water")
      df$id <- as.numeric(df$id)
      df$order <- as.numeric(df$order)
      rm(id); rm(date); rm(list); rm(extracted_temp)
      
      data_water <- rbind(data_water, df)
      rm(df);gc()
    }  
    
    ################mete########################
    
    if(b>22){
      date_month <- c(seq(as.Date(paste0(year_all[1],"-01-01")), as.Date(paste0(year_all[1],"-12-31")), by = "month") %>% format(., "%Y%m"))
      date1 <- c(seq(as.Date(paste0(year_all[1],"-01-01")), as.Date(paste0(year_all[1],"-12-31")), by = "day") %>% format(., "%Y-%m-%d"))
      
    }else{
      date_month <- c(seq(as.Date(paste0(year_all[1],"-01-01")), as.Date(paste0(year_all[1],"-12-31")), by = "month") %>% format(., "%Y%m"),
                      seq(as.Date(paste0(year_all[2],"-01-01")), as.Date(paste0(year_all[2],"-12-31")), by = "month") %>% format(., "%Y%m"))
      date1 <- c(seq(as.Date(paste0(year_all[1],"-01-01")), as.Date(paste0(year_all[1],"-12-31")), by = "day") %>% format(., "%Y-%m-%d"),
                 seq(as.Date(paste0(year_all[2],"-01-01")), as.Date(paste0(year_all[2],"-12-31")), by = "day") %>% format(., "%Y-%m-%d"))
      
    }
    
    
    
    mete_list <- c("pev", "sro", "ssrd", "ssro", "tp")
    mete <- mete_list[2]
    date <- rep(date1, each=length(river$HYRIV_ID))
    id <- rep(river$HYRIV_ID, times=length(date1))
    data_mete <- cbind(id,date)
    for(mete in mete_list){
      
      files_mete <- paste0(era5_path, mete,"/",year_all,".tif")
      
      
      rast_mete <- rast(files_mete)
      rast_mete <- terra::crop(rast_mete, ext(river))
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
      rast_mete <- terra::crop(rast_mete, ext(river))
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
    data_water <- merge(as.data.frame(data_water), data_mete, by=c("id","date"), all.y=T)
    
    
    rm(river)
    
    arrow::write_feather(data_water, paste0("/public4/home/a0s000325/data_mete_without1/", basin_id,"/",b, "_input.feather"))
    rm(data_water)
    gc()
  }
  # river_list1 <- paste0(basin_id, 15)
  # lapply(river_list1, fun)
  cl1 <- makeCluster(13)
  clusterEvalQ(cl1,
               {
                 library(terra)
                 library(dplyr)
                 library(data.table)
                 library(lubridate)
                 
               })
  clusterExport(cl=cl1, c())
  river_list1 <- paste0(basin_id, 11:23)
  parLapply(cl1, river_list1, fun)
  stopCluster(cl1)
  data <- c()
  for(i in 11:23){
    df <- arrow::read_feather(paste0("/public4/home/a0s000325/data_mete_without1/", basin_id,"/",i, "_input.feather"))
    data <- rbind(data, df)
    file.remove(paste0("/public4/home/a0s000325/data_mete_without1/", basin_id,"/",i, "_input.feather"))
  }
  arrow::write_feather(data, paste0("/public4/home/a0s000325/data_mete1/", basin_id,"_input.feather"))
  rm(data);rm(df)
  gc()
}
dir.create("/public4/home/a0s000325/data_mete1/")
river_list <- list.files("/public4/home/a0s000325/CONUS/river_shp/")
#river_list <- list.files("/public4/home/a0s000325/data_mete_without1/")
river_list1 <- list.files("/public4/home/a0s000325/data_mete1/")
river_list1 <- substr(river_list1, 1, 10)
river_list <- river_list[-which(river_list %in% river_list1)]
river_list <- river_list[-which(river_list %in% c(
    7040741760,
    7040043170,
    7040402430,
    7040016260,
    7040392520,
    7040034530,
    7040379430,
    7040016270,
    7040686450,
    7040569650,
    7040049270,
    7040192560,
    7040612640,
    7040569640
))]
print(river_list)
# #river_list <- "4040032880"
# river_list <- c("7040049270")
# lapply(river_list, river_fun)
# cl <- makeCluster(5)
# clusterEvalQ(cl,
#              {
#                library(terra)
#                library(sf)
#                library(dplyr)
#                library(data.table)
#                library(lubridate)
#                library(parallel)
#              })
# clusterExport(cl=cl, c())
# parLapply(cl, river_list, river_fun)
# stopCluster(cl)

# river_list <- c(
#     7040741760,
#     7040043170,
#     7040402430,
#     7040016260,
#     7040392520,
#     7040034530,
#     7040379430,
#     7040016270,
#     7040686450,
#     7040569650,
#     7040049270,
#     7040192560,
#     7040612640,
#     7040569640
# )
river_list <- c(
    7040569640
)
#river_list <- river_list[-which(river_list %in% river_list1)]
print(river_list)
lapply(river_list, river_fun)



river_fun <- function(basin_id){
  # 1、读取河网shp
  river_path <- "/public4/home/a0s000325/CONUS/river_shp/"
  river <- st_read(paste0(river_path,  basin_id, "/rivers.shp"))
  
  safe_crop <- function(raster_obj, vector_obj) {
    # 获取两者的范围
    rast_ext <- ext(raster_obj)
    vec_ext <- ext(vector_obj)
    
    # 计算交集范围
    intersect_ext <- intersect(rast_ext, vec_ext)
    
    cropped_rast <- raster_obj
    # 仅用交集范围裁剪（而非直接用river的范围）
    tryCatch({
      cropped_rast <- crop(raster_obj, intersect_ext)
    },error = function(e) {print(1)})
    # 可选：如果需要按river矢量掩码进一步裁剪（而非仅范围），用mask函数
    # cropped_rast <- mask(cropped_rast, vector_obj)
    
    return(cropped_rast)
  }
  # soil
  soil_list <- list.files("/public4/home/a0s000325/soildata")
  length_soil <- nchar(soil_list)
  soil_list <- substr(soil_list, 1, length_soil-4)
  
  soil_rast <- rast(paste0("/public4/home/a0s000325/soildata/", soil_list, "1.nc"))
  soil_rast <- terra::crop(soil_rast, ext(river))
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
  data_mete <- arrow::read_feather(paste0("/public4/home/a0s000325/data_mete1/", basin_id, "_input.feather"))
  data_mete <- merge(as.data.frame(data_mete), extracted_temp, by="id", all.x=T)
  #fwrite(data_mete, paste0("/public4/home/a0s000325/data_soil/", basin_id, "_input.csv"))
  rm(extracted_temp);gc()
  
  
  
  # GlOBGM
  dem_path <- "/public4/home/a0s000325/GLOBGM/"
  dem_rast <- rast(paste0(dem_path, "globgm-wtd-ss.tif"))
  dem_rast <- terra::crop(dem_rast, ext(river))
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
  dem_rast <- terra::crop(dem_rast, ext(river))
  extracted_temp <- terra::extract(dem_rast, river)
  
  
  
  rm(dem_rast); gc()
  extracted_temp <- aggregate(extracted_temp[,-1], list(extracted_temp$ID), mean)
  extracted_temp[,1] <- river$HYRIV_ID
  colnames(extracted_temp)[1] <- c("id", "dem")
  # 读取之前数据
  data_mete <- merge(as.data.frame(data_mete), extracted_temp, by="id", all.x=T)
  arrow::write_feather(data_mete, paste0("/public4/home/a0s000325/data_all_without1/", basin_id, "_input.feather"))
  file.remove(paste0("/public4/home/a0s000325/data_mete1/", basin_id, "_input.feather"))
  rm(data_mete);rm(river);gc()
  
}

dir.create("/public4/home/a0s000325/data_all_without1/")
river_list <- list.files("/public4/home/a0s000325/data_mete1")
# # river_list <- list.files("/public4/home/a0s000325/Tropics_with/")
# river_list <- list.files("/public4/home/a0s000325/data_mete/")
river_list <- substr(river_list, 1, 10)
# lapply(river_list, river_fun)
cl <- makeCluster(6)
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




dir.create(paste0("/public4/home/a0s000325/data_all_without_MODIS/"))
dir.create(paste0("/public4/home/a0s000325/data_modis_without1/"))
river_fun <- function(basin_id){
  # 1、读取河网shp
  fun <- function(bb){
    safe_crop <- function(raster_obj, vector_obj) {
      # 获取两者的范围
      rast_ext <- ext(raster_obj)
      vec_ext <- ext(vector_obj)
      
      # 计算交集范围
      intersect_ext <- intersect(rast_ext, vec_ext)
      
      
      cropped_rast <- raster_obj
      # 仅用交集范围裁剪（而非直接用river的范围）
      tryCatch({
        cropped_rast <- crop(raster_obj, intersect_ext)
      },error = function(e) {print(1)})
      # 可选：如果需要按river矢量掩码进一步裁剪（而非仅范围），用mask函数
      # cropped_rast <- mask(cropped_rast, vector_obj)
      
      return(cropped_rast)
    }
    basin_id <- substr(bb, 1, 10)
    b <- as.numeric(substr(bb, 11, 12))
    river_path <- "/public4/home/a0s000325/CONUS/river_shp/"
    river <- st_read(paste0(river_path,  basin_id, "/rivers.shp"))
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
    lai_rast <- terra::crop(lai_rast, ext(river))
    extracted_temp <- terra::extract(lai_rast, river)
    rm(lai_rast); gc()
    extracted_temp <- aggregate(extracted_temp[,-1], list(extracted_temp$ID), function(x){mean(x,na.rm=T)})
    for(i in 1:(length(date)+1)){
      extracted_temp[which(extracted_temp[,i] == "NaN"), i] <- 0
    }
    list <- as.data.frame(unlist(extracted_temp[,-1]))
    # 处理日期数据，加入“-”
    month <- rep(date, each=length(rownames(extracted_temp)))
    # 建立三列的数据集
    id <- rep(river$HYRIV_ID, times=length(date))
    data_lai <- as.data.table(cbind(id,month,list))
    colnames(data_lai) <- c("id", "month", "lai")
    rm(date); rm(id); rm(extracted_temp);gc()
    arrow::write_feather(data_lai, paste0("/public4/home/a0s000325/data_modis_without1/", basin_id,"/",b, "_input.feather"))
    rm(date); rm(id); rm(extracted_temp);rm(data_lai);gc()  
  }
  dir.create(paste0("/public4/home/a0s000325/data_modis_without1/",basin_id))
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
    df <- arrow::read_feather(paste0("/public4/home/a0s000325/data_modis_without1/", basin_id,"/",i, "_input.feather"))
    data_lai <- rbind(data_lai, df)
    file.remove(paste0("/public4/home/a0s000325/data_modis_without1/", basin_id,"/",i, "_input.feather"))
  }
  date <- c()
  date1 <- paste0(rep(2000:2024, each=46),rep(sprintf("%03d", seq(1,365,8)), 25))
  for(y in 2000:2024){
    d <- seq(as.Date(paste0(y,"-01-01")), as.Date(paste0(y,"-12-31")), by = "day") %>% format(., "%Y-%m-%d")
    d <- d[seq(1,365,8)]
    date <- c(date, d)
  }
  # 读取数据
  data_mete <- arrow::read_feather(paste0("/public4/home/a0s000325/data_all_without1/", basin_id, "_input.feather"))
  match_indices <- findInterval(
    x = as.Date(data_mete$date),
    vec = as.Date(date),
    rightmost.closed = TRUE  # 包含目标日期本身（如2020-09-13匹配自身）
  )
  data_mete$month <- date[match_indices]
  data_mete <- merge(as.data.frame(data_mete), data_lai, by=c("id","month"), all.x=T)
  
  #fwrite(data_mete, paste0("/public4/home/a0s000325/data_soil/", basin_id, "_input.csv"))
  rm(extracted_temp);gc()
  
  
  arrow::write_feather(data_mete, paste0("/public4/home/a0s000325/data_all_without_MODIS/", basin_id, "_input.feather"))
  rm(data_mete);rm(river);gc()
  
}


river_list <- list.files("/public4/home/a0s000325/CONUS/river_shp/")
# river_list <- list.files("/public4/home/a0s000325/data_all_sa/")
# river_list <- substr(river_list,1,10)
# river_list1 <- list.files("/public4/home/a0s000325/data_all_MODIS_sa/")
# river_list1 <- substr(river_list1, 1, 10)
# river_list <- river_list[-which(river_list %in% river_list1)]
print(river_list)
# lapply(river_list, river_fun)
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
