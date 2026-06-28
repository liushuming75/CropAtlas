library(terra)
library(parallel)
library(dplyr)
library(data.table)
library(lubridate)
dir.create(paste0("/public4/home/a0s000325/data_mete_without_test5/"))
basin_id <- "4040027950"
river_fun <- function(basin_id){
  dir.create(paste0("/public4/home/a0s000325/data_mete_without_test5/",basin_id))
  fun <- function(bb){
    basin_id <- substr(bb, 1, 10)
    b <- as.numeric(substr(bb, 11, 12))
    if(b < 19){
      begin <- 1982 + 4 * (b-11)
      final <- 1981 + 4 * (b-10)
      final1 <- 1981 + 4 * (b-10)
    }else{
      begin <- 2014
      final <- 2018
      final1 <- 2014
    }
    
    
    v_path <- "/public4/home/a0s000325/generate_rivernet/"
    era5_path <- "/public4/home/a0s000325/ERA5/"
    river_path <- "/public4/home/a0s000325/Tropics_without/"
    
    
    river <- vect(paste0(river_path,  basin_id, "/major_rivers.shp"))
    # 提取河段的级数
    order_range <- unique(river$ORD_STRA)
    #order_range <- order_range[which(order_range>2)]
    data_water <- data.table()
    for(order in order_range){
      print(order)
      
      river_order <- river[river$ORD_STRA == order,]
      if(order>7){order<-7}
      files_temp <- paste0("intplt_",
                           seq(as.Date(paste0(begin,"-01-01")), 
                               as.Date(paste0(final1,"-12-31")), by = "month") %>% format(., "%Y-%m-"),
                           order-3,".tif")
      rast_temp <- rast(paste0(v_path, files_temp))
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
    if(b == 17){
      date_month <- c(seq(as.Date(paste0(begin,"-01-01")), as.Date(paste0(final,"-12-31")), by = "month") %>% format(., "%Y%m"),
                      seq(as.Date(paste0(2019,"-01-01")), as.Date(paste0(2019,"-12-31")), by = "month") %>% format(., "%Y%m"))
      date1 <- c(seq(as.Date(paste0(begin,"-01-01")), as.Date(paste0(final,"-12-31")), by = "day") %>% format(., "%Y-%m-%d"),
                 seq(as.Date(paste0(2019,"-01-01")), as.Date(paste0(2019,"-12-31")), by = "day") %>% format(., "%Y-%m-%d"))
    }else if(b==18){
      date_month <- c(seq(as.Date(paste0(begin,"-01-01")), as.Date(paste0(final,"-12-31")), by = "month") %>% format(., "%Y%m"),
                      seq(as.Date(paste0(2020,"-01-01")), as.Date(paste0(2020,"-12-31")), by = "month") %>% format(., "%Y%m"))
      date1 <- c(seq(as.Date(paste0(begin,"-01-01")), as.Date(paste0(final,"-12-31")), by = "day") %>% format(., "%Y-%m-%d"),
                 seq(as.Date(paste0(2020,"-01-01")), as.Date(paste0(2020,"-12-31")), by = "day") %>% format(., "%Y-%m-%d"))
    }else{
      date_month <- seq(as.Date(paste0(begin,"-01-01")), as.Date(paste0(final,"-12-31")), by = "month") %>% format(., "%Y%m")
      date1 <- seq(as.Date(paste0(begin,"-01-01")), as.Date(paste0(final,"-12-31")), by = "day") %>% format(., "%Y-%m-%d")
    }
    
    
    mete_list <- c("pev", "sro", "ssrd", "ssro", "tp")
    mete <- mete_list[2]
    date <- rep(date1, each=length(river$HYRIV_ID))
    id <- rep(river$HYRIV_ID, times=length(date1))
    data_mete <- cbind(id,date)
    for(mete in mete_list){
      if(b == 17){
        files_mete <- paste0(era5_path, mete,"/",c(begin:final, 2019),".tif")
      }else if(b==18){
        files_mete <- paste0(era5_path, mete,"/",c(begin:final, 2020),".tif")
      }else{
        files_mete <- paste0(era5_path, mete,"/",c(begin:final),".tif")
      }
      
      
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
    data_water <- merge(as.data.frame(data_water), data_mete, by=c("id","date"), all.y=T)
    
    
    rm(river)
    
    fwrite(data_water, paste0("/public4/home/a0s000325/data_mete_without_test5/", basin_id,"/",b, "_input.csv"))
    rm(data_water)
    gc()
  }
  cl1 <- makeCluster(9)
  clusterEvalQ(cl1,
               {
                 library(terra)
                 library(dplyr)
                 library(data.table)
                 library(lubridate)
               })
  clusterExport(cl=cl1, c())
  river_list1 <- paste0(basin_id, 11:19)
  parLapply(cl1, river_list1, fun)
  stopCluster(cl1)
  data <- c()
  for(i in 11:19){
    df <- fread(paste0("/public4/home/a0s000325/data_mete_without_test5/", basin_id,"/",i, "_input.csv"))
    data <- rbind(data, df)
    file.remove(paste0("/public4/home/a0s000325/data_mete_without_test5/", basin_id,"/",i, "_input.csv"))
  }
  fwrite(data, paste0("/public4/home/a0s000325/data_mete_without5/", basin_id,"_input.csv"))
  rm(data);rm(df)
  gc()
}
dir.create("/public4/home/a0s000325/data_mete_without5/")
river_list <- list.files("/public4/home/a0s000325/Tropics_without/")[253:315]
river_list1 <- list.files("/public4/home/a0s000325/data_mete_without5/")
river_list1 <- substr(river_list1, 1, 10)
river_list <- river_list[which(river_list %in% river_list1)]
print(river_list)
#river_list <- "4040032880"

# cl <- makeCluster(7)
# clusterEvalQ(cl,
#              {
#                library(terra)
#                library(dplyr)
#                library(data.table)
#                library(lubridate)
#                library(parallel)
#              })
# clusterExport(cl=cl, c())
# parLapply(cl, river_list, river_fun)
# stopCluster(cl)

river_fun <- function(basin_id){
  # 1、读取河网shp
  river_path <- "/public4/home/a0s000325/Tropics_without/"
  river <- vect(paste0(river_path,  basin_id, "/major_rivers.shp"))
  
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
  data_mete <- fread(paste0("/public4/home/a0s000325/data_mete_without5/", basin_id, "_input.csv"))
  data_mete <- merge(as.data.frame(data_mete), extracted_temp, by="id", all.x=T)
  #fwrite(data_mete, paste0("/public4/home/a0s000325/data_soil/", basin_id, "_input.csv"))
  rm(extracted_temp);gc()
  
  # GIMMS4g lai
  date <- seq(as.Date("1982-01-01"), as.Date("2020-12-31"), by = "month") %>% format(., "%Y%m")
  date <- c(paste0(date,"01"),paste0(date,"02"))
  # 读取lai数据
  lai_rast <- rast(paste0("/public4/home/a0s000325/GIMMS_LAI_4g_halfmonth/", date, ".tif"))
  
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
  # 读取数据
  data_mete$month <- paste0(substr(data_mete$date,1,4),
                            substr(data_mete$date,6,7),
                            ifelse(substr(data_mete$date,9,10)<16,"01","02"))
  data_mete <- merge(as.data.frame(data_mete), data_lai, by=c("id","month"), all.x=T)
  
  rm(data_lai)
  gc()
  
  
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
  colnames(extracted_temp)[1] <- c("id", "dem")
  # 读取之前数据
  data_mete <- merge(as.data.frame(data_mete), extracted_temp, by="id", all.x=T)
  arrow::write_feather(data_mete, paste0("/public4/home/a0s000325/data_all_without/", basin_id, "_input.feather"))
  rm(data_mete);rm(river);gc()
  file.remove(paste0("/public4/home/a0s000325/data_mete_without5/", basin_id, "_input.csv"))
}

dir.create("/public4/home/a0s000325/data_all_without/")
#river_list <- list.files("/public4/home/a0s000325/Tropics_without/")
cl <- makeCluster(12)
clusterEvalQ(cl, 
             {
               library(terra)
               library(dplyr)
               library(data.table)
               library(lubridate)
             })
clusterExport(cl=cl, c())
parLapply(cl, river_list, river_fun)
stopCluster(cl)
