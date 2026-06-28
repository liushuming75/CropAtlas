library(dissever)
library(keras)
library(caret)
library(terra)
library(raster)
library(sf)
library(sp)
library(parallel)
library(kernlab)

number <- Sys.getenv("number")
year <- 1961:2024
y <- year[4 * as.numeric(number) - 0:3]
y <- na.exclude(y)

# 设定函数
funs1 <- function(area1){
  dir_name <- "/public4/home/a0s000325/t/"
  # 初始化作物
  dir.create (dir_name)
  #croptypes_list <- list('barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton')
  #croptypes_list <- list('barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane',  'groundnuts', 'rapeseed', 'soybeans', 'sunflower', 'cotton')
  croptypes_list <- list('sugar_beets', 'sugar_caane', 'pulses', 'oil_palm_fruit')
  #croptypes_list <- list('maize')
  
  dir.create (paste0(dir_name,area1))
  dir.create (paste0(dir_name,area1,"/1"))
  # area1 <- "2020Americas"
  # 第一步
  # cropland和SPAM和统计数据融合
  plot_maxent1 <- function(croptype){
    c_1 <- strsplit(croptype,"_")
    area1 <- c_1[[1]][1]
    croptype <- c_1[[1]][2]

    dir_data <- "/public4/home/a0s000325/"
    len_area <- nchar(area1)
    a1 <- substr(area1, 5, len_area)
    year_area <- substr(area1, 1, 4)
    # 1读取csv
    # 1.1读取sf
    shp_data <- st_read(paste0(dir_data, "Export/Export_Output.shp"))
    if(year_area <= 2020){
      shp_data <- shp_data[-362:-364,]
    }
    # shp_data1 <- as.data.frame(shp_data[-which(nchar(shp_data$region)>0),])
    shp_data$continent[which(substr(shp_data$Official_n ,1,5)=="China")]<-"Asia"
    shp_data$continent[which(substr(shp_data$Name_1,1,2)=="US")]<-"Americas"
    shp_data$continent[which(substr(shp_data$Name_1,1,6)=="Brazil")]<-"Americas"
    shp_country <- unique(shp_data$FAOSTAT_12)
    # plot(shp_data)
    FAO_data <- read.csv(paste0(dir_data, "/redist_item_each_area/",year_area,"_ld.csv"))
    FAO_data$Item[which(FAO_data$Item=="Barley")]<-"barley"
    FAO_data$Item[which(FAO_data$Item=="Maize, green")]<-"maize"
    FAO_data$Item[which(FAO_data$Item=="Maize")]<-"maize"
    FAO_data$Item[which(FAO_data$Item=="Millet")]<-"millet"
    FAO_data$Item[which(FAO_data$Item=="Rice, paddy")]<-"rice"
    FAO_data$Item[which(FAO_data$Item=="Sorghum")]<-"sorghum"
    FAO_data$Item[which(FAO_data$Item=="Wheat")]<-"wheat"
    FAO_data$Item[which(FAO_data$Item=="Cassava leaves")]<-"cassava"
    FAO_data$Item[which(FAO_data$Item=="Cassava")]<-"cassava"
    FAO_data$Item[which(FAO_data$Item=="Potatoes")]<-"potatoes"
    FAO_data$Item[which(FAO_data$Item=="Sugar beet")]<-"sugar_beets"
    FAO_data$Item[which(FAO_data$Item=="Sugar cane")]<-"sugar_caane"
    FAO_data$Item[which(FAO_data$Item=="Pulses nes")]<-"pulses"
    FAO_data$Item[which(FAO_data$Item=="Groundnuts, with shell")]<-"groundnuts"
    FAO_data$Item[which(FAO_data$Item=="Rapeseed")]<-"rapeseed"
    FAO_data$Item[which(FAO_data$Item=="Oil palm fruit")]<-"oil_palm_fruit"
    FAO_data$Item[which(FAO_data$Item=="Soybeans")]<-"soybeans"
    FAO_data$Item[which(FAO_data$Item=="Sunflower seed")]<-"sunflower"
    FAO_data$Item[which(FAO_data$Item=="Seed cotton")]<-"cotton"
    FAO_data$Item[which(FAO_data$Item=="Rye")]<-"rye"
    FAO_data$Item[which(FAO_data$Item=="Maize (corn)")] <- "maize"
    FAO_data$Item[which(FAO_data$Item=="Rice")] <- "rice"
    FAO_data$Item[which(FAO_data$Item=="Cassava, fresh")] <- "cassava"
    FAO_data$Item[which(FAO_data$Item=="Potatoes")] <- "potatoes"
    FAO_data$Item[which(FAO_data$Item=="Groundnuts, excluding shelled")] <- "groundnuts"
    FAO_data$Item[which(FAO_data$Item=="Rape or colza seed")] <- "rapeseed"
    FAO_data$Item[which(FAO_data$Item=="Soya beans")] <- "soybeans"
    FAO_data$Item[which(FAO_data$Item=="Seed cotton, unginned")] <- "cotton"
    FAO_country <- unique(FAO_data$Area.Code..FAO.)
    # FAO_data[which(FAO_data$Item=="Maize"),]
    country_ID <- intersect(shp_country,FAO_country)
    shp_data$havested_area <- NA
    
    for (i in seq_along(country_ID)) {
      value <- FAO_data[FAO_data$Area.Code..FAO. == country_ID[[i]] & FAO_data$Item == croptype, "Value"]
      if (!is.na(value) && length(value) > 0 && value != -Inf) {
        shp_data[shp_data$FAOSTAT_12 == country_ID[[i]],"havested_area"] <- max(value,na.rm=T)
      }
    }
    shp_data <-shp_data[which(!is.na(shp_data$havested_area)),]
    
    # plot(shp_data$havested_area)
    # 1.2选取各洲区域
    selected_shp <- shp_data[shp_data$continent==a1,]
    
    rm(shp_country);rm(shp_data);rm(FAO_country);rm(FAO_data);gc()
    
    # 1.3裁剪shp各洲区域
    v <- vect(paste0(dir_data, "Export/Export_Output.shp"))
    v <- v[which(v$continent == a1),]
    
    if(sum(selected_shp$havested_area,na.rm = T)!=0){
      # plot(selected_shp$havested_area)
      # sf转sp
      sp_region <- as(selected_shp[,19:21], "Spatial")
      
      
      # 导入maxent结果
      maxent_dir <- paste(dir_data, 'data/',croptype,'-maxent-predictions.tif',sep='', collapse = '')
      maxent_data <- rast(maxent_dir)
      maxent_data <- aggregate(maxent_data, fact=2, fun = "mean", na.rm = TRUE)
      
      # 输入初始空间分布，SPAM
      ditem <- rast(paste0(dir_data, "item_crop_ratio/SPAM_rate_", croptype, "_for_crop_2010.nc"))
      ditem <- aggregate(ditem, fact=2,fun = "mean", na.rm = TRUE)
      # plot(fraction_initial)
      # 3融合数据 0-1
      fraction_initial <- maxent_data * ditem
      fraction_initial <- crop(mask(fraction_initial, v), v)
      
      
      rm(maxent_data);rm(ditem);gc()
      fraction_final <- fraction_initial
      fraction_final[] <- NA
      area <- cellSize(fraction_final)/1000000
      
      # 4每个洲进行调整
      # 与统计数据对比
      for(ij in c(sp_region@data$FAOSTAT_12)){
        # 裁剪出每个洲的rast
        v_region <- v[v$FAOSTAT_12==ij,]
        frac_region <- mask(fraction_initial, v_region)
        fraction_initial <- mask(fraction_initial, v_region, inverse = T)
        # plot(frac_region)
        
        # 计算总值
        frac_region <- frac_region * area
        sum_region <- as.numeric(global(frac_region, na.rm = T, fun=sum))
        # 每个州对应的值
        value_region <- max(sp_region@data$havested_area[which(sp_region@data$FAOSTAT_12==ij)])
        
        # 跟据比例进行修改
        perc <- value_region/sum_region
        frac_region <- frac_region * perc
        
        # 组合
        fraction_final <- merge(fraction_final, frac_region)
      }
      
      # 转换为比例0-100
      fraction_final <- fraction_final/area
      
      # 去除无作物的栅格
      # 小作物去除0.05%
      # 大作物去除0.25%
      if(croptype=="maize" | croptype=="wheat" | croptype=="rice"){
        fraction_final[fraction_final<0.25]<-NA
      }else if(croptype=="sugar_beets" | croptype=="sugar_caane"){
        fraction_final[fraction_final<0.01]<-NA
      }else{
        fraction_final[fraction_final<0.05]<-NA
      }
      
      
      # 保存作物分布为tif文件
      terra::writeRaster(fraction_final, paste0(dir_name, area1, "/1/fraction_final_0.1_", croptype, ".tif"),overwrite=TRUE)
      rm(fraction_final); gc()
    }
  }
  cl1 <- makeCluster(4)
  clusterEvalQ(cl1,
               {
                 
                 library(terra)
                 library(raster)
                 library(sf)
                 library(sp)
               })
  clusterExport(cl=cl1, varlist=c())
  croptypes_list <- paste0(area1,"_",croptypes_list)
  # lapply(croptypes_list,plot_maxent1)
  parLapply(cl1,croptypes_list,plot_maxent1)
}

num_cores <- detectCores() 
cl <- makeCluster(num_cores)
cl <- makeCluster(12)
clusterEvalQ(cl, 
             {
               
               library(dissever)
               library(keras)
               library(caret)
               library(terra)
               library(raster)
               library(sf)
               library(sp)
               library(parallel)
             })
clusterExport(cl=cl, varlist=c())
#area1 <- list("2005Oceania","2005Europe","2005Asia")
area <-  c("Oceania","Asia","Americas","Africa","Europe")
#area <-  c("China")
# y <- 1961:2020
#area1 <- c(paste0(y[1],area))
area1 <- as.vector(outer(y, area, paste0))
print(area1)
parLapply(cl, area1, funs1)
stopCluster(cl)
# lapply(area1, funs1)
  
  
  
  
funs2 <- function(area1){ 
  dir_name <- "/public4/home/a0s000325/t/"
  # 初始化作物
  dir.create (dir_name)
  #croptypes_list <- list('barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton')
  #croptypes_list <- list('maize')
  croptypes_list <- list('sugar_beets', 'sugar_caane', 'pulses', 'oil_palm_fruit')
  
  # 第二步
  # 插值
  plot_maxent2 <- function(croptype){
    c_1 <- strsplit(croptype,"_")
    area1 <- c_1[[1]][1]
    croptype <- c_1[[1]][2]

    dir_data <- "/public4/home/a0s000325/"
    len_area <- nchar(area1)
    a1 <- substr(area1,5,len_area)
    year_area <- substr(area1,1,4)
    
    
    # 1读取csv
    # 1.1读取sf
    shp_data <- st_read(paste0(dir_data, "/Export/Export_Output.shp"))
    if(year_area <= 2020){
      shp_data <- shp_data[-362:-364,]
    }
    shp_data$continent[which(substr(shp_data$Official_n ,1,5)=="China")]<-"Asia"
    shp_data$continent[which(substr(shp_data$Name_1,1,2)=="US")]<-"Americas"
    shp_data$continent[which(substr(shp_data$Name_1,1,6)=="Brazil")]<-"Americas"
    shp_country <- unique(shp_data$FAOSTAT_12)
    
    FAO_data <- read.csv(paste0(dir_data,"redist_item_each_area/",year_area,"_ld.csv"))
    FAO_data$Item[which(FAO_data$Item=="Barley")]<-"barley"
    FAO_data$Item[which(FAO_data$Item=="Maize, green")]<-"maize"
    FAO_data$Item[which(FAO_data$Item=="Maize")]<-"maize"
    FAO_data$Item[which(FAO_data$Item=="Millet")]<-"millet"
    FAO_data$Item[which(FAO_data$Item=="Rice, paddy")]<-"rice"
    FAO_data$Item[which(FAO_data$Item=="Sorghum")]<-"sorghum"
    FAO_data$Item[which(FAO_data$Item=="Wheat")]<-"wheat"
    FAO_data$Item[which(FAO_data$Item=="Cassava leaves")]<-"cassava"
    FAO_data$Item[which(FAO_data$Item=="Cassava")]<-"cassava"
    FAO_data$Item[which(FAO_data$Item=="Potatoes")]<-"potatoes"
    FAO_data$Item[which(FAO_data$Item=="Sugar beet")]<-"sugar_beets"
    FAO_data$Item[which(FAO_data$Item=="Sugar cane")]<-"sugar_caane"
    FAO_data$Item[which(FAO_data$Item=="Pulses nes")]<-"pulses"
    FAO_data$Item[which(FAO_data$Item=="Groundnuts, with shell")]<-"groundnuts"
    FAO_data$Item[which(FAO_data$Item=="Rapeseed")]<-"rapeseed"
    FAO_data$Item[which(FAO_data$Item=="Oil palm fruit")]<-"oil_palm_fruit"
    FAO_data$Item[which(FAO_data$Item=="Soybeans")]<-"soybeans"
    FAO_data$Item[which(FAO_data$Item=="Sunflower seed")]<-"sunflower"
    FAO_data$Item[which(FAO_data$Item=="Seed cotton")]<-"cotton"
    FAO_data$Item[which(FAO_data$Item=="Rye")]<-"rye"
    FAO_data$Item[which(FAO_data$Item=="Maize (corn)")] <- "maize"
    FAO_data$Item[which(FAO_data$Item=="Rice")] <- "rice"
    FAO_data$Item[which(FAO_data$Item=="Cassava, fresh")] <- "cassava"
    FAO_data$Item[which(FAO_data$Item=="Potatoes")] <- "potatoes"
    FAO_data$Item[which(FAO_data$Item=="Groundnuts, excluding shelled")] <- "groundnuts"
    FAO_data$Item[which(FAO_data$Item=="Rape or colza seed")] <- "rapeseed"
    FAO_data$Item[which(FAO_data$Item=="Soya beans")] <- "soybeans"
    FAO_data$Item[which(FAO_data$Item=="Seed cotton, unginned")] <- "cotton"
    FAO_country <- unique(FAO_data$Area.Code..FAO.)
    country_ID <- intersect(shp_country,FAO_country)
    shp_data$havested_area <- NA
    
    for (i in seq_along(country_ID)) {
      value <- FAO_data[FAO_data$Area.Code..FAO. == country_ID[[i]] & FAO_data$Item == croptype, "Value"]
      if (!is.na(value) && length(value) > 0 && value != -Inf) {
        shp_data[shp_data$FAOSTAT_12 == country_ID[[i]],"havested_area"] <- max(value,na.rm=T)
      }
    }
    shp_data <-shp_data[which(!is.na(shp_data$havested_area)),]
    
    # plot(shp_data$havested_area)
    # 1.2选取各洲区域
    selected_shp <- shp_data[shp_data$continent==a1,]
    
    
    # 1.3裁剪shp各洲区域
    v <- vect(paste0(dir_data, "Export/Export_Output.shp"))
    v <- v[which(v$continent == a1),]
    
    
    sp_region <- as(selected_shp[,19:21], "Spatial")
    rm(shp_country);rm(shp_data);rm(FAO_country);rm(FAO_data);gc()
    
    ## 二插值
    fraction <- rast(paste0("/public4/home/a0s000325/t/", area1, "/1/fraction_final_0.1_", croptype, ".tif"))
    fraction[fraction<0] <- 0
    
    fraction_new <- fraction
    
    # 运行三次
    strat <- Sys.time()
    for(i in 1:2){
      
      # 输入值必须大于等于0
      fraction_new[fraction_new<0] <- 0
      
      # 7*7插值
      fraction_final <- focal(raster(fraction_new),
                      w = matrix(1, nrow = 7,ncol = 7),
                      fun = mean, na.rm=T)
      
      # 调整NA，插值导致部分原始NA区域有值
      fraction_final <- rast(fraction_final)
      fraction_final <- mask(fraction_final, fraction)
      
      ## 每个洲的修正
      fraction_new_1 <- fraction_new
      fraction_new_1[] <- NA
      
      for(j in c(sp_region@data$FAOSTAT_12)){
        # 插值前值
        v_region <- v[v$FAOSTAT_12==j,]
        rast_region <- crop(mask(fraction,v_region),v_region)
        area <- cellSize(rast_region)/1000000
          
        value_old <- as.numeric(global(rast_region*area, na.rm = T, fun=sum))
        
        
        # 插值后值
        v_region <- v[v$FAOSTAT_12==j,]
        rast_region <- crop(mask(fraction_final,v_region),v_region)
        area <- cellSize(rast_region)/1000000
        
        value_new <- as.numeric(global(rast_region*area, na.rm = T, fun=sum))
        rast_region <- mask(crop(fraction_new,v_region),v_region)
        fraction_new <- mask(fraction_new, v_region, inverse=T)
        # change
        if(!is.na(value_old) & !is.na(value_new)){
          change <- (value_old-value_new)/value_old
        
        
          # 只调整大于等于0.05的区域
          # 调整策略：比原值大10%，则减少原值10%
          if(abs(change) >= 0.05){
            rast_region <- rast_region * (1+change)
          }
        }
        
        fraction_new_1 <- merge(fraction_new_1, rast_region)
      }
      
      fraction_new <- fraction_new_1
      rm(fraction_new_1);rm(rast_region);rm(v_region);gc()
    }
    end <- Sys.time()
    # 7.7mins
    print(end-strat)
    # 输入值必须大于等于0
    fraction_new[fraction_new<0] <- 0
    
    # 7*7插值
    fraction_final <- focal(raster(fraction_new),
                            w = matrix(1, nrow = 7,ncol = 7),
                            fun = mean, na.rm=T)
    
    # 调整NA，插值导致部分原始NA区域有值
    fraction_final <- rast(fraction_final)
    fraction_final <- mask(fraction_final, fraction)
    
    writeRaster(fraction_final, paste0("/public4/home/a0s000325/t/", area1, "/2/fraction_final_0.1_", croptype, ".tif"),overwrite=TRUE)
    rm(fraction_new);rm(fraction_final);gc()
  }
  
  
  ## 三降尺度
  
  plot_maxent3 <- function(croptype){
    c_1 <- strsplit(croptype,"_")
    area1 <- c_1[[1]][1]
    croptype <- c_1[[1]][2]
    dir_data <- "/public4/home/a0s000325/"
    len_area <- nchar(area1)
    a1 <- substr(area1,5,len_area)
    year_area <- substr(area1,1,4)
    
    # 1读取csv
    # 1.1读取sf
    shp_data <- st_read(paste0(dir_data, "/Export/Export_Output.shp"))
    if(year_area <= 2020){
      shp_data <- shp_data[-362:-364,]
    }
    shp_data$continent[which(substr(shp_data$Official_n ,1,5)=="China")]<-"Asia"
    shp_data$continent[which(substr(shp_data$Name_1,1,2)=="US")]<-"Americas"
    shp_data$continent[which(substr(shp_data$Name_1,1,6)=="Brazil")]<-"Americas"
    shp_country <- unique(shp_data$FAOSTAT_12)
    
    FAO_data <- read.csv(paste0(dir_data, "/redist_item_each_area/", year_area, "_ld.csv"))
    FAO_data$Item[which(FAO_data$Item=="Barley")]<-"barley"
    FAO_data$Item[which(FAO_data$Item=="Maize, green")]<-"maize"
    FAO_data$Item[which(FAO_data$Item=="Maize")]<-"maize"
    FAO_data$Item[which(FAO_data$Item=="Millet")]<-"millet"
    FAO_data$Item[which(FAO_data$Item=="Rice, paddy")]<-"rice"
    FAO_data$Item[which(FAO_data$Item=="Sorghum")]<-"sorghum"
    FAO_data$Item[which(FAO_data$Item=="Wheat")]<-"wheat"
    FAO_data$Item[which(FAO_data$Item=="Cassava leaves")]<-"cassava"
    FAO_data$Item[which(FAO_data$Item=="Cassava")]<-"cassava"
    FAO_data$Item[which(FAO_data$Item=="Potatoes")]<-"potatoes"
    FAO_data$Item[which(FAO_data$Item=="Sugar beet")]<-"sugar_beets"
    FAO_data$Item[which(FAO_data$Item=="Sugar cane")]<-"sugar_caane"
    FAO_data$Item[which(FAO_data$Item=="Pulses nes")]<-"pulses"
    FAO_data$Item[which(FAO_data$Item=="Groundnuts, with shell")]<-"groundnuts"
    FAO_data$Item[which(FAO_data$Item=="Rapeseed")]<-"rapeseed"
    FAO_data$Item[which(FAO_data$Item=="Oil palm fruit")]<-"oil_palm_fruit"
    FAO_data$Item[which(FAO_data$Item=="Soybeans")]<-"soybeans"
    FAO_data$Item[which(FAO_data$Item=="Sunflower seed")]<-"sunflower"
    FAO_data$Item[which(FAO_data$Item=="Seed cotton")]<-"cotton"
    FAO_data$Item[which(FAO_data$Item=="Rye")]<-"rye"
    FAO_data$Item[which(FAO_data$Item=="Maize (corn)")] <- "maize"
    FAO_data$Item[which(FAO_data$Item=="Rice")] <- "rice"
    FAO_data$Item[which(FAO_data$Item=="Cassava, fresh")] <- "cassava"
    FAO_data$Item[which(FAO_data$Item=="Potatoes")] <- "potatoes"
    FAO_data$Item[which(FAO_data$Item=="Groundnuts, excluding shelled")] <- "groundnuts"
    FAO_data$Item[which(FAO_data$Item=="Rape or colza seed")] <- "rapeseed"
    FAO_data$Item[which(FAO_data$Item=="Soya beans")] <- "soybeans"
    FAO_data$Item[which(FAO_data$Item=="Seed cotton, unginned")] <- "cotton"
    FAO_country <- unique(FAO_data$Area.Code..FAO.)
    # FAO_data[which(FAO_data$Item=="Maize"),]
    country_ID <- intersect(shp_country,FAO_country)
    shp_data$havested_area <- NA
    
    for (i in seq_along(country_ID)) {
      value <- FAO_data[FAO_data$Area.Code..FAO. == country_ID[[i]] & FAO_data$Item == croptype, "Value"]
      if (!is.na(value) && length(value) > 0 && value != -Inf) {
        shp_data[shp_data$FAOSTAT_12 == country_ID[[i]],"havested_area"] <- max(value,na.rm=T)
      }
    }
    shp_data <-shp_data[which(!is.na(shp_data$havested_area)),]
    
    selected_shp <- shp_data[shp_data$continent==a1,]
    
    # 1.3裁剪shp各洲区域
    v <- vect(paste0(dir_data, "Export/Export_Output.shp"))
    v <- v[which(v$continent == a1),]
    
    sp_region <- as(selected_shp[,19:21], "Spatial")
    rm(shp_country);rm(shp_data);rm(FAO_country);rm(FAO_data);gc()
    

    rast_crop <- rast(paste0("/public4/home/a0s000325/t/",area1,"/2/fraction_final_0.1_",croptype,".tif"))
    rast_crop1 <- rast(paste0("/public4/home/a0s000325/t/",area1,"/3/fraction_final_0.1_",croptype,".tif"))
    # 不允许有负值
    rast_crop[rast_crop < 0] <- 0
    
    
    if (sum(!is.na(values(rast_crop))) < 1) {
      return(NULL)

    }else{
      # 导入辅助数据
      # file_supp <- list.files("/public4/home/a0s000325/resample1")
      # rast_supp <- stack(paste0("/public4/home/a0s000325/resample1/",file_supp[c(1,11,14,34,15,16,18,19)]))
      # rast_supp <- crop(rast_supp[[1:8]], extent(rast_crop))
      # rast_supp <- stack(rast_supp[[1:8]])
      
      # # dissever降尺度/平滑化
      # # 这个函数只能用raster包，不能用terra包
      # #strat <- Sys.time()
      # set.seed(1234)
      # rast_crop_dissever <- dissever(
      #   coarse = rast_crop,
      #   fine = rast_supp,
      #   method = "svmRadialSigma",
      #   min_iter = 5, max_iter = 10,
      #   p = 0.05
      # )
        
      # rast_crop_new <- rast(rast_crop_dissever$map)
      # rast_crop_new[rast_crop_new < 0] <- 0
      # 0.05转0.1
      #rast_crop_new <- aggregate(rast_crop_new, fact=2,na.rm=T)
      # rast_crop_new <- crop(rast_crop_new, ext(rast_crop),extend=T)
      # rm(rast_crop_dissever);rm(rast_supp);gc()
    
      ## 每个洲的修正
      rast_crop_new <- rast_crop1
      rast_crop_new_1 <- rast_crop1
      rast_crop_new_1[] <- NA
      
      for(j in c(sp_region@data$FAOSTAT_12)){
        # dissever前值
        v_region <- v[v$FAOSTAT_12==j,]
        rast_region <- mask(crop(rast_crop,v_region),v_region)
        area <- cellSize(rast_region)/1000000
        
        value_old <- as.numeric(global(rast_region*area, na.rm = T, fun=sum))
        
        
        # dissever后值
        v_region <- v[v$FAOSTAT_12==j,]
        rast_region <- mask(crop(rast_crop1,v_region),v_region)
        area <- cellSize(rast_region)/1000000
        
        value_new <- as.numeric(global(rast_region*area, na.rm = T, fun=sum))
        # change
        change <- (value_new-value_old)/value_old
        
        
        rast_crop_new <- mask(rast_crop_new, v_region, inverse=T)
        # 只调整大于等于0.05的区域
        # 调整策略：比原值大10%，则减少原值10%
        if(!is.na(change)){
          if(abs(change) >= 0.05){
            rast_region <- rast_region * (1+change)
          }
        }
        
        rast_crop_new_1 <- merge(rast_crop_new_1, rast_region)
      }
        
      writeRaster(rast_crop_new_1, paste0("/public4/home/a0s000325/t/",area1,"/4/fraction_final_0.1_",croptype,".tif"),overwrite=TRUE)
      rm(rast_crop_new_1);rm(rast_crop_new);rm(rast_crop);rm(rast_region);gc()
    }
    
  }

  
  
  # dir.create(paste0(dir_name, area1))
  # dir.create(paste0(dir_name, area1,"/1"))
  # 
  # 
  # lapply(croptypes_list, plot_maxent1)
  
  # 修改作物名称
  # 去除该区域没有的作物
  
  file_list <- list.files(paste0(dir_name, area1, "/1/"))
  len_list <- nchar(file_list)
  croptypes_list <- substr(file_list,20,len_list-4)
  
  cl1 <- makeCluster(4)
  clusterEvalQ(cl1,
               {
                 
                 library(dissever)
                 library(keras)
                 library(caret)
                 library(terra)
                 library(raster)
                 library(sf)
                 library(sp)
                 library(parallel)
                 library(kernlab)
               })
  clusterExport(cl=cl1, varlist=c())
  
  croptypes_list <- paste0(area1,"_",croptypes_list)
  # dir.create (paste0(dir_name,area1,"/2"))
  # #lapply(croptypes_list, plot_maxent2)
  # parLapply(cl1,croptypes_list,plot_maxent2)
  
  
  dir.create(paste0(dir_name, area1, "/4"))
  #lapply(croptypes_list, plot_maxent3)
  parLapply(cl1, croptypes_list, plot_maxent3)
  stopCluster(cl1)
}

num_cores <- detectCores() 
#cl <- makeCluster(num_cores)
cl <- makeCluster(12)
clusterEvalQ(cl, 
             {
               
               library(dissever)
               library(keras)
               library(caret)
               library(terra)
               library(raster)
               library(sf)
               library(sp)
               library(parallel)
               library(kernlab)
             })
clusterExport(cl=cl, varlist=c())
#area1 <- list("2005Oceania","2005Europe","2005Asia")
area <-  c("Oceania","Asia","Americas","Africa","Europe")
# area <-  c("China")
# y <- 1961:2020

#y <- y[which(!file.exists(paste0("/public4/home/a0s000325/t/",y,"China/3/fraction_final_0.1_wheat.tif")))]
#area1 <- c(paste0(y[1],area))
area1 <- as.vector(outer(y, area, paste0))

#area1 <- list("2005Oceania","2005Antarctica","2005Europe","2005Africa")
# lapply(area1, funs2)
# area1 <- "2005Asia"
print(area1)
parLapply(cl, area1, funs2)
stopCluster(cl)

#lapply(area1, funs2)


# plot(rast("/public4/home/a0s000325/t/1964China/1/fraction_final_0.1_maize.tif"))
# for(i in y){
#   print(i)
#   print(length(list.files(paste0("/public4/home/a0s000325/t/",i,"China/3/"))))
# }
