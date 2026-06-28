# 新算法汇总

library(dissever)
library(keras)
library(caret)
library(terra)
library(raster)
library(sf)
library(sp)
library(parallel)

number <- Sys.getenv("number")
year <- 1961:2024
year <- year[6 * as.numeric(number) - 0:5]
year <- na.exclude(year)
print(year)
funs3 <- function(year){
  
  
  
  dir.create(paste0("/public4/home/a0s000325/t_all/"))
  croptypes_list <- list('barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane',  'groundnuts', 'rapeseed', 'soybeans', 'sunflower', 'cotton')
  
  #croptypes_list <- list('barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton')
  
  # area1 <- "2005Asia"
  plot_maxent3_5 <- function(c){
    c1 <- strsplit(c,"/")
    croptype <- c1[[1]][1]
    year <- c1[[1]][2]
    
    # dr_mask <- raster(paste0("/public4/home/a0s000325/all_ld/",year,"/mask_",croptype,"_",year,".tif"))
    # dr_mask[dr_mask==0]<-NA
    
    dir.create(paste0("/public4/home/a0s000325/t_all/",year))
    dir.create(paste0("/public4/home/a0s000325/t_all/",year,"/4"))
    dir.create(paste0("/public4/home/a0s000325/t_all/",year,"/4_1"))
    dir.create(paste0("/public4/home/a0s000325/t_all/",year,"/4_2"))
    # 这里只更新了maize，后续需要修改
    # if(croptype == "maize"){
    #   dr <- rast(paste0("/public4/home/a0s000325/t_new/all/",year,"/",croptype,".tif"))
    # }else{
    #   dr <- rast(paste0("/public4/home/a0s000325/t/all/",year,"/",croptype,".tif"))
    # }
    # 
    if(file.exists(paste0("/public4/home/a0s000325/t/all/",year,"/",croptype,".tif"))){
      dr <- rast(paste0("/public4/home/a0s000325/t/all/",year,"/",croptype,".tif"))
      names(dr) <- croptype
      # dr <- mask(dr, dr_mask, inverse = T)
      dr[dr<0] <- NA
      writeRaster(dr, paste0("/public4/home/a0s000325/t_all/",year,"/4/",croptype,".tif"),overwrite=TRUE)
      writeRaster(dr, paste0("/public4/home/a0s000325/t_all/",year,"/4_1/",croptype,".tif"),overwrite=TRUE)
      writeRaster(dr, paste0("/public4/home/a0s000325/t_all/",year,"/4_2/",croptype,".tif"),overwrite=TRUE)
      rm(dr);gc()
    }
    
  }
  
  
  
  cl1 <- makeCluster(16)
  clusterEvalQ(cl1,
               {

                 library(terra)
                 library(raster)
                 library(sf)
                 library(sp)

               })
  clusterExport(cl=cl1, varlist=c())
  croptypes_list2 <- paste0(croptypes_list,"/",year)
  parLapply(cl1,croptypes_list2,plot_maxent3_5)
  stopCluster(cl1)
  rm(cl1)
  gc()
  
  
  
  
  
  
  
  plot_maxent3 <- function(c){
    c_1 <- strsplit(c,"/")
    croptype <- c_1[[1]][1]
    year <- as.numeric(c_1[[1]][2])
    I3 <- as.numeric(c_1[[1]][3])
    rast_crop <- raster(paste0("/public4/home/a0s000325/t_all/",year,"/4_",I3,"/",croptype,".tif"))
    # 不允许有负值
    rast_crop[rast_crop <= 0] <- NA
    
    rast_crop <- aggregate(rast_crop, fact=2,na.rm=T)
    
    # 导入辅助数据
    file_supp <- list.files("/public4/home/a0s000325/resample1")
    rast_supp <- stack(paste0("/public4/home/a0s000325/resample1/",file_supp[c(1,11,14,34,15,16,18,19)]))
    rast_supp <- crop(rast_supp[[1:8]], extent(rast_crop))
    rast_supp <- stack(rast_supp[[1:8]])
    
    # dissever降尺度/平滑化
    # 这个函数只能用raster包，不能用terra包
    #strat <- Sys.time()
    set.seed(1234)
    rast_crop_dissever <- dissever(
      coarse = rast_crop,
      fine = rast_supp,
      method = "svmRadialSigma",
      min_iter = 1, max_iter = 3,
      p = 0.005
    )
    #end <- Sys.time()
    # 21min 3dai
    # 5.5h
    # svmRadialSigma 6.563421 mins
    #print(end-strat)
    
    rast_crop_new <- rast(rast_crop_dissever$map)
    rast_crop_new[rast_crop_new < 0] <- 0
    # 0.05转0.1
    #rast_crop_new <- aggregate(rast_crop_new, fact=2)
    rast_crop_new <- crop(rast_crop_new, ext(rast_crop),extend=T)
    
    writeRaster(raster(rast_crop_new), paste0("/public4/home/a0s000325/t_all/",year,"/4_",I3+1,"/",croptype,".tif"),format="GTiff", overwrite=TRUE)
    rm(rast_crop_new);rm(rast_crop_dissever);rm(raster_pre);rm(rast_crop);rm(rast_supp)
    gc()
  }
  
  i3=2
  k_s0 <-1
  k_s1 <-1
  k_s00<-c(1)
  k_s11<-c(1)
  z_0 <- 1
  z_1 <- 1
  while(i3 <= 21 & (z_0 >= 0.001 | z_1 >= 0.001 | i3 <= 13)){
    
    
    dir.create(paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3+1))
    print(i3)
    #############################################
    # 提取各个作物第三步预测值
    file_name <- list.files(paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3))
    if(length(file_name)!=0 ){
      # 提取各个作物第i3步预测值
      file_croptypes <- paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3,"/",file_name)
      rast_list_crop <- rast(file_croptypes)
      # 不允许有负值
      rast_list_crop[rast_list_crop<0] <- 0
      
      name_list <- names(rast_list_crop)
      
      ############################################
      # 二区分三种季节作物
      
      # 1读取作物分季数据csv
      calender_data <- read.csv("/public4/home/a0s000325/crop_calendar1.csv")
      
      # 2裁剪shp美国区域
      v <- vect("/public4/home/a0s000325/Export/Export_Output.shp")
      calender_data <- calender_data[which(calender_data$valid_countryID%in%v$FAOSTAT_12),]
      rast_all_0 <- c()
      rast_all_1 <- c()
      rast_all_2 <- c()
      
      # 这块可以直接rast多层一起算，但是害怕出问题，采用for循环，运行速度会降低
      for(j in c(1:length(name_list))){
        name <- name_list[j]
        rast_crop <- rast_list_crop[[j]]
        # plot(l_name)
        # 提取每个作物对应的分季
        number_c <- which(colnames(calender_data)==name)
        
        # mask掉的区域变为0值，方便后续计算
        # 0代表夏季
        n_0 <- calender_data$valid_countryID[which(calender_data[,number_c]==0)]
        print(n_0)
        if(length(n_0)>0){
          v_0 <- v[which(v$FAOSTAT_12 %in% as.numeric(n_0)),]
          rast_crop_0 <- mask(rast_crop, v_0, updatevalue = 0)
          rast_crop <- mask(rast_crop, v_0, inverse=T, updatevalue = 0)
        }else{
          rast_crop_0 <- rast_crop
          rast_crop_0[] <- 0
        }
        
        # 1代表冬季
        n_1 <- calender_data$valid_countryID[which(calender_data[,number_c]==1)]
        print(n_1)
        if(length(n_1)>0){
          v_1 <- v[which(v$FAOSTAT_12 %in% as.numeric(n_1)),]
          rast_crop_1 <- mask(rast_crop, v_1, updatevalue = 0)
          rast_crop <- mask(rast_crop, v_1, inverse=T, updatevalue = 0)
        }else{
          rast_crop_1 <- rast_crop
          rast_crop_1[] <- 0
        }
        
        # 2代表全年
        n_2 <- calender_data$valid_countryID[which(calender_data[,number_c]==2)]
        print(n_2)
        if(length(n_2)>0){
          v_2 <- v[which(v$FAOSTAT_12 %in% as.numeric(n_2)),]
          rast_crop_2 <- mask(rast_crop, v_2, updatevalue = 0)
        }else{
          rast_crop_2 <- rast_crop
          rast_crop_2[] <- 0
        }
        
        # 组合
        rast_all_0 <- c(rast_all_0, rast_crop_0)
        rast_all_1 <- c(rast_all_1, rast_crop_1)
        rast_all_2 <- c(rast_all_2, rast_crop_2)
        print(j)
        rm(rast_crop_0); rm(rast_crop_1); rm(rast_crop_2); rm(v_0); rm(v_1); rm(v_2)
        gc()
      }
      rast_all_0 <- rast(rast_all_0)
      rast_all_1 <- rast(rast_all_1)
      rast_all_2 <- rast(rast_all_2)
      # 对每个季节作物进行求和
      rast_sum_0 <- sum(rast_all_0,na.rm=T)
      rast_sum_1 <- sum(rast_all_1,na.rm=T)
      rast_sum_2 <- sum(rast_all_2,na.rm=T)
      
      r1 <- sum(rast_all_0[[5]]+rast_all_1[[5]]+rast_all_2[[5]],na.rm=T)
      plot(r1)
      # 夏季=夏季单季+双季
      rast_sum_0 <- rast_sum_0 + rast_sum_2
      
      # 冬季=冬季单季
      rast_sum_1 <- rast_sum_1
      
      # 三计算逐格点最大种植面积
      # 最大种植面积=农田潜在分布
      # 这里先不考虑水体分布，与第五步C1有所差别
      # 导入农田潜在数据
      if(year > 2020){
        year_crop <- 2020
      }else{
        year_crop <- year
      }
      rast_max <- rast(paste0("/public4/home/a0s000325/Processed/cropfrac_",year_crop,".tif"))
      rast_max <- resample(rast_max, rast_sum_1)
      
      # 不允许有负值
      rast_max[rast_max<=0]<-0.00001
      names(rast_max) <- "max"
      gc()
      ###########################################################################
      # 四调整
      # 夏季
      rast_change <- rast_sum_0 - rast_max
      # 不允许有负值
      rast_change[rast_change<0] <- 0
      area <- cellSize(rast_change)/1000000
      k_s0 <- as.numeric(global(rast_change*area, na.rm = T, fun=sum))/
        as.numeric(global(rast_max*area,na.rm = T, fun=sum))
      
      # 调整栅格点
      rast_all_0 <- rast_all_0 * (1-rast_change/rast_sum_0)
      rast_all_0[rast_all_0<0] <- 0
      rast_all_0[is.na(rast_all_0)] <- 0
      rast_all_2 <- rast_all_2 * (1-rast_change/rast_sum_0)
      rast_all_2[rast_all_2<0] <- 0
      rast_all_2[is.na(rast_all_2)] <- 0
      
      # 冬季
      rast_change <- rast_sum_1 - rast_max
      # 不允许有负值
      rast_change[rast_change<0] <- 0
      area <- cellSize(rast_change)/1000000
      k_s1 <- as.numeric(global(rast_change*area, na.rm = T, fun=sum))/
        as.numeric(global(rast_sum_1*area,na.rm = T, fun=sum))
      
      # 调整栅格点
      rast_all_1 <- rast_all_1 * (1-rast_change/rast_sum_1)
      rast_all_1[rast_all_1<0] <- 0
      rast_all_1[is.na(rast_all_1)] <- 0
      
      length_p <- nchar(file_name)
      croptypes_list <- substr(file_name,1,length_p-4)
      rm(rast_change); rm(rast_sum_0); rm(rast_sum_1); rm(rast_sum_2); rm(area); rm(rast_max)
      gc()
      
      
      # 五累加
      for(p in c(1:length(croptypes_list))){
        
        croptype <- croptypes_list[p]
        
        rast_p <- rast_all_0[[p]] + rast_all_1[[p]] + rast_all_2[[p]]
        
        writeRaster(rast_p, paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3+1,"/",croptype,".tif"),overwrite=TRUE)
      }
      rm(rast_p); rm(rast_all_0); rm(rast_all_1); rm(rast_all_2)
      gc()
      
      i3=i3+1  
      dir.create(paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3+1))
      
      
      fun_p <- function(p1){
        p_1 <- strsplit(p1,"/")
        croptype <- p_1[[1]][1]
        i3 <- as.numeric(p_1[[1]][2])
        year <- as.numeric(p_1[[1]][3])
        
        # 一读取数据
        shp_data <- st_read("/public4/home/a0s000325/Export/Export_Output.shp")
        if(year <= 2020){
          shp_data <- shp_data[-362:-364,]
        }
        # shp_data1 <- as.data.frame(shp_data[-which(nchar(shp_data$region)>0),])
        shp_data$continent[which(substr(shp_data$Official_n ,1,5)=="China")]<-"Asia"
        shp_data$continent[which(substr(shp_data$Name_1,1,2)=="US")]<-"Americas"
        shp_data$continent[which(substr(shp_data$Name_1,1,6)=="Brazil")]<-"Americas"
        shp_country <- unique(shp_data$FAOSTAT_12)
        FAO_data <- read.csv(paste0("/public4/home/a0s000325/redist_item_each_area/",year,"_ld.csv"))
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
        
        # 提取统计数据到shp文件中
        # 算中国使这块代码要分县、市、省运行三次，写一个for循环
        # 逻辑就是提取有统计数据的shp，有统计数据的区域进行调整，没有的区域不进行调整，到上一层级再调整
        for (i in seq_along(country_ID)) {
          value <- FAO_data[FAO_data$Area.Code..FAO. == country_ID[[i]] & FAO_data$Item == croptype, "Value"]
          if (!is.na(value) && length(value) > 0 && value != -Inf) {
            shp_data[shp_data$FAOSTAT_12 == country_ID[[i]],"havested_area"] <- max(value,na.rm=T)
          }
        }
        # 只保留有统计数据的矢量
        #shp_data <- shp_data[which(substr(shp_data$Official_n ,1,5)=="China"),]
        shp_data <- shp_data[which(!is.na(shp_data$havested_area) & shp_data$havested_area>0),]
        
        sp.USA <- as(shp_data[,19:21], "Spatial")
        v <- vect("/public4/home/a0s000325/Export/Export_Output.shp")
        # 读取上一代结果
        rast_crop <- rast(paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3,"/",croptype,".tif"))
        # 比例转公顷
        area <- cellSize(rast_crop)/1000000
        rast_crop <- rast_crop * area
        
        # 二根据统计数据进行调整
        # 调整逻辑和C1不同
        # C1的逻辑是要求每个格点的所有作物累加值不超过该格点的最大种植面积
        # 因此C1对不超过最大种植面积的格点不需要调整
        # C2要求每个区域的种植面积满足统计数据
        # 因此超过或少于区域种植面积的的都需要调整
        
        # 同时需要注意的是，对应mask函数来说，掩膜时会对shp线条所在的栅格也进行提取
        # 这会导致相邻的区域会提取两次shp线条所在的栅格
        # 因此提取一次数据后都需要对原始文件进行反向掩膜，inverse = T
        
        # 保存调整比例
        bili <- c()
        rast_crop_new <- rast_crop
        rast_crop_new[] <- NA
        for(ij in c(sort(unique(sp.USA@data$FAOSTAT_12)))){
          # 提取统计数据
          sum_area_true <- sp.USA@data$havested_area[which(sp.USA@data$FAOSTAT_12==ij)]
          if(max(sum_area_true) > 0){
            # 提取对应矢量
            v_area <- v[v$FAOSTAT_12==ij,]
            # 提取对应数据
            rast_area <- mask(rast_crop, v_area)
            rast_crop <- mask(rast_crop, v_area, inverse = T)
            # 计算总值
            sum_area <- as.numeric(global(rast_area, na.rm = T, fun=sum))
            # 跟据比例进行修改
            if(sum_area>0){
              cha <- max(sum_area_true)/sum_area
              if(cha<0){
                cha<-0.000001
              }
              if(cha>2){
                cha<-2
              }
              rast_area <- rast_area*cha
              rast_crop_new <- merge(rast_crop_new, rast_area)
              bili1 <- cbind(ij, cha)
              bili <- as.data.frame(rbind(bili, bili1))
            }
            
          }
          print(ij)
          rm(rast_area); gc()
          
        }
        # 结果转换为比例
        rast_crop_new <- rast_crop_new/area
        # 要求不超过100
        rast_crop_new[rast_crop_new>100]<-100
        rast_crop_new[is.na(rast_crop_new)]<-0
        # 输出此代结果和相关过程文件
        
        writeRaster(rast_crop_new, paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3+1,"/",croptype,".tif"),overwrite=TRUE)
        rm(rast_crop_new);rm(rast_crop);rm(area);gc()
        write.csv(bili,paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3,"/",croptype,".csv"))
        sum_bili <- sum(bili[,2])
        write.csv(sum_bili,paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3,"/",croptype,"_sum.csv"))
        
      }
      
      cl1 <- makeCluster(18)
      clusterEvalQ(cl1,
                   {

                     library(terra)
                     library(raster)
                     library(sf)
                     library(sp)

                   })
      clusterExport(cl=cl1, varlist=c())
      croptypes_list2 <- paste0(croptypes_list,"/",i3,"/",year)
      #fun_p(croptypes_list2)
      parLapply(cl1,croptypes_list2,fun_p)
      stopCluster(cl1)
      # rm(cl1)
      
      
      print(paste0("运行第",i3,"代"))
      print(paste0("夏季误差：",k_s0))
      print(paste0("冬季误差：",k_s1))
      
      i3=i3+1
      
      z_0 <- tail(k_s00, 1) - k_s0
      z_1 <- tail(k_s11, 1) - k_s1
      
      k_s00<-c(k_s00,k_s0)
      k_s11<-c(k_s11,k_s1)
      print(z_0)
      print(z_1)
      print(i3)
      
      write.csv(k_s00,paste0("/public4/home/a0s000325/t_all/",year,"/xia1.csv"))
      write.csv(k_s11,paste0("/public4/home/a0s000325/t_all/",year,"/dong1.csv"))
      if (z_0 < 0.001 & z_0 < 0.001 & i3 > 9) break
      
      # file_list10 <- list.files(paste0("/public4/home/a0s000325/t/",area1,"/2_5_",i3,"/"))
      # file_list11 <- list.files(paste0("/public4/home/a0s000325/t/",area1,"/2_5_",(i3-1),"/"))
      # file_list12 <- setdiff(file_list11, file_list10)
      # if(length(file_list12)!=0){
      #   for(i12 in file_list12){
      #     r12 <- raster(paste0("/public4/home/a0s000325/t/",area1,"/2_5_",(i3-1),"/",i12))
      #     writeRaster(r12, paste0("/public4/home/a0s000325/t/",area1,"/2_5_",i3,"/",i12),format="GTiff", overwrite=TRUE)
      #     writeRaster(r12, paste0("/public4/home/a0s000325/t/",area1,"2_5_",i3,i12),format="GTiff", overwrite=TRUE)
      #   }
      #   
      # }
      # 
      file_list <- list.files(paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3,"/"))
      len_list <- nchar(file_list)
      croptypes_list <- substr(file_list,1,len_list-4)
      dir.create(paste0("/public4/home/a0s000325/t_all/",year,"/4_",i3+1))
      # 运行第三步
      cl1 <- makeCluster(length(croptypes_list))
      clusterEvalQ(cl1,
                   {

                     library(dissever)
                     library(keras)
                     library(caret)
                     library(terra)
                     library(raster)
                     library(sf)
                     library(sp)

                   })
      
      I3 <- i3
      croptypes_list1 <- paste0(croptypes_list,"/",year,"/",I3)
      #plot_maxent3(croptypes_list1)
      clusterExport(cl=cl1,varlist=c())
      parLapply(cl1,croptypes_list1,plot_maxent3)
      stopCluster(cl1)
      #rm(cl1)
      #gc()
      # file_list10 <- list.files(paste0("/public4/home/a0s000325/t/",area1,"/3_5_",i3,"/"))
      # file_list11 <- list.files(paste0("/public4/home/a0s000325/t/",area1,"/3_5_",(i3-1),"/"))
      # file_list12 <- setdiff(file_list11, file_list10)
      # if(length(file_list12)!=0){
      #   for(i12 in file_list12){
      #     r12 <- raster(paste0("/public4/home/a0s000325/t/",area1,"/3_5_",(i3-1),"/",i12))
      #     writeRaster(r12, paste0("/public4/home/a0s000325/t/",area1,"/3_5_",i3,"/",i12),format="GTiff", overwrite=TRUE)
      #     writeRaster(r12, paste0("/public4/home/a0s000325/t/",area1,"3_5_",i3,i12),format="GTiff", overwrite=TRUE)
      #   }
      #   
      # }
      # rm(r12);gc()
      i3=i3+1
      
    }else{
      
      i3 = i3+3
      k_s00<-c(k_s00,0)
      k_s11<-c(k_s11,0)
    }
  }
  write.csv(k_s00,paste0("/public4/home/a0s000325/t_all/",year,"/xia1.csv"))
  write.csv(k_s11,paste0("/public4/home/a0s000325/t_all/",year,"/dong1.csv"))
}

# num_cores <- detectCores() 
# #cl <- makeCluster(num_cores)
# cl <- makeCluster(2)
# clusterEvalQ(cl, 
#              {

#                library(dissever)
#                library(keras)
#                library(caret)
#                library(terra)
#                library(raster)
#                library(sf)
#                library(sp)
#                library(parallel)

#              })
# clusterExport(cl=cl, varlist=c())
#area1 <- list("2005Oceania","2005Europe","2005Asia")
# area <-  c("Africa","Asia","Europe","Americas","Oceania","Antarctica")
# area <-  c("Americas","Africa","Asia","Europe","Oceania","Antarctica")
# y <- c(2005,2004,2003)
# area1 <- c(paste0(y[1],area),paste0(y[2],area),paste0(y[3],area))
# area1 <- c(paste0(y[1],area),paste0(y[2],area),paste0(y[3],area),paste0(y[4],area),paste0(y[5],area),paste0(y[6],area))
#area1 <- list("2005Oceania","2005Antarctica","2005Europe","2005Africa")

#croptypes_list <- list('barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton')


# for(i in y){
#   rast_ld <- rast(paste0("/public4/home/a0s000325/all_ld/",i,"/cropfrac_",croptypes_list,"_",i,".tif"))
#   rast_ld1 <- rast(paste0("/public4/home/a0s000325/all_ld/",i,"/mask_",croptypes_list,"_",i,".tif"))
#   rast_ld <- rast_ld*rast_ld1
#   rast_ld_sum <- sum(rast_ld)
#   cc <- rast(paste0("/public4/home/a0s000325/Processed/cropfrac_",i,".tif"))
#   cc1 <- cc - rast_ld_sum
#   cc1[cc1<0] <- 0
#   cc1 <- mask(cc1,cc)
#   writeRaster(raster(cc1), paste0("/public4/home/a0s000325/Processed3/cropfrac_",i,".tif"),format="GTiff", overwrite=TRUE)
# }
# rm(cc1);rm(rast_ld);rm(rast_ld1);rm(rast_ld_sum);gc()
#year=1961:2020
# year=c(2017,1997,1977)
# area1 <- "2005Asia"
#parLapply(cl,area1,funs3)
# parLapply(cl,year,funs3)
# stopCluster(cl)
# rm(cl)
# gc()
# 20:17
# 15:11
# 13:17
#lapply(year,funs3)

cl <- makeCluster(3)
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
parLapply(cl,year,funs3)
stopCluster(cl)
