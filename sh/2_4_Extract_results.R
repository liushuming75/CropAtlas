library(terra)
library(raster)
library(parallel)



dir.create (paste0("/public4/home/a0s000325/t_all/all"))


Fun_all <- function(year){
  dir.create (paste0("/public4/home/a0s000325/t_all/all/",year))
  df <- read.csv(paste0("/public4/home/a0s000325/t_all/",year,"/dong1.csv"))[,-1]
  len <- (length(df)-2)*3+2
  write.csv(len,paste0("/public4/home/a0s000325/t_all/",year,"/len.csv"))

  croptypes_list <- list('barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton')
  for(j in 1:18){
    
    file2 <- paste0("/public4/home/a0s000325/t_all/",year,"/4_",len,"/",croptypes_list[j],".tif")
    
    
    if(file.exists(file2)){
      rast1 <- raster(file2)
      writeRaster(rast1, paste0("/public4/home/a0s000325/t_all/all/",year,"/",croptypes_list[j],".tif"),format="GTiff", overwrite=TRUE)
    
    }
    
    
  }

}

num_cores <- detectCores() 
#cl <- makeCluster(num_cores)
cl <- makeCluster(22)
clusterEvalQ(cl, 
             {
               
               
               library(terra)
               library(raster)
               
             })
clusterExport(cl=cl, varlist=c())

# year <- 1961:2017
year <- c(1961:2024)
# year <- 2006:2011

parLapply(cl,year,Fun_all)
stopCluster(cl)

