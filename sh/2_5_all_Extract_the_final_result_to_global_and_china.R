library(terra)
library(raster)
library(parallel)
library(sf)


dir.create (paste0("/public4/home/a0s000325/Global"))
dir.create (paste0("/public4/home/a0s000325/China"))


Fun_all <- function(year){
  dir.create (paste0("/public4/home/a0s000325/Global/",year))
  dir.create (paste0("/public4/home/a0s000325/China/",year))
  k_s00 <- read.csv(paste0("/public4/home/a0s000325/5_new/",year,"/xia1.csv"))[,-1]
  k <- length(k_s00)*2-1

  croptypes_list <- list('barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton')
  for(j in 1:18){
    file2 <- paste0("/public4/home/a0s000325/5_new/",year,"/5_",k,"/",croptypes_list[j],".tif")
    rast1 <- rast(file2)
    write.csv(k,paste0("/public4/home/a0s000325/5_new/",year,"/k.csv"))

    writeRaster(raster(rast1), paste0("/public4/home/a0s000325/Global/",year,"/",croptypes_list[j],".tif"),format="GTiff", overwrite=TRUE)

    v <- st_read("/public4/home/a0s000325/新行政边界shp/中国_省.shp")
    rast2 <- mask(crop(rast1, v), v)
    writeRaster(raster(rast2), paste0("/public4/home/a0s000325/China/",year,"/",croptypes_list[j],".tif"),format="GTiff", overwrite=TRUE)
  }

}

num_cores <- detectCores() 
#cl <- makeCluster(num_cores)
cl <- makeCluster(20)
clusterEvalQ(cl, 
             {
               
               
               library(terra)
               library(raster)
               library(sf)
               
             })
clusterExport(cl=cl, varlist=c())

# year <- 1961:2017
year <- 1961:2024

parLapply(cl,year,Fun_all)
stopCluster(cl)

