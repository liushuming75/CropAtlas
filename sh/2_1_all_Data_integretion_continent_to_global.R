library(terra)
library(raster)
library(parallel)



dir.create (paste0("/public4/home/a0s000325/t/all"))


Fun_all <- function(year){
  dir.create (paste0("/public4/home/a0s000325/t/all/",year))
  area <- list("Americas","Oceania","Europe","Asia","Africa")

  croptypes_list <- list('barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton')
  for(j in 1:18){
    file2 <- paste0("/public4/home/a0s000325/t/",year,area,"/3/fraction_final_0.1_",croptypes_list[j],".tif")
    file22 <- file2[file.exists(file2)]
    if(length(file22)>0){
      rast1 <- raster(file22[1])
      if(length(file22)>1){
        for(i in 2:length(file22)){
          rast2 <- raster(file22[i])
          rast1 <- merge(rast1,rast2)
        }}
      
      raster_pre<-raster(nrows=1800, ncols=3600, xmn=-180, xmx=180, ymn=-90,ymx=90)
      rast1 <- resample(rast1,raster_pre)
      writeRaster(rast1, paste0("/public4/home/a0s000325/t/all/",year,"/",croptypes_list[j],".tif"),format="GTiff", overwrite=TRUE)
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
year <- 1961:2024

parLapply(cl,year,Fun_all)
stopCluster(cl)

