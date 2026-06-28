library(terra)
library(parallel)




dir.create("/public4/home/a0s000325/MODIS_LOS_250m/")
fun <- function(y){
  r <- rast("/public4/home/a0s000325/MODIS_LOS/2013.tif")
  
  r1 <- rast(paste0("/public4/home/a0s000325/MODIS_LOS/MODIS_Pheno_SOS_EOS_LOS_",y,".tif"))
  r1 <- resample(r1[[3]], r)
  
  writeRaster(r1, paste0("/public4/home/a0s000325/MODIS_LOS_250m/",y,".tif"))
  print(y)
}
cl <- makeCluster(5)
clusterEvalQ(cl,
             {
               
               
               library(terra)
               
               
             })
clusterExport(cl=cl, varlist=c())
parLapply(cl,2001:2020,fun)
stopCluster(cl)
