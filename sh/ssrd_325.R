library(terra)
library(parallel)
library(dplyr)

dir.create("/public4/home/a0s000325/ssrd")
fun <- function(year){
  r <- rast("/public4/home/a0s000325/rivernet/ssrd.nc")[[year]]
  target_date <- seq(as.Date("1950-01-01"), as.Date("2022-12-01"), by = "month") %>% format(., "%Y%m")

  r <- rotate(r)
  writeRaster(r, paste0("/public4/home/a0s000325/ssrd/", target_date[[year]], ".tif"))
}

cl <- makeCluster(30)
clusterEvalQ(cl, 
             {
               library(terra)
               library(parallel)
               library(dplyr)
               
             })
clusterExport(cl=cl, c())
parLapply(cl, 1:876, fun)
stopCluster(cl)