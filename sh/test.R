library(arrow)

for(basin_id in c("hh_major_rivers","sj_major_rivers","jjj_major_rivers")){
 data <- c()
  for(i in 1982:2024){
    df <- arrow::read_feather(paste0("/public4/home/a0s000325/yujunru/CHINA_PREDATA/", basin_id,"/",i, "_input.feather"))
    data <- rbind(data, df)
    rm(df);gc()
    #file.remove(paste0("F:/majiageng/globalriverdata/CHINA_PREDATA/", basin_id,"/",i, "_input.feather"))
  }
  arrow::write_parquet(data, paste0("/public4/home/a0s000325/yujunru/CHINA_PREDATA/", basin_id,"_input.parquet"))
  rm(data)
  gc()
} 