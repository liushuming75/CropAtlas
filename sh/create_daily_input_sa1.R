list <- c("9410000001_input.feather","9410000002_input.feather","9410000003_input.feather",
  "9410000004_input.feather","9410000005_input.feather", "9410000006_input.feather",
  "9410000007_input.feather","9410000008_input.feather","9410000009_input.feather")
d <- c()
for(l in list){
  d1 <- arrow::read_feather(paste0("/public4/home/a0s000325/data_all_MODIS_sa/",l))
  gc()
  d <- rbind(d,d1)
  print(l)
  rm(d1)
  gc()
}
arrow::write_feather(d, paste0("/public4/home/a0s000325/data_all_MODIS_sa/6040280410.feather"))