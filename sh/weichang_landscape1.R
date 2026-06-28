# 加载包
library(terra)          # 用于读写和处理栅格数据
library(landscapemetrics) # 用于计算景观格局指数
library(doParallel)     # 为foreach提供并行后端
library(foreach)        # 实现并行循环
library(sf)
library(parallel)
# ============================================
# 步骤1: 数据读取与参数设置
# ============================================
# 读取您的30米CLCD土地利用分类栅格
files <- list.files("/public4/home/a0s000325/CLCD/", full.names = F)

# 读取研究区的shp文件
weichang <- st_read("/public4/home/a0s000325/SHP/weichang.shp")

# 制作禄丰1km栅格
# 读取一个标准1km的栅格
r_1km <- rast("/public4/home/a0s000325/ensemble_LA_China.tif")
r_1km <- mask(crop(r_1km, weichang), weichang)

r_1km_id <- init(r_1km, fun = "cell")  # 给每个1km像元分配唯一ID
names(r_1km_id) <- "grid_id"
#r_1km_id <- mask(r_1km_id, lufeng)
plot(r_1km_id)
# 为30m进行编号
clcd_30m <- rast(paste0("/public4/home/a0s000325/CLCD/", files[1]))
r30_grid_id <- resample(r_1km_id, clcd_30m, method = "near")


# 提取所有非NA的网格ID（避免空计算）
grid_ids <- unique(values(r30_grid_id))
grid_ids <- grid_ids[!is.na(grid_ids)]


calc_single_grid <- function(gid, r30_wrapped, r30_grid_id_wrapped) {
  clcd_30m <- unwrap(r30_wrapped)
  r30_grid_id <- unwrap(r30_grid_id_wrapped)
  mask <- r30_grid_id == gid
  r_sub <- mask(crop(clcd_30m, mask),mask, maskvalues = FALSE)
  
  # 存在零的邻域最终结果为NA
  valid_cells <- global(!is.na(r_sub), "sum", na.rm=TRUE)[1,1]
  if(valid_cells == 0){
    data.frame(grid_id = gid, ed = NA)
  }else{
    # ① 香农多样性 + 均匀度（无单位，WGS84直接算）
    lsm <- calculate_lsm(
      landscape = r_sub,
      level = "landscape",
      metric = c("ed"),
      directions = 8
    )
    
    # # ② 斑块数量 = 你的PD（1km网格专用，完全等价）
    # patch_raster <- patches(r_sub, directions = 8)  # 识别斑块
    # patch_values <- values(patch_raster)          # 提取所有斑块编号
    # patch_values <- patch_values[!is.na(patch_values)]  # 剔除空值
    # patch_num <- length(unique(patch_values)) 
    
    # 5. 输出结果
    data.frame(
      grid_id = gid,
      ed = lsm$value[lsm$metric == "ed"][1]
    )
  }
  
  
}


r30_grid_id_wrapped <- wrap(r30_grid_id)


dir.create("/public4/home/a0s000325/ed")


for(file in files[16:31]){
  clcd_30m <- rast(paste0("/public4/home/a0s000325/CLCD/", file))
  r30_wrapped <- wrap(clcd_30m)
  # 4.3 开启集群并计算 64个核
  cl <- makeCluster(62)
  # 【关键】将必要的包和变量传递给每个核心
  clusterEvalQ(cl, {
    library(terra)
    library(landscapemetrics)
  })
  clusterExport(cl, c("r30_wrapped", "r30_grid_id_wrapped"))
  
  # 运行并行计算（parLapply代替foreach）
  cat("开始并行计算...\n")
  results_list <- parLapply(cl, grid_ids, calc_single_grid, 
                            r30_wrapped = r30_wrapped, 
                            r30_grid_id_wrapped = r30_grid_id_wrapped)
  stopCluster(cl)
  
  # 4.4 合并结果
  results <- do.call(rbind, results_list)
  
  r1 <- r_1km_id
  values(r1) <- results$ed
  writeRaster(r1, paste0("/public4/home/a0s000325/ed/weichang_",file))
  
  rm(results); rm(r1);gc()
  print(file)
}


