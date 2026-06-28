# 加载包（全程基于terra栅格对象运算）
library(terra)    # 栅格原生运算核心包
library(FD)       # 功能多样性计算
library(parallel) # 检测核心数
library(sf)
# 1000m滑动计算功能性状多样性

dir.create("/public4/home/a0s000325/traits_1000m")
yr <- 2001:2020
traits_modis <- c("LCC_yearly","MODIS_LAI","MODIS_LOS","NDWI","short_vegetation_height")
traits_essd <- c("WD","SLA","LPC","LNC","LDMC")

df_all <- c()
# 1、归一化
dir.create("/public4/home/a0s000325/traits_1000m/norm/")
# r_trait <- rast(paste0("F:/majiageng/traits_rs/", trait, "_1000m/", yr,".tif"))
for(trait in traits_modis){
  r_trait <- rast(paste0("/public4/home/a0s000325/", trait, "_1000m/", yr,".tif"))
  max <- max(values(r_trait),na.rm = T)
  min <- min(values(r_trait),na.rm = T)
  r_trait <- (r_trait - min) / (max - min)
  
  dir.create(paste0("/public4/home/a0s000325/traits_1000m/norm/",trait))
  for(i in 1:20){
    writeRaster(r_trait[[i]], paste0("/public4/home/a0s000325/traits_1000m/norm/",trait,"/",yr[i],".tif"))
  }
  df <- as.vector(values(r_trait[[20]]))
  df_all <- cbind(df_all, df)
  
  rm(r_trait);rm(df);gc()
}

#r_trait <- rast(paste0("F:/Data_Summary/中国陆地生态系统主要植物功能特征的空间分布图/ensemble_", traits_essd[1], "_China.tif"))


# for(trait in traits_essd){
#   r_trait <- rast(paste0("/public4/home/a0s000325/ensemble_", trait, "_China.tif"))
#   max <- max(values(r_trait),na.rm = T)
#   min <- min(values(r_trait),na.rm = T)
#   r_trait <- (r_trait - min) / (max - min)
  
  
#   writeRaster(r_trait, paste0("/public4/home/a0s000325/traits_1000m/norm/",trait,".tif"))
#   #r_trait <- rep(r_trait, 20)
  
#   df <- as.vector(values(r_trait))
#   df_all <- cbind(df_all, df)
#   rm(r_trait);gc()
# }

# colnames(df_all) <- c(traits_modis, traits_essd)
colnames(df_all) <- c(traits_modis)
df_all <- na.omit(df_all)

# 2、PCA
pca_result <- prcomp(df_all, center = F, scale. = F)
saveRDS(pca_result, 
        file = "/public4/home/a0s000325/traits_1000m/norm/pca_model.rds")

rm(df_all); gc(); gc()

# 滑动窗口矩阵
shift_xy <- matrix(c(-1,1,  0,1,  1,1,
                     -1,0,  0,0,  1,0,
                     -1,-1, 0,-1, 1,-1), 
                   ncol = 2, byrow = TRUE,
                   dimnames = list(paste0("pos",1:9), c("dx","dy")))

# 计算功能性状多样性
calc_func_div_pca <- function(window_vals) {
  # 校验输入长度（确保是3×3窗口×6层性状×2个PCA维度 = 108个值）
  # 增加更宽松的校验，避免因微小差异导致全部返回NA
  # if (length(window_vals) != 27) {
  #   warning(paste("输入长度异常：", length(window_vals), "，预期108"))
  #   return(c(FRic=NA_real_, FEve=NA_real_, FDiv=NA_real_, RaoQ=NA_real_))
  # }
  
  # 将输入转换为数值型（关键修复：确保输入是数值而非列表/字符）
  window_vals <- as.numeric(window_vals)
  
  # 窗口内临时重塑为 (6*9)行 × 2列 的矩阵
  window_mat <- matrix(window_vals, nrow = 9, ncol = 3)
  rownames(window_mat) <- 1:nrow(window_mat)
  
  # 步骤1：移除窗口内全NA的栅格单元（边缘窗口会有NA）
  # 修复：正确判断每行是否有NA
  window_mat <- window_mat[!apply(is.na(window_mat), 1, all), , drop=FALSE]
  
  # 步骤2：样本数不足时返回NA（增加更合理的阈值）
  if (nrow(window_mat) < 4) {
    return(c(FRic=NA_real_, FEve=NA_real_, FDiv=NA_real_, RaoQ=NA_real_))
  }
  
  # 步骤3：性状标准化（显式标准化，避免后续计算出错）
  # trait_std <- try(decostand(window_mat, method = "standardize"), silent = TRUE)
  # if (inherits(trait_std, "try-error")) {
  #   return(c(FRic=NA_real_, FEve=NA_real_, FDiv=NA_real_, RaoQ=NA_real_))
  # }
  
  # 步骤4：栅格运算友好的FD计算（捕获报错，避免中断）
  fd_res <- try(
    FD::dbFD(
      x = window_mat,  # 使用标准化后的数据
      calc.FRic = TRUE,  # 功能丰富度
      calc.FDiv = TRUE,  
      messages = FALSE,
      stand.x = FALSE
    ),
    silent = TRUE
  )
  
  # 步骤5：异常处理（栅格运算中容错）
  if (inherits(fd_res, "try-error") || is.null(fd_res)) {
    return(c(FRic=NA_real_, FEve=NA_real_, FDiv=NA_real_, RaoQ=NA_real_))
  }
  
  # 步骤6：安全提取数值（处理可能的NULL/NA情况）
  FRic_val <- ifelse(is.null(fd_res$FRic) || is.na(fd_res$FRic), NA_real_, as.numeric(fd_res$FRic))
  FEve_val <- ifelse(is.null(fd_res$FEve) || is.na(fd_res$FEve), NA_real_, as.numeric(fd_res$FEve))
  FDiv_val <- ifelse(is.null(fd_res$FDiv) || is.na(fd_res$FDiv), NA_real_, as.numeric(fd_res$FDiv))
  RaoQ_val <- ifelse(is.null(fd_res$RaoQ) || is.na(fd_res$RaoQ), NA_real_, as.numeric(fd_res$RaoQ))
  
  # 返回纯数值向量（确保是double类型，适配栅格运算）
  return(c(FRic = FRic_val, FEve = FEve_val, FDiv = FDiv_val, RaoQ = RaoQ_val))
}

dir.create("/public4/home/a0s000325/traits_1000m/FD/")
for(y in 2020){
  files_modis <- paste0("/public4/home/a0s000325/traits_1000m/norm/",traits_modis,"/",y,".tif")
  files_essd <- paste0("/public4/home/a0s000325/traits_1000m/norm/",traits_essd,".tif")
  #files <- c(files_modis, files_essd)
  files <- files_modis

  r <- rast(files)
  # names(r) <- c(traits_modis, traits_essd)
  names(r) <- traits_modis
  r_pca <- predict(r, pca_result, index = 1:3)  
  
  # 滑动窗口
  r_pca_moving <- rast() # 初始化54层栅格
  for (i in 1:3) {
    single_trait <- r_pca[[i]] # 提取第i个功能性状（单层栅格）
    trait_shift <- rast()  # 初始化该性状的9层平移栅格
    for (j in 1:9) {
      # 对该性状进行平移，得到3×3窗口的一个位置栅格
      s <- shift(single_trait, dx = shift_xy[j,1]*xres(r), dy = shift_xy[j,2]*yres(r))
      s <- crop(s, single_trait, extend=T)
      trait_shift <- c(trait_shift, s)
    }
    names(trait_shift) <- paste0(names(single_trait), "_pos", 1:9)
    r_pca_moving <- c(r_pca_moving, trait_shift) # 拼接所有层 → 54层
    gc()
    print(i)
  }
  
  # 计算功能性状多样性
  system.time({
    fd_final_raster1 <- app(
      x = r_pca_moving,
      fun = calc_func_div_pca,cores=62
    )
  })
  
  writeRaster(fd_final_raster1, paste0("/public4/home/a0s000325/traits_1000m/FD/",y,".tif"))
  rm(fd_final_raster1);gc()
}

