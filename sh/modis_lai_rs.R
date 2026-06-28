library(terra)
library(sf)
library(stlplus)   # 鲁棒STL分解（替代Python的robust_stl）
library(parallel)
library(dplyr)

list <- list.files("/public4/home/a0s000325/MODIS_LAI_MON/")
r_LAI <- rast(paste0("/public4/home/a0s000325/MODIS_LAI_MON/",list))

# g <- st_read("F:/majiageng/新行政边界shp/中国_县.shp")
# g1 <- g[which(substr(g$name,1,2) == "围场"),]
# g2 <- g[which(substr(g$name,1,2) == "禄丰"),]

# target_date <- seq(as.Date("1980-01-01"), as.Date("2020-12-1"), by = "month") %>% format(., "%Y%m")
# 
# r_LAI <- rast(paste0("F:/majiageng/Stability/GPP_monthly_mean/",target_date,".tif"))
# r_LAI <- mask(crop(r_LAI,g),g)
# start_time <- Sys.time()
# system.time({
#   r_STL <- app(
#     x = r_LAI,
#     fun = stl_extract_resid,cores=80
#   )
# })
# end_time <- Sys.time()
# plot(r_STL[[1]])
# r3 <- rast("F:/majiageng/Stability/GPP_Stability/GPP_monthly_mean_STL/Gpp_198001.tif")
# r3 <- mask(crop(r3,g),g)
# r3[r3 < -100] <- NA
# plot(r3)
# ===================== 1. 定义STL残差提取函数（优化版） =====================
# stl_extract_resid <- function(x, period = 12) {
#   # 仅对非全NA且有效数据≥12个的向量做STL分解
#   valid_x <- na.omit(x)
#   if (length(valid_x) < 12) {
#     return(rep(NA, length(x)))
#   }
#   
#   # 构造时间序列并做鲁棒STL分解
#   tryCatch({
#     ts_x <- ts(as.numeric(x), frequency = period)
#     stl_result <- stlplus::stlplus(ts_x, s.window = "periodic", robust = TRUE)
#     resid <- stl_result$data$remainder
#     # 确保返回长度与输入一致（避免stlplus偶发的长度偏差）
#     if (length(resid) != length(x)) {
#       resid <- rep(NA, length(x))
#     }
#     return(resid)
#   }, error = function(e) {
#     # 捕获分解错误，返回NA向量
#     return(rep(NA, length(x)))
#   })
# }


stl_extract_resid <- function(x, period = 12, smooth_length = 7) {
  # 加载依赖包（需先安装：install.packages("stlplus")）
  if (!requireNamespace("stlplus", quietly = TRUE)) {
    stop("请先安装stlplus包：install.packages('stlplus')")
  }
  
  # 仅对非全NA且有效数据≥周期长度的向量做STL分解（对齐Python的最小数据要求）
  valid_x <- na.omit(x)
  if (length(valid_x) < period) {
    return(rep(NA, length(x)))
  }
  
  # 1. 复刻Python中的nt_calc函数（计算趋势窗口长度）
  nt_calc <- function(f, ns) {
    nt <- (1.5 * f) / (1 - 1.5 * (1/ns)) + 1
    nt_int <- as.integer(ceiling(nt)) # 向上取整（对齐Python的整数处理）
    if (nt_int %% 2 == 1) {
      return(nt_int)
    } else {
      return(nt_int + 1)
    }
  }
  
  # 2. 复刻Python中的nl_calc函数（计算低通滤波窗口长度）
  nl_calc <- function(f) {
    nl_int <- as.integer(f)
    if (nl_int %% 2 == 1) {
      return(nl_int)
    } else {
      return(nl_int + 1)
    }
  }
  
  # 计算各窗口长度（完全对齐Python）
  ns <- smooth_length       # 季节窗口 = smooth_length（对应Python的seasonal）
  nt <- nt_calc(period, ns) # 趋势窗口（对应Python的trend）
  nl <- nl_calc(period)     # 低通窗口（对应Python的low_pass）
  
  # 3. 执行STL分解（严格对齐Python的所有参数）
  tryCatch({
    # 构造时间序列
    ts_x <- ts(as.numeric(x), frequency = period)
    
    # stlplus::stlplus参数完全对齐Python statsmodels.STL
    stl_result <- stlplus::stlplus(
      x = ts_x,
      s.window = ns,        # 季节窗口 = smooth_length（核心对齐）
      t.window = nt,        # 趋势窗口（计算值）
      l.window = nl,        # 低通窗口（计算值）
      s.degree = 1,         # 季节项多项式阶数（对应Python seasonal_deg=1）
      t.degree = 1,         # 趋势项多项式阶数（对应Python trend_deg=1）
      l.degree = 1,         # 低通滤波多项式阶数（对应Python low_pass_deg=1）
      s.jump = 1,           # 季节步长（对应Python seasonal_jump=1）
      t.jump = 1,           # 趋势步长（对应Python trend_jump=1）
      l.jump = 1,           # 低通步长（对应Python low_pass_jump=1）
      robust = TRUE,        # 开启鲁棒拟合（对应Python robust=True）
      inner = 1,            # 内部迭代次数（对应Python ni=1）
      outer = 3             # 鲁棒迭代次数（对应Python no=3）
    )
    
    # 提取残差（确保长度与输入一致）
    resid <- stl_result$data$remainder
    if (length(resid) != length(x)) {
      resid <- rep(NA, length(x))
    }
    return(resid)
    
  }, error = function(e) {
    message("STL分解出错: ", e$message)
    return(rep(NA, length(x)))
  })
}


# ===================== 2. 定义按5度经度分割并计算的主函数 =====================
process_lai_by_lon <- function(lai_stack, output_dir) {
  # 创建输出目录（不存在则新建）
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  # 获取栅格的经度范围（中国经度范围约73°E - 135°E）
  lai_extent <- ext(lai_stack)
  lon_min <- floor(lai_extent[1] / 5) * 5  # 向上取整到5度倍数
  lon_max <- ceiling(lai_extent[2] / 5) * 5    # 向下取整到5度倍数
  lon_breaks <- seq(lon_min, lon_max, by = 5)  # 生成5度间隔的经度断点
  
  # 遍历每个5度经度区间
  for (i in 1:(length(lon_breaks)-1)) {
    lon_start <- lon_breaks[i]
    lon_end <- lon_breaks[i+1]
    cat("正在处理经度区间：", lon_start, "°E -", lon_end, "°E\n")
    
    # 裁剪当前经度区间的栅格
    clip_extent <- ext(lon_start, lon_end, lai_extent[3], lai_extent[4])
    lai_clip <- crop(lai_stack, clip_extent)
    
    
    
    # 逐行（像元）应用STL残差函数
    start_time <- Sys.time()
    system.time({
      r_STL <- app(
        x = lai_clip,
        fun = stl_extract_resid,cores=62
      )
    })
    end_time <- Sys.time()
    cat("计算耗时：", round(difftime(end_time, start_time, units = "min"), 2), "分钟\n")
    
    
    
    # ===================== 4. 保存当前经度区间的结果 =====================
    output_filename <- paste0("LAI_STL_resid_lon_", lon_start, "_", lon_end, ".tif")
    output_path <- file.path(output_dir, output_filename)
    writeRaster(r_STL, output_path, overwrite = TRUE)
    cat("结果已保存至：", output_path, "\n\n")
    
    # 释放内存（避免大文件累积）
    rm(lai_clip, r_STL)
    gc()
  }
  
  cat("所有经度区间处理完成！结果保存至：", output_dir, "\n")
  
}

# ===================== 5. 运行主函数 =====================
output_directory <- "/public4/home/a0s000325/MODIS_LAI_MON_STL/"

# 执行计算（记录总耗时）
system.time({
  process_lai_by_lon(r_LAI, output_directory)
})

# list <- list.files("F:/Data_Summary/LAI/MODIS_LAI_MON_STL/")
# 
# r <- rast("F:/Data_Summary/LAI/MODIS_LAI_MON_STL/LAI_STL_resid_lon_100_105.tif")[[1]]
# 
# for(l in list[-1]){
#   r1 <- rast(paste0("F:/Data_Summary/LAI/MODIS_LAI_MON_STL/",l))[[1]]
#   r <- merge(r,r1)
#   gc()
# }
# plot(r)
# 
# plot(r_LAI[[1]])
# plot(r_STL[[1]])
# stl_extract_resid <- function(x, period = 12) {
#   # 仅对非全NA的向量做STL
#   if (length(na.omit(x)) < 12) {  # 至少需要1年数据才能分解季节
#     return(rep(NA, length(x)))
#   }
#   
#   # 构造时间序列对象（stlplus要求）
#   ts_x <- ts(as.numeric(x), frequency = period)
#   # 鲁棒STL分解（robust=TRUE对应Python的robust_stl）
#   stl_result <- stlplus::stlplus(ts_x, s.window = "periodic", t.window = 5, robust = TRUE)
#   # 提取残差
#   resid <- stl_result$data$remainder
#   return(resid)
# }
# system.time({
#   r_STL <- app(
#     x = r_LAI,
#     fun = stl_extract_resid,cores=80
#   )
# })

fun_linear=function(x){
  if(length(na.omit(x))<length(x)){
    return(rep(NA,length(x)-59))#删除数据不连续含有NA的像元
  }
  
  rp <- sapply(1:(length(x)-59),
               FUN = function(i){
                 var_1 <- x[i:(i+58)]
                 var_2 <- x[(i+1):(i+59)]
                 var_corr <- cor.test(var_1, var_2, method="pearson")
                 return(var_corr$estimate)
               })
  
  return(as.vector(rp))
}

dir.create("/public4/home/a0s000325/MODIS_LAI_MON_AC1/")
list <- list.files("/public4/home/a0s000325/MODIS_LAI_MON_STL/")
for(l in list){
  r_STL <- rast(paste0("/public4/home/a0s000325/MODIS_LAI_MON_STL/",l))
  system.time({
    r_AC1 <- app(
      x = r_STL,
      fun = fun_linear,cores=62
    )
  })
  
  writeRaster(r_AC1, paste0("/public4/home/a0s000325/MODIS_LAI_MON_AC1/",l), overwrite = TRUE)
  rm(r_AC1);gc()
}

# 
# list <- list.files("F:/Data_Summary/LAI/MODIS_LAI_MON_AC1/")
# 
# r <- rast("F:/Data_Summary/LAI/MODIS_LAI_MON_AC1/LAI_STL_resid_lon_100_105.tif")[[217]]
# 
# for(l in list[-1]){
#   r1 <- rast(paste0("F:/Data_Summary/LAI/MODIS_LAI_MON_AC1/",l))[[217]]
#   r <- merge(r,r1)
#   gc()
# }
# r[r<0] <- NA
# plot(r)
# 
# r1 <- rast("F:/majiageng/Stability/GIMMS_LAI_1982_2020/GIMMS_LAI_Resilience_month/200512.tif")
# r1 <- mask(crop(r1,g),g)
# r1[r1<0]<-NA
# plot(r1)
# 
# r1 <- rast("F:/Data_Summary/LAI/MODIS_LAI_MON/LAI_2001_01.tif")
# r1 <- mask(crop(r1,g),g)
# plot(r1,range=c(0,6))
# 
# 
# r1 <- rast("F:/Data_Summary/LAI/GIMMS_LAI_4g/GIMMS_LAI4g_V1.2_20010101.tif")[[1]]
# r1 <- mask(crop(r1,g),g)
# r1[r1>10000] <- NA
# plot(r1)
# 
# 
# list <- list.files("F:/Data_Summary/MODIS_GPP_MON/")[-242:-243]
# r_LAI <- rast(paste0("F:/Data_Summary/MODIS_GPP_MON/",list))
# output_directory <- "F:/Data_Summary/MODIS_GPP_MON_STL/"
# gc()
# # 执行计算（记录总耗时）
# system.time({
#   process_lai_by_lon(r_LAI, output_directory)
# })
# 
# fun_linear=function(x){
#   if(length(na.omit(x))<length(x)){
#     return(rep(NA,length(x)-59))#删除数据不连续含有NA的像元
#   }
#   
#   rp <- sapply(1:(length(x)-59),
#                FUN = function(i){
#                  var_1 <- x[i:(i+58)]
#                  var_2 <- x[(i+1):(i+59)]
#                  var_corr <- cor.test(var_1, var_2, method="pearson")
#                  return(var_corr$estimate)
#                })
#   
#   return(as.vector(rp))
# }
# 
# dir.create("F:/Data_Summary/MODIS_GPP_MON_AC1/")
# list <- list.files("F:/Data_Summary/MODIS_GPP_MON_STL/")
# for(l in list){
#   r_STL <- rast(paste0("F:/Data_Summary/MODIS_GPP_MON_STL/",l))
#   system.time({
#     r_AC1 <- app(
#       x = r_STL,
#       fun = fun_linear,cores=80
#     )
#   })
#   
#   writeRaster(r_AC1, paste0("F:/Data_Summary/MODIS_GPP_MON_AC1/",l), overwrite = TRUE)
#   rm(r_AC1);gc()
# }
# 
# fun <- function(i){
#   target_date <- seq(as.Date("2004-12-01"), as.Date("2024-12-1"), by = "month") %>% format(., "%Y%m")
#   
#   list <- list.files("F:/Data_Summary/MODIS_GPP_MON_AC1/")
#   r <- rast(paste0("F:/Data_Summary/MODIS_GPP_MON_AC1/",list[1]))[[i]]
#   for(l in list[-1]){
#     r1 <- rast(paste0("F:/Data_Summary/MODIS_GPP_MON_AC1/",l))[[i]]
#     r <- merge(r,r1)
#     rm(r1);gc()
#   }
#   writeRaster(r, paste0("F:/majiageng/modis_stability/modis_GPP_resilience/",target_date[i],".tif"))
#   rm(r);gc()
# }
# num_cores <- detectCores() 
# #cl <- makeCluster(num_cores)
# cl <- makeCluster(3)
# clusterEvalQ(cl, 
#              {
#                
#                
#                library(sf)
#                library(terra)
#                
#              })
# clusterExport(cl=cl, varlist=c())
# 
# year <- 1:241
# 
# parLapply(cl,year,fun)
# stopCluster(cl)

dir.create("/public4/home/a0s000325/modis_LAI_resilience/")
fun <- function(i){
  target_date <- seq(as.Date("2005-01-01"), as.Date("2024-12-1"), by = "month") %>% format(., "%Y%m")
  
  list <- list.files("/public4/home/a0s000325/MODIS_LAI_MON_AC1/")
  r <- rast(paste0("/public4/home/a0s000325/MODIS_LAI_MON_AC1/",list[1]))[[i]]
  for(l in list[-1]){
    r1 <- rast(paste0("/public4/home/a0s000325/MODIS_LAI_MON_AC1/",l))[[i]]
    r <- merge(r,r1)
    rm(r1);gc()
  }
  writeRaster(r, paste0("/public4/home/a0s000325/modis_LAI_resilience/",target_date[i],".tif"))
  rm(r);gc()
}
num_cores <- detectCores() 
#cl <- makeCluster(num_cores)
cl <- makeCluster(5)
clusterEvalQ(cl, 
             {
               
               
               library(sf)
               library(terra)
               
             })
clusterExport(cl=cl, varlist=c())

year <- 1:250

parLapply(cl,year,fun)
stopCluster(cl)




