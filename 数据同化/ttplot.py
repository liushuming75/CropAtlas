#!/usr/bin/python
# -*- coding: utf-8 -*-
import math,sys, os
from configure import *
import numpy as np
import pandas as pd 
import xarray as xr
import matplotlib.pyplot as plt
import matplotlib.ticker as mticker
from cartopy import crs as ccrs
import cartopy.feature as cfeat
from cartopy.io.shapereader import Reader
from cartopy.mpl.gridliner import LONGITUDE_FORMATTER, LATITUDE_FORMATTER
import netCDF4 as nc
import math,sys
import multiprocessing
from osgeo import gdal, gdalconst
from matplotlib.colors import LinearSegmentedColormap
mcore = 5 


e = str(0.3)
print("ploting...e=",e)

croptype_list = ['barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton']
#colors = ['lightgrey','#024CEB', '#02BBA9', '#65FF00', '#FEFF00', '#FF8800', '#D40608']
#colors = ['#F0F0F0','#024CEB', '#02BBA9', '#65FF00', '#FEFF00', '#FF8800', '#D40608']
croptype_list = ['rye']
croptype_list = ['rice']
croptype_list = ['maize']
croptype_list = ['barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton']
croptype_list = ['cotton']

def plot0(yr,iyr,croptype):
  lons0 = np.arange(-179.95,180.00,0.1); lats0 = np.arange(89.95,-90.00,-0.1)
  nLon = len(lons0); nLat = len(lats0)

  yr = str(yr)
  label1 =yr+'_CropAtlas_crop_area_pre_assimilation'
  label2 =yr+'_Observed_crop_area'
  label3 =yr+'_assimilation_'+croptype
  label4 =yr+'_assimilation-CropAtlas'
  label5 =yr+'_assimilation-observesed'
  infile1 = '/home/liudi/majiageng/all_new/'+yr+'/'+croptype+'.tif'
  infile2 = './croparea_obs_mask_'+croptype+'_ma.npy' 
  infile3 = './temp_ma/cropfrac_'+croptype+'_'+yr+'.tif' 
  savefile = './tmp/'+label1+'_'+croptype+'.png'

  dataset0 = gdal.Open(infile1)
  Proj0 = dataset0.GetProjection()
  band_count0 = dataset0.RasterCount  # 波段数
  cols0 = dataset0.RasterXSize  # 列数
  rows0 = dataset0.RasterYSize  # 行数
  transform = dataset0.GetGeoTransform()
  crop_land0 = dataset0.GetRasterBand(1).ReadAsArray() 
  crop_land0 = np.array(crop_land0) * 100. 
  x_indices, y_indices = np.meshgrid(np.arange(cols0), np.arange(rows0))
  lons0 = transform[0] + x_indices * transform[1] + y_indices * transform[2]
  lats0 = transform[3] + x_indices * transform[4] + y_indices * transform[5]
  crop_land0[crop_land0 < -1000.] = 0. 
  crop_land1 = crop_land0.copy()
  vmax = np.nanmax(crop_land0)
  vmin = np.nanmin(crop_land0)
  vmax = np.max(crop_land0)
  vmin = np.min(crop_land0)

  vmin = 0.  ; vmax = 100. 
  vmin2 = -30.  ; vmax2 = 30. 
  lw = 0.8; front=15

  proj = ccrs.PlateCarree() #创建投
  fig = plt.figure(figsize=(16,16),dpi=300) #创建页面
  grid = plt.GridSpec(4,2, wspace=0.08, hspace=0.12)
  ax1 = fig.add_subplot(grid[2,0],projection=proj)
  ax1.set_title(label1,fontsize=front)
  gl = ax1.gridlines(crs=ccrs.PlateCarree(), draw_labels=True,linewidth=lw, color='k', alpha=0.5, linestyle='--')
  gl.top_labels = False #关闭右侧标签
  gl.right_labels = False #关闭右侧标签
  gl.xformatter = LONGITUDE_FORMATTER #x轴设为经度格式
  gl.yformatter = LATITUDE_FORMATTER #y轴设为纬度格式
  # 设置colorbar
  levels = np.arange(vmin,vmax,vmax/10)
  mm = [70,140,0,60]
  ax1.set_extent(mm)
  colors = ['#D0D0D0','#024CEB', '#02BBA9', '#65FF00', '#FEFF00', '#FF8800', '#D40608']
  cmap1 = LinearSegmentedColormap.from_list('mymap', colors)
  im = ax1.pcolormesh(lons0, lats0,crop_land1,vmin=vmin, vmax=vmax,cmap=cmap1,transform=ccrs.PlateCarree())
  ax1.add_feature(cfeat.BORDERS.with_scale('50m'), linewidth=0.5, zorder=10)
  ax1.add_feature(cfeat.COASTLINE.with_scale('50m'), linewidth=0.6, zorder=10)

  
  tmpccfile = gdal.Open(infile3,gdal.GA_ReadOnly)
  crop_land3 = tmpccfile.GetRasterBand(1).ReadAsArray()
  tmpccfile = None
  crop_land3[crop_land0>100.] = 100. 
  print(np.max(crop_land3))
  ax3 = fig.add_subplot(grid[0:2,0:2],projection=proj)
  ax3.set_title(label3,fontsize=front)
  gl = ax3.gridlines(crs=ccrs.PlateCarree(), draw_labels=True,linewidth=lw, color='k', alpha=0.5, linestyle='--')
  gl.top_labels = False #关闭右侧标签
  gl.right_labels = False #关闭右侧标签
  gl.xformatter = LONGITUDE_FORMATTER #x轴设为经度格式
  gl.yformatter = LATITUDE_FORMATTER #y轴设为纬度格式
  # 设置colorbar
  levels = np.arange(vmin,vmax,vmax/10)
  ax3.set_extent(mm)
  im = ax3.pcolormesh(lons0,lats0,crop_land3,vmin=vmin, vmax=vmax,cmap=cmap1,transform=ccrs.PlateCarree())
  ax3.add_feature(cfeat.BORDERS.with_scale('50m'), linewidth=0.5, zorder=10)
  ax3.add_feature(cfeat.COASTLINE.with_scale('50m'), linewidth=0.6, zorder=10)

  crop_land2 = np.load('./croparea_obs_'+croptype+'_ma.npy')[364:862,2535:3151,int(yr)-1961]
  ax2 = fig.add_subplot(grid[2,1],projection=proj)
  ax2.set_title(label2,fontsize=front)
  gl = ax2.gridlines(crs=ccrs.PlateCarree(), draw_labels=True,linewidth=lw, color='k', alpha=0.5, linestyle='--')
  gl.top_labels = False #关闭右侧标签
  gl.right_labels = False #关闭右侧标签
  gl.xformatter = LONGITUDE_FORMATTER #x轴设为经度格式
  gl.yformatter = LATITUDE_FORMATTER #y轴设为纬度格式
  # 设置colorbar
  ax2.set_extent(mm)
  im = ax2.pcolormesh(lons0, lats0,crop_land2,vmin=vmin, vmax=vmax,cmap=cmap1,transform=ccrs.PlateCarree())
  ax2.add_feature(cfeat.BORDERS.with_scale('50m'), linewidth=0.5, zorder=10)
  ax2.add_feature(cfeat.COASTLINE.with_scale('50m'), linewidth=0.6, zorder=10)

  ax4 = fig.add_subplot(grid[3,0],projection=proj)
  ax4.set_title(label4,fontsize=front)
  gl = ax4.gridlines(crs=ccrs.PlateCarree(), draw_labels=True,linewidth=lw, color='k', alpha=0.5, linestyle='--')
  gl.top_labels = False #关闭右侧标签
  gl.right_labels = False #关闭右侧标签
  gl.xformatter = LONGITUDE_FORMATTER #x轴设为经度格式
  gl.yformatter = LATITUDE_FORMATTER #y轴设为纬度格式
  # 设置colorbar
  ax4.set_extent(mm)
  diff = crop_land3 - crop_land1 
 #diff [np.where((diff>-1) & (diff<=1))] = 0.
  im2 = ax4.pcolormesh(lons0, lats0,diff,vmin=vmin2,vmax=vmax2,cmap="RdYlBu_r",transform=ccrs.PlateCarree())
  ax4.add_feature(cfeat.BORDERS.with_scale('50m'), linewidth=0.5, zorder=10)
  ax4.add_feature(cfeat.COASTLINE.with_scale('50m'), linewidth=0.6, zorder=10)


  ax5 = fig.add_subplot(grid[3,1],projection=proj)
  ax5.set_title(label5,fontsize=front)
  gl = ax5.gridlines(crs=ccrs.PlateCarree(), draw_labels=True,linewidth=lw, color='k', alpha=0.5, linestyle='--')
  gl.top_labels = False #关闭右侧标签
  gl.right_labels = False #关闭右侧标签
  gl.xformatter = LONGITUDE_FORMATTER #x轴设为经度格式
  gl.yformatter = LATITUDE_FORMATTER #y轴设为纬度格式
  # 设置colorbar
  ax5.set_extent(mm)
  diff = crop_land3 - crop_land2 
 #diff [np.where((diff>-1) & (diff<=1))] = 0.
  im2 = ax5.pcolormesh(lons0, lats0,diff,vmin=vmin2,vmax=vmax2,cmap="RdYlBu_r",transform=ccrs.PlateCarree())
  ax5.add_feature(cfeat.BORDERS.with_scale('50m'), linewidth=0.5, zorder=10)
  ax5.add_feature(cfeat.COASTLINE.with_scale('50m'), linewidth=0.6, zorder=10)

  position=fig.add_axes([0.10, 0.515, 0.8, 0.010])#位置[左,下,右,上]  0.25, 0.35, 0.5, 0.014
  cb=plt.colorbar(im,cax=position,orientation='horizontal')#方向
  position.set_title('Cropland_percent (%)',loc = 'center',fontsize=10,weight = 'normal')

  position2=fig.add_axes([0.10, 0.03, 0.8, 0.010])#位置[左,下,右,上]  0.25, 0.35, 0.5, 0.014
  cb=plt.colorbar(im2,cax=position2,orientation='horizontal')#方向
  position2.set_title('Diff_Cropland_percent (%)',loc = 'center',fontsize=10,weight = 'normal')

  plt.subplots_adjust(left=0.03, bottom=0.05, right=0.97, top=0.97,wspace=0.35, hspace=0.35)
  plt.savefig(savefile)
  plt.close()


#yr = str(int(sys.argv[1])) 
yr = str(2005) 
yr = str(2020) 
yr_list = ['2005','2006','2007','2008','2009','2010'] 
yr_list = ['2005','2006','2007','2008','2009','2010'] 
yr_list = [1961,1964,2006,2007,2008,2009]
yr_list = [2004,2005,2006,2007,2008,2009]
yr_list = np.arange(1995,2018)
yr_list = np.arange(1961,2018)
yr_list = np.arange(2015,2021)
yr_list = np.arange(1961,2021)
yr_list = np.arange(2000,2021)
yr_list = np.arange(2015,2021)
yr_list = np.arange(1961,2021)
yr_list = np.arange(2000,2021)
yr_list = np.arange(2019,2020)
iyr_list = np.arange(len(yr_list)) 

plot0('2020',0,'cotton')

