#!/usr/bin/env python

#from classification import classification as class_dic
from configure import *
#from utils import Bisection
import xarray as xr
import netCDF4 as nc
import numpy as np
import pandas as pd 
from pdb import set_trace
from osgeo import gdal
from osgeo import osr
import cv2,os,sys
import warnings
warnings.filterwarnings('ignore')
import multiprocessing
import torch 
import torch_dct as dct 
from scipy.interpolate import LinearNDInterpolator,NearestNDInterpolator 


mcore = 40
yr = str(2005) 
yr_list = np.arange(1961,2022) 
yr_list = np.arange(1961,2018) 
yr_list = np.arange(1961,2021) 
print(yr_list)
nYear = len(yr_list) 
croptype = sys.argv[1]
#croptype = 'maize' 

lons0 = np.arange(-179.95,180.00,0.1)
lats0 = np.arange(89.95,-90.00,-0.1)
nLon = len(lons0); nLat = len(lats0)

crop_frac_all = np.zeros((nLat,nLon,nYear),dtype=np.float32) 

'''
for i in range(nYear): 
 yr = str(yr_list[i])  
 for z in range(40): 
   cycle_label = '4_'+str(z)
   infile1_tmp = '/home/liudi/majiageng/t_all_new3/'+yr+'/'+cycle_label+'/'+croptype+'.tif'
   if os.path.exists(infile1_tmp):
       infile1 = infile1_tmp
 print(yr)
 print(infile1)
quit()
'''

for i in range(nYear): 
 yr = str(yr_list[i])  
 try:
  print(yr)
 #infile1= '../Orig/test_'+yr+'.nc'
 #infile1 = '/home/liudi/majiageng/all/'+yr+'/'+croptype+'.tif'
 #infile1 = '/home/liudi/majiageng/t_all_new1/'+yr+'/'+croptype+'.tif'
  infile1 = '/home/liudi/majiageng/240208_output/'+yr+'/'+croptype+'.tif'
  infile1 = '/home/liudi/majiageng/all_new/'+yr+'/'+croptype+'.tif'
  '''
  for z in range(40): 
    cycle_label = '4_'+str(z)
   #infile1_tmp = '/home/liudi/majiageng/t_all_new3/'+yr+'/'+cycle_label+'/'+croptype+'.tif'
    infile1_tmp = '/home/liudi/majiageng/t_all_new_240118/'+yr+'/'+cycle_label+'/'+croptype+'.tif'
    if os.path.exists(infile1_tmp):
       infile1 = infile1_tmp
  print(infile1)
  '''
  dataset0 = gdal.Open(infile1)
  Proj0 = dataset0.GetProjection()
  band_count0 = dataset0.RasterCount  # 波段数
  cols0 = dataset0.RasterXSize  # 列数
  rows0 = dataset0.RasterYSize  # 行数
  data0 = dataset0.GetRasterBand(1).ReadAsArray()
  data0[data0 < 0.] = 0.
  crop_frac_all[:,:,i] = data0
 except:
  pass

obs_all_orig = np.load('./croparea_obs_'+croptype+'.npy')[:,:,:nYear] / 100.
mask_all_orig = np.load('./croparea_obs_mask_'+croptype+'.npy')[:,:,:nYear]
obs_all_orig[obs_all_orig > 1. ] = 1.

for i in range(nYear):
    if np.any(mask_all_orig[:,:,i]):
      startnYear = i  
      break 
startnYear == 2000

obs_all_orig[np.isnan(obs_all_orig)] = 0.
obs_all_orig[obs_all_orig>1] = 1.
obs_all_orig = obs_all_orig * 100. + 100. 
nYear_orig = nYear
mask_all = mask_all_orig[:,:,startnYear:nYear] 
obs_all =  obs_all_orig[:,:,startnYear:nYear] 
crop_frac_all_orig = crop_frac_all.copy() + 100.
crop_frac_all = crop_frac_all_orig[:,:,startnYear:nYear]
nYear = nYear - startnYear
#obs_all = np.array(obs_all,dtype=np.float32)
#ask_all = np.array(mask_all,dtype=np.float32)
#mask_all = np.ones(np.shape(mask_all))


print(np.unique(mask_all))
mask_all = np.array(mask_all,dtype=bool)
print(np.unique(mask_all))

# https://pypi.org/project/torch-dct/
iteration = 1
iteration = 100
iteration = 1
iteration = 2
iteration = 1 
iteration = 10 
iteration = 10 
iteration = 100
ite = 0 
gamma = 1.5
opt = obs_all / crop_frac_all 
opt0 = obs_all / crop_frac_all 
opt = np.array(opt,dtype=np.float64)
opt0 = opt.copy() 

cc1 = np.arange(nLat).reshape(nLat,1,1).repeat(nLon,axis=1).repeat(nYear,axis=2)
cc2 = np.arange(nLon).reshape(1,nLon,1).repeat(nLat,axis=0).repeat(nYear,axis=2)
cc3 = np.arange(nYear).reshape(1,1,nYear).repeat(nLat,axis=0).repeat(nLon,axis=1)
pie = np.pi
e = 0.3 
e = 0.01 
e = 0.001 
e = 0.3 
e = 0.01 
e = 5. 
e = 0.32
#rou =1./(1.+e*(2*(1-np.cos((cc1*pie)/nLon))+2*(1-np.cos((cc2*pie)/nLat))+2*(1-np.cos((cc3*pie)/nYear))**2))
rou =1./(1.+e*(2*(1-np.cos((cc1*pie)/nLon))+2*(1-np.cos((cc2*pie)/nLat))+2*(1-np.cos((cc3*pie)/nYear))**1))
#rou = np.array(rou,dtype=np.float64)
opt_old = 0.
#from scipy.fftpack import dct, idct
del cc1,cc2,cc3
while ite < iteration and ~((opt_old == opt).all()):
  print("iteration = ",ite)
  opt_old = opt.copy()
  opt = gamma * (dct.idct_3d(torch.from_numpy(rou*(dct.dct_3d(torch.from_numpy(mask_all * (opt0 - opt) + opt)).numpy()))).numpy()) + (1-gamma) * opt 
 #cc = dct(mask_all * (opt0 - opt) + opt, type=2, norm='ortho') * rou
 #opt = gamma * idct(cc, type=2, norm='ortho') + (1-gamma) * opt
 #opt = gamma * (dct.idct_3d(torch.from_numpy(rou*(dct.dct_3d(torch.from_numpy(mask_all * (opt0 - opt) + opt)).numpy()))).numpy()) + (1-gamma) * opt 
 #print(opt)
  ite = ite + 1

crop_frac_update = crop_frac_all_orig.copy() 
crop_frac_update[:,:,startnYear:nYear_orig] = crop_frac_all * opt

for i in range(startnYear):
  crop_frac_update[:,:,i] = crop_frac_all_orig[:,:,i] * opt[:,:,0]
crop_frac_update = crop_frac_update - 100.
crop_frac_update[crop_frac_update>100.] = 100.
crop_frac_update[crop_frac_update<0.] = 0.
obs_all = obs_all_orig - 100. 

print(nYear_orig)
for i in range(nYear_orig):
  tmp2 = crop_frac_update[:,:,i].copy()
  target_tmp = gdal.GetDriverByName('GTiff').Create('./temp/cropfrac_'+croptype+'_'+str(yr_list[i])+'.tif', xsize=len(lons0), ysize=len(lats0), bands=1,eType=gdal.GDT_Float32)
  target_tmp.SetProjection('EPSG:4326')  # 设置投影坐标
  target_tmp.SetGeoTransform([-180,0.1,0,90.0,0,-0.1])  # 设置地理变换参数
  target_tmp.GetRasterBand(1).WriteArray(tmp2)  # 写入数据到新影像中
  target_tmp.FlushCache()
  target_tmp = None
  del target_tmp

  tmp3 = mask_all_orig[:,:,i].copy()
  target_tmp = gdal.GetDriverByName('GTiff').Create('./temp/mask_'+croptype+'_'+str(yr_list[i])+'.tif', xsize=len(lons0), ysize=len(lats0), bands=1,eType=gdal.GDT_Float32)
  target_tmp.SetProjection('EPSG:4326')  # 设置投影坐标
  target_tmp.SetGeoTransform([-180,0.1,0,90.0,0,-0.1])  # 设置地理变换参数
  target_tmp.GetRasterBand(1).WriteArray(tmp3)  # 写入数据到新影像中
  target_tmp.FlushCache()
  target_tmp = None
  del target_tmp

  tmp1 = obs_all[:,:,i].copy()
  target_tmp = gdal.GetDriverByName('GTiff').Create('./temp/restr_obs_'+croptype+'_'+str(yr_list[i])+'.tif', xsize=len(lons0), ysize=len(lats0), bands=1,eType=gdal.GDT_Float32)
  target_tmp.SetProjection('EPSG:4326')  # 设置投影坐标
  target_tmp.SetGeoTransform([-180,0.1,0,90.0,0,-0.1])  # 设置地理变换参数
  target_tmp.GetRasterBand(1).WriteArray(tmp1)  # 写入数据到新影像中
  target_tmp.FlushCache()
  target_tmp = None
  del target_tmp
