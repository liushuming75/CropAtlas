
from osgeo import gdal, gdalconst
import os,glob,sys
import numpy as np
import matplotlib.pyplot as plt
import matplotlib as mpl
import xarray as xr 


startyr = 1961
#startyr = 1995
endyr = 2025 
nYear = np.arange(startyr,endyr,1)
nLats = np.arange(90.,-90.,-0.1)
nLons = np.arange(-180.,180.,0.1)
#nType = np.arange(len(11))
nType = np.arange(11)
#crop_types = ['barley', 'maize', 'millet', 'rice', 'rye', 'sorghum', 'wheat', 'cassava', 'potatoes', 'sugar_beets', 'sugar_caane', 'pulses', 'groundnuts', 'rapeseed', 'oil_palm_fruit', 'soybeans', 'sunflower', 'cotton']
#crop_types = ['wheat']
#crop_types = ['oil_palm_fruit']
crop_types = [sys.argv[1]]
nType = np.arange(30)
nCrop = np.arange(len(crop_types))

shp = np.flipud(xr.open_dataset("/media/sde/liudi/yangrq/temp_2023/shp_0.1_2023.nc").shp.values)
shp_list = set(shp.flatten())

def plot(yr,data0,data1):
  fig,ax = plt.subplots(2,1,figsize = (8,6),sharey=True)
  data0 = data0*100.
  vmin = np.nanmin(data0)
  vmax = np.nanmax(data0)
  vmin = 0 
  vmax1 = 100 
  vmax2 = 26 
  norm1 = mpl.colors.Normalize(vmin = vmin,vmax = vmax1)
  norm2 = mpl.colors.Normalize(vmin = vmin,vmax = vmax2)
  extent = (0,2,0,1)
  im1 = ax[0].imshow(data0,extent = extent,norm = norm1,cmap = 'jet')
  ax[0].set_axis_off()
  im2 = ax[1].imshow(data1,extent = extent,norm = norm2,cmap = 'jet')
  ax[1].set_axis_off()
  position = fig.add_axes([0.25, 0.50, 0.5, .012 ]) #位置[左,下,右,上]
  cb = fig.colorbar(im1, cax=position,orientation= 'horizontal')
  cb.ax.tick_params(labelsize=11,direction='in')

  position = fig.add_axes([0.25, 0.05, 0.5, .012 ]) #位置[左,下,右,上]
  cb = fig.colorbar(im2, cax=position,orientation= 'horizontal')
  cb.ax.tick_params(labelsize=11,direction='in')
  fig.suptitle(crop_types[0]+' combined for year= '+str(yr),size=12)
  fig.subplots_adjust(left= 0.02, bottom=0.1, right=0.98, top=0.9, wspace=0.01)
  plt.savefig('./vplot_ma/'+crop_types[0]+'_'+str(yr)+'.png',dpi = 200)
  plt.close()
 
 
def processing(source_file,mask_file):
    dataset0 = gdal.Open(source_file)
    Proj0 = dataset0.GetProjection()
    band_count0 = dataset0.RasterCount  # 波段数
    cols0 = dataset0.RasterXSize  # 列数
    rows0 = dataset0.RasterYSize  # 行数
    data0 = dataset0.GetRasterBand(1).ReadAsArray()
    geotrans0 = list(dataset0.GetGeoTransform())
    print('      ',np.nanmax(data0))
    data0[data0 == 0.] = 0. 
   #data0[data0 == 0.] = np.nan
  # print(data0)
    dataset0 = None
    del dataset0

    dataset0 = gdal.Open(mask_file)
    mask = dataset0.GetRasterBand(1).ReadAsArray() 
    if np.any(mask == 0.):
       #print('CCCCCCCCCCCCCC')
        data0[data0 == 0.] = np.nan
    '''
    for i in shp_list:
      if i >= 0:
        cc_tmp = data0.flatten()[shp.flatten() == i]
        if np.any(cc_tmp[cc_tmp > 0]):
         #if len(cc_tmp) > 2 * len(cc_tmp[cc_tmp>0]):
         #if len(cc_tmp[cc_tmp>0]):
            print(i)
            if 700 < i < 800:
              mask[(shp > 700) & (shp < 800)] = 1 
            elif 800 < i < 900:
              mask[(shp > 800) & (shp < 900)] = 1 
            elif 900 < i < 1000:
              mask[(shp > 900) & (shp < 1000)] = 1 
            else:
              mask[shp == i] = 1 
    mask[shp==-9999] = 0
    '''
    dataset0 = None
    del dataset0
    return data0,mask


if __name__ == "__main__":
 #weight_all = np.zeros((len(nYear),len(nLats),len(nLons)))
  data_all = np.zeros((len(nYear),len(nType),len(nLats),len(nLons)),dtype=np.float32) * np.nan
  mask_all = np.zeros((len(nYear),len(nType),len(nLats),len(nLons)),dtype=np.int8)

 # 1.AFG
  dir_list = 'AFG' ; nindex = 1
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
   for croptype in crop_types:
    filename1 = 'pro_'+croptype+'_afghanistan_croptypemap'+str(yr)+'_B1.tif'
    filename2 = 'mask_'+croptype+'_afghanistan_croptypemap'+str(yr)+'_B1.tif'
    if filename1 in file_list and filename2 in file_list:
      inputfile1 = '../'+dir_list+'/Processed/' + filename1 
      inputfile2 = '../'+dir_list+'/Processed/' + filename1 
      print("   processing file:")
      print("    cropfile",inputfile1); print("    maskfile",inputfile2)
      tmp,tmp1 = processing(inputfile1,inputfile2)
      data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
      mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 2.ASIARICE
  dir_list = 'ASIARICE' ; nindex = 2
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
   for croptype in crop_types:
    filename1 =  'pro_'+croptype+'_paddyRice'+str(yr)+'.tif'
    filename2 = 'mask_'+croptype+'_paddyRice'+str(yr)+'.tif'
    if filename1 in file_list and filename2 in file_list:
      inputfile1 = '../'+dir_list+'/Processed/' + filename1 
      inputfile2 = '../'+dir_list+'/Processed/' + filename1 
      print("   processing file:")
      print("    cropfile",inputfile1); print("    maskfile",inputfile2)
      tmp,tmp1 = processing(inputfile1,inputfile2)
      data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
      mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 3.AU
  dir_list = 'AU' ;  nindex = 3
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  strlist = ['11','16']
  for yr in nYear:
   for strs in strlist:
    for croptype in crop_types:
      filename1 =  'pro_'+croptype+'_NLUM_ALUMV8_250m_'+str(yr)+'_'+strs+'_alb.tif'
      filename2 = 'mask_'+croptype+'_NLUM_ALUMV8_250m_'+str(yr)+'_'+strs+'_alb.tif'
      if filename1 in file_list and filename2 in file_list:
        inputfile1 = '../'+dir_list+'/Processed/' + filename1 
        inputfile2 = '../'+dir_list+'/Processed/' + filename1 
        print("   processing file:")
        print("    cropfile",inputfile1); print("    maskfile",inputfile2)
        tmp,tmp1 = processing(inputfile1,inputfile2)
        data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
        mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 4.BGDRICE
  dir_list = 'BGDRICE' ; nindex = 4
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  strlist = ['Aman_BGD','Aman_NE','Aus_BGD','Aus_NE','Boro_BGD','Boro_NE']
  for yr in nYear:
   for strs in strlist:
    for croptype in crop_types:
      filename1 =  'pro_'+croptype+'_'+strs+'_'+str(yr)+'_V1.tif'
      filename2 = 'mask_'+croptype+'_'+strs+'_'+str(yr)+'_V1.tif'
      if filename1 in file_list and filename2 in file_list:
        inputfile1 = '../'+dir_list+'/Processed/' + filename1 
        inputfile2 = '../'+dir_list+'/Processed/' + filename1 
        print("   processing file:")
        print("    cropfile",inputfile1); print("    maskfile",inputfile2)
        tmp,tmp1 = processing(inputfile1,inputfile2)
        data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
        mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 5. BRA
  dir_list = 'BRA' ; nindex = 5
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  strlist = ['Brazil']
  for yr in nYear:
   for strs in strlist:
    for croptype in crop_types:
      filename1 =  'pro_'+croptype+'_'+strs+'_sugarcane_'+str(yr)+'_v2.tif'
      filename2 = 'mask_'+croptype+'_'+strs+'_sugarcane_'+str(yr)+'_v2.tif'
      if filename1 in file_list and filename2 in file_list:
        inputfile1 = '../'+dir_list+'/Processed/' + filename1 
        inputfile2 = '../'+dir_list+'/Processed/' + filename1 
        print("   processing file:")
        print("    cropfile",inputfile1); print("    maskfile",inputfile2)
        tmp,tmp1 = processing(inputfile1,inputfile2)
        data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
        mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 6. CA 
  dir_list = 'CA' ; nindex = 6
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0:
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 7.  CassavaMap
  dir_list = 'CassavaMap' ; nindex = 7
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0:
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 8. CHNMZ 
  dir_list = 'CHNMZ' ; nindex = 8
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0:
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 9.CHNMZWH_RI 
  dir_list = 'CHNMZWH_RI' ; nindex = 9
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0:
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 10. CHNWH
  dir_list = 'CHNWH' ; nindex = 10 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0:
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 11. DEU 
  dir_list = 'DEU' ; nindex = 11 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0:
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 12. ECU 
  dir_list = 'ECU' ; nindex = 12 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0:
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 13. EU 
  dir_list = 'FR' ; nindex = 13 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0:
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 14. GAEZ+_2015 
  dir_list = 'GAEZ+_2015' ; nindex = 14 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0:
        for i in range(len(file_list)):
          print(yr)
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 15. GEOGLAM 
  dir_list = 'GEOGLAM' ; nindex = 15 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+'*.tif')
      if len(file_list) != 0 and yr == 2021:
        for i in range(len(file_list)):
          print(yr)
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

  '''
 # 16. M3Crops 
  dir_list = 'M3Crops' ; nindex = 16 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*.tif')
      if len(file_list) != 0  and yr == 2000: 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1
  '''

 # 17. OIPA 
  dir_list = 'OIPA' ; nindex = 17 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'b*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 18.RAP 
  dir_list = 'RAP' ; nindex = 18 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_'+str(yr)+'*.*')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 19. SASOY
  dir_list = 'SASOY' ; nindex = 19 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 20. SEN 
  dir_list = 'SEN' ; nindex = 20 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*V'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 21.SPAM2000 
  dir_list = 'SPAM2000' ; nindex = 21 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_spam'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 22.SPAM2005 
  dir_list = 'SPAM2005' ; nindex = 22 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 23.SPAM2010 
  dir_list = 'SPAM2010' ; nindex = 23 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 24. SPAM2017_africa
  dir_list = 'SPAM2017_africa' ; nindex = 24 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_*'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 25. USA 
  dir_list = 'USA' ; nindex = 25 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

 # 26. MYSTHA 
  dir_list = 'MYSTHA' ; nindex = 26 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

# 27. LI 
  dir_list = 'LI' ; nindex = 27 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

# 28. DAI
  dir_list = 'DAI' ; nindex = 28 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

# 29. CARM 
  dir_list = 'CARM' ; nindex = 29 
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

# 30. SPAM2020
  dir_list = 'SPAM2020' ; nindex = 30
  print("  Processing...",dir_list)
  file_list = os.listdir('../'+dir_list+'/Processed/') 
  for yr in nYear:
    for croptype in crop_types:
      file_list = glob.glob('../'+dir_list+'/Processed/pro_'+croptype+'_'+str(yr)+'*.tif')
      if len(file_list) != 0 : 
        for i in range(len(file_list)):
          inputfile1 = file_list[i]
          inputfile2 = file_list[i].replace('pro_','mask_',1)
          print("   processing file:")
          print("    cropfile",inputfile1); print("    maskfile",inputfile2)
          tmp,tmp1 = processing(inputfile1,inputfile2)
          data_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = tmp[tmp1 == 1] 
          mask_all[yr-startyr,nindex-1,:,:][tmp1 == 1] = 1

  mask_all_cc = np.sum(mask_all,axis=1)  
  point_list = np.where(mask_all_cc >= 2)
  data_all_cc = np.nanmean(data_all,axis=1)  
  for i in range(np.shape(point_list)[1]):
      data_all_tmp = data_all[point_list[0][i],:,point_list[1][i],point_list[2][i]]
      if np.nanmean(data_all_tmp) > 0:
        if np.any(data_all_tmp == 0):
          data_all_tmp = data_all_tmp[~np.isnan(data_all_tmp)]
          data_all_tmp = data_all_tmp[data_all_tmp>0.] 
          data_all_cc[point_list[0][i],point_list[1][i],point_list[2][i]] = np.nanmean(data_all_tmp)
 #print(np.unique(mask_all_cc))
 #mask_all_cc[mask_all_cc>=1] = 1 
 #mask_all_cc = np.count_nonzero(~np.isnan(data_all),axis=1)  
  np.save('./ma/data_all_' + crop_types[0] + '.npy',data_all_cc)
  np.save('./ma/mask_all_' + crop_types[0] + '.npy',mask_all_cc)
  print('pass')

  cols1 = int(3600)  # 计算新的行列数
  rows1 = int(1800)  # 计算新的行列数    
  band_count0 = 1
  geotrans1 = [-180.0,0.1,0.0,90.0,0.0,-0.1]

  # write out the resampled data
  cc = 0
  for yr in nYear:
   print('processing for year=',yr)
   data0 = data_all_cc[cc,:,:]
   data1 = mask_all_cc[cc,:,:]
   cc = cc + 1 
   if np.all(data1==0):  
    print(' Skip, all zeros for year=',yr)
   else:
    plot(str(yr),data0,data1)

    target = gdal.GetDriverByName('GTiff').Create('./combined_ma/pro_'+crop_types[0]+'_'+str(yr)+'_data_combine.tif', xsize=cols1, ysize=rows1, bands=band_count0,eType=gdal.GDT_Float32)
    target.SetProjection('EPSG:4326')  # 设置投影坐标
    target.SetGeoTransform(geotrans1)  # 设置地理变换参数
    out_band = target.GetRasterBand(1)
    out_band.WriteArray(data0)  # 写入数据到新影像中
    out_band.FlushCache()
    out_band.ComputeBandStats(False)  # 计算统计信息
    target = None
    print(" writing combined data...")

    # write out the resampled data
    target = gdal.GetDriverByName('GTiff').Create('./combined_ma/mask_'+crop_types[0]+'_'+str(yr)+'_mask_combine.tif', xsize=cols1, ysize=rows1, bands=band_count0,eType=gdal.GDT_Float32)
    target.SetProjection('EPSG:4326')  # 设置投影坐标
    target.SetGeoTransform(geotrans1)  # 设置地理变换参数
    out_band = target.GetRasterBand(1)
    out_band.WriteArray(data1)  # 写入数据到新影像中
    out_band.FlushCache()
    out_band.ComputeBandStats(False)  # 计算统计信息
    target = None
    print(" writing mask data...")

