# -*- coding: utf-8 -*-
"""
Created on Fri Nov  7 22:06:42 2025

@author: majiageng
"""

import os
import multiprocessing
import pandas as pd
from makeArrays import makeArrays
from makeDistanceMatrix import makeDistMatrix
import shutil

print('load module ...')

def data_prep(out_dir):
    
    
    print(out_dir + " is begun!")
    subSetList = ["full"]
    suffix = "xiaoma"
    subsetDict = {}
    tarFiles = False
    # 要删除的河段
    segsToExclude = []
    # this contains the min and max values for the noted variables. values above / below these are set to na
    qaDict = {}
    # this is a dictionary of variables to aggregate
    aggDict = {}
    # 1 make_sntemp_arrays
    
    # 2 make_temp_arrays
    # 2 make_temp_arrays
    input_temp = [os.path.join(out_dir, "temperature_observations_drb.csv")]
    makeArrays("temperature_observations_drb", input_temp, subSetList,
               subsetDict, tarFiles, out_dir,
               segsToExclude, suffix, qaDict, aggDict)

    # 3 make_flow_arrays
    input_flow = [os.path.join(out_dir, "flow_observations_drb.csv")]
    makeArrays("flow_observations_drb", input_flow, subSetList,
               subsetDict, tarFiles, out_dir,
               segsToExclude, suffix, qaDict, aggDict)

    # 4 make_combined_arrays
    makeArrays("Obs_temp_flow_drb", [input_temp[0], input_flow[0]], subSetList,
               subsetDict, tarFiles, out_dir,
               segsToExclude, suffix, qaDict, aggDict)

    
    print(out_dir+" is finished!")





def main():

    os.chdir("/public4/home/a0s000325/run/river-dl_data_prep")
    out_dir = ['6040345000_data_out']
    #out_dir.remove('logs_out')
    # out_dir.pop(479)
    # out_dir = ['na_104_data_out', 'na_101_data_out']
    #out_dir = ['na_51_data_out']
    with multiprocessing.Pool(processes=1) as pool:
        pool.map(data_prep, out_dir)


if __name__ == "__main__":
    main()
