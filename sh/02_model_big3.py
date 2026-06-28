# -*- coding: utf-8 -*-
"""
Created on Sat Nov  8 13:51:08 2025

@author: majiageng
"""

import sys
import os
import numpy as np
import pandas as pd
import torch
import torch.optim as optim
from river_dl.preproc_utils import asRunConfig
from river_dl.preproc_utils import prep_all_data_big
from river_dl.torch_utils import train_torch
from river_dl.torch_utils import rmse_masked
from river_dl.evaluate import combined_metrics
from river_dl.torch_models import RGCN_v1
from river_dl.predict import predict_from_io_data
import multiprocessing
import warnings
warnings.filterwarnings('ignore', category=RuntimeWarning)

def random_temporal_split(data, train_ratio=0.7, val_ratio=0.2, seed=42):
    np.random.seed(seed)
    unique_ids = np.unique(data['ids_trn'])
    num_segs = len(unique_ids)
    total_samples = data['x_trn'].shape[0]
    num_timesteps = total_samples // num_segs
    timestep_indices = np.arange(num_timesteps)
    np.random.shuffle(timestep_indices)
    train_end = int(num_timesteps * train_ratio)
    val_end = train_end + int(num_timesteps * val_ratio)
    train_timesteps = timestep_indices[:train_end]
    val_timesteps = timestep_indices[train_end:val_end]
    test_timesteps = timestep_indices[val_end:]
    def get_indices_for_timesteps(timesteps):
        indices = []
        for t in timesteps:
            start_idx = t * num_segs
            end_idx = start_idx + num_segs
            indices.extend(range(start_idx, end_idx))
        return indices
    train_idx = get_indices_for_timesteps(train_timesteps)
    val_idx = get_indices_for_timesteps(val_timesteps)
    test_idx = get_indices_for_timesteps(test_timesteps)
    new_data = {}
    for key in ['dist_matrix', 'x_vars', 'y_vars_pretrain', 'y_vars_finetune',
                'x_std', 'x_mean', 'y_std', 'y_mean', 'y_obs_vars', 'y_pre_vars',
                'x_pre_full', 'y_pre_full', 'y_obs_wgts']:
        if key in data:
            new_data[key] = data[key]
    new_data['x_trn'] = data['x_trn'][train_idx]
    new_data['y_pre_trn'] = data['y_pre_trn'][train_idx]
    new_data['y_obs_trn'] = data['y_obs_trn'][train_idx]
    new_data['ids_trn'] = data['ids_trn'][train_idx]
    new_data['times_trn'] = data['times_trn'][train_idx]
    new_data['x_val'] = data['x_trn'][val_idx]
    new_data['y_obs_val'] = data['y_obs_trn'][val_idx]
    new_data['ids_val'] = data['ids_trn'][val_idx]
    new_data['times_val'] = data['times_trn'][val_idx]
    new_data['x_tst'] = data['x_trn'][test_idx]
    new_data['y_obs_tst'] = data['y_obs_trn'][test_idx]
    new_data['ids_tst'] = data['ids_trn'][test_idx]
    new_data['times_tst'] = data['times_trn'][test_idx]
    return new_data



def rgcn_river(river_dir):
    code_dir = '..'
    out_dir = '../output/'+river_dir+'_output_rgcn_test'
    out_dir_data = '../data/'+river_dir+'_output_rgcn_test'
    out_dir_without_fin = '../output_without_fin/'+river_dir+'_output_rgcn_test'

    # if using river_dl installed with pip this is not needed
    os.chdir('/public4/home/a0s000325/run/river-dl/workflow_examples/')

    sys.path.insert(1, code_dir)
    # creat dir
    os.makedirs(out_dir, exist_ok=True)
    os.makedirs(out_dir_data, exist_ok=True)
    os.makedirs(out_dir_without_fin, exist_ok=True)

    #### for flow modeling, seg_width should be removed from x_vars
    x_vars = ["lblk","pev","sro","ssrd","ssro","stl1","stl2","stl3","stl4",
              "t2m","tp","u10","v10","DRAINAGE","IL","NONSOIL","PHASE1","PHASE2",
              "REF_DEPTH","ROOTS","SWR","T_TEXTURE","lai","dem","groundwater","sd"]
    seed = 100
    # random seed for training False==No seed, otherwise specify the seed
    y_vars_pretrain = ['t_water']
    y_vars_finetune = ['temp_c']
    #y_vars_pretrain = ['seg_tave_water', 'seg_outflow']
    #y_vars_finetune = ['temp_c', 'discharge_cms']

    lambdas = [1]
    #lambdas = [1,0]

    trn_offset = 1.0
    tst_val_offset = 1.0

    #Define early stopping criteria, setting this to False will turn off early stopping rounds
    early_stopping = 10

    train_start_date = ['2000-01-01']
    train_end_date = ['2024-12-31']
    val_start_date = '2000-01-01'
    val_end_date = '2024-12-31'
    test_start_date = '2000-01-01'
    test_end_date = '2024-12-31'


    pt_epochs = 30
    ft_epochs = 20
    hidden_size = 20

    dropout = 0.2
    recurrent_dropout = 0.2
    pretrain_learning_rate = 0.005
    finetune_learning_rate = 0.01

    
    # input
    pre_train_input = out_dir_data+'/prepped.npz'
    # output
    pre_train_output0 = out_dir+'/pretrained_weights.pth'
    pre_train_output1 = out_dir+'/pretrain_log.csv'

    # run
    data = np.load(pre_train_input, allow_pickle=True)
    print(np.unique(data['y_mean']))
    print(np.unique(data['x_mean']))
    print(np.unique(data['y_obs_trn']))
    print(np.unique(data['y_pre_trn']))

    

def main():
    os.chdir("/public4/home/a0s000325/run/river-dl_data_prep")
    out_dir = os.listdir()
    out_dir.remove('logs_out')
    #out_dir.remove('6040280410_data_out')
    #out_dir = [name for name in out_dir if str(name).startswith('20')]
    
    # 筛选缺失npz文件的目录
    # target_file = "tst_preds.feather"
    # out_dir_missing_npz = []
    # for dir_name in out_dir:
    #   d1 = dir_name[:10] + '_output_rgcn_test'
    #   file_path = os.path.join("/data2/share/elpt_2024_000587/majiageng/run/river-dl/output", d1, target_file)
    #   if not os.path.exists(file_path):
    #     out_dir_missing_npz.append(dir_name)

    # out_dir = out_dir_missing_npz
    #out_dir = ['2040081250_data_out','4040032880_data_out']
    print("首字母为6的路径列表：")
    
    
    basin_id = [s.replace("_data_out", "") for s in out_dir]
    for path in basin_id:
      print(path)
    print(f"\n共找到 {len(out_dir)} 个首字母为1的路径")
    #with multiprocessing.Pool(processes=3) as pool:
    #    pool.map(rgcn_river, basin_id)
    rgcn_river('6040285990')
    #rgcn_river('6040280410')
    #rgcn_river('2040078760')

if __name__ == "__main__":
    main()
