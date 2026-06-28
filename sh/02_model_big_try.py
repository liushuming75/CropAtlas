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
#from river_dl.predict import predict_from_io_data
import multiprocessing
import warnings
import time
import psutil

def monitor_memory(interval=10):
    """每隔interval秒打印一次内存使用（单位：GB）"""
    pid = os.getpid()
    p = psutil.Process(pid)
    while True:
        mem = p.memory_info().rss / (1024**3)  # 转换为GB
        print(f"当前内存使用：{mem:.2f} GB", flush=True)
        time.sleep(interval)

# 启动内存监控（后台线程）
import threading
monitor_thread = threading.Thread(target=monitor_memory, daemon=True)
monitor_thread.start()

# 检查CUDA是否可用
print("CUDA是否可用：", torch.cuda.is_available())

# 查看可用的GPU数量
print("可用GPU数量：", torch.cuda.device_count())

# 查看当前使用的GPU名称（如有）
if torch.cuda.is_available():
    print("当前GPU名称：", torch.cuda.get_device_name(0))
warnings.filterwarnings('ignore', category=RuntimeWarning)

def random_temporal_split(data,mean,sd, train_ratio=0.7, val_ratio=0.2, seed=42):
    np.random.seed(seed)
    unique_ids = np.unique(data['ids_trn'])
    num_segs = len(unique_ids)
    total_samples = data['y_pre_full'].shape[0]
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
    new_data['y_obs_trn'] = ((data['y_obs_trn'][train_idx] * sd +mean) - data['y_mean'][0]) / data['y_std'][0]
    #new_data['y_obs_trn'] = data['y_pre_trn']-5
    new_data['ids_trn'] = data['ids_trn'][train_idx]
    new_data['times_trn'] = data['times_trn'][train_idx]
    new_data['x_val'] = data['x_trn'][val_idx]
    new_data['y_obs_val'] = ((data['y_pre_trn'][val_idx] * sd +mean) - data['y_mean'][0]) / data['y_std'][0]
    #new_data['y_obs_val'] = data['y_pre_full'][val_idx]-5
    new_data['ids_val'] = data['ids_val'][val_idx]
    new_data['times_val'] = data['times_val'][val_idx]
    new_data['x_tst'] = data['x_trn'][test_idx]
    new_data['y_obs_tst'] = ((data['y_pre_trn'][test_idx] * sd +mean) - data['y_mean'][0]) / data['y_std'][0]
    #new_data['y_obs_tst'] = data['y_pre_full'][test_idx]-5
    new_data['ids_tst'] = data['ids_tst'][test_idx]
    new_data['times_tst'] = data['times_tst'][test_idx]

    # new_data['x_trn'] = data['x_trn']
    # new_data['y_pre_trn'] = data['y_pre_trn']
    # new_data['y_obs_trn'] = ((data['y_obs_trn'] * sd +mean) - data['y_mean'][0]) / data['y_std'][0]
    # #new_data['y_obs_trn'] = data['y_pre_trn']-5
    # new_data['ids_trn'] = data['ids_trn']
    # new_data['times_trn'] = data['times_trn']
    # new_data['x_val'] = data['x_val']
    # new_data['y_obs_val'] = ((data['y_obs_val'] * sd +mean) - data['y_mean'][0]) / data['y_std'][0]
    # #new_data['y_obs_val'] = data['y_pre_full'][val_idx]-5
    # new_data['ids_val'] = data['ids_val']
    # new_data['times_val'] = data['times_val']
    # new_data['x_tst'] = data['x_tst']
    # new_data['y_obs_tst'] = ((data['y_obs_tst'] * sd +mean) - data['y_mean'][0]) / data['y_std'][0]
    # #new_data['y_obs_tst'] = data['y_pre_full'][test_idx]-5
    # new_data['ids_tst'] = data['ids_tst']
    # new_data['times_tst'] = data['times_tst']
    return new_data



def rgcn_river(river_dir):
    code_dir = '..'
    out_dir = '../output/'+river_dir+'_output_rgcn_test'
    out_dir_data = '../data/'+river_dir+'_output_rgcn_test'
    out_dir_without_fin = '../output_without_fin/'+river_dir+'_output_rgcn_test'

    # if using river_dl installed with pip this is not needed
    os.chdir('/public4/home/a0s000325/run/river-dl/workflow_examples/')
    # 记录开始时间（可选，用于验证实际耗时）
    start_time = time.time()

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

    trn_offset = 0.5
    tst_val_offset = 0.5

    #Define early stopping criteria, setting this to False will turn off early stopping rounds
    early_stopping = 8

    train_start_date = ['2000-01-01']
    train_end_date = ['2024-12-31']
    val_start_date = '2000-01-01'
    val_end_date = '2024-12-31'
    test_start_date = '2000-01-01'
    test_end_date = '2024-12-31'


    pt_epochs = 30
    ft_epochs = 20
    hidden_size = 40

    dropout = 0.2
    recurrent_dropout = 0.2
    pretrain_learning_rate = 0.005
    finetune_learning_rate = 0.01

    # #####################################################################################
    # # 1prep_io_data
    # # input
    prep_input0 = '../../river-dl_data_prep/'+river_dir+'_data_out/sntemp_inputs_outputs_drb_365.feather'
    prep_input1 = '../../river-dl_data_prep/'+river_dir+'_data_out/Obs_temp_flow_drb_fullxiaoma'
    prep_input2 = '../../river-dl_data_prep/'+river_dir+'_data_out/distance_matrix_drb_full.npz'
    # output
    prep_output = out_dir_data+'/prepped.npz'
    print(river_dir + " is begun!")
    print(prep_input0)
    print(prep_input1)
    print(prep_input2)
    print(f"文件是否存在：{os.path.exists(prep_input2)}")
    print(f"是否是目录：{os.path.isdir(prep_input1)}")  
    # run
    prep_all_data_big(
                x_data_file=prep_input0,
                pretrain_file=prep_input0,
                y_data_file=prep_input1,
                distfile=prep_input2,
                x_vars=x_vars,
                y_vars_pretrain=y_vars_pretrain,
                y_vars_finetune=y_vars_finetune,
                seq_len=365*2,
                catch_prop_file=None,
                exclude_file=None,
                train_start_date=train_start_date,
                train_end_date=train_end_date,
                val_start_date=val_start_date,
                val_end_date=val_end_date,
                test_start_date=test_start_date,
                test_end_date=test_end_date,
                segs=None,
                out_file=prep_output,
                trn_offset=trn_offset,
                tst_val_offset=tst_val_offset)
    end_time = time.time()
    total_seconds = end_time - start_time
    total_hours = total_seconds / 3600  # 秒转小时
    print(f"【{river_dir}】preparation：{total_hours:.4f} 小时")
    
   


    # #####################################################################################
    # # 2pre_train
    # # Pretrain the model on process based model
    # # input
    # pre_train_input = out_dir_data+'/prepped.npz'
    # pre_train_input1 = out_dir_data+'/prepped1.npz'
    # # output
    # pre_train_output0 = out_dir+'/pretrained_weights.pth'
    # pre_train_output1 = out_dir+'/pretrain_log.csv'

    # d = pd.read_csv('/public4/home/a0s000325/run/obs/'+river_dir+'.csv')
    # mean = d['mean'][0]
    # sd = d['sd'][0]

    # # run
    # data = np.load(pre_train_input, allow_pickle=True)
    # # 加载数据
    # data_dict = {key: data[key] for key in data.files}
    # data = random_temporal_split(data_dict,mean=mean,sd=sd, seed=100)
    # np.savez(pre_train_input1, **data)
    
    # # 加载距离矩阵
    # distance_file = '../../river-dl_data_prep/'+river_dir+'_data_out/distance_matrix_drb_full.npz'
    # distance_data = np.load(distance_file, allow_pickle=True)
    # distance_matrix = distance_data['downstream']
    # distance_names = distance_data['rowcolnames']
    # adj_mx = data['dist_matrix']

    # # 获取实际的河段数量
    # unique_seg_ids = np.unique(data['ids_trn'])
    # num_segs = len(unique_seg_ids)

    # # 调整矩阵维度匹配
    # distance_names = np.array([str(name) for name in distance_names])
    # unique_seg_ids = np.array([str(sid) for sid in unique_seg_ids])

    # # 步骤2.2：找到unique_seg_ids在distance_names中的索引（按unique_seg_ids的顺序！）
    # # 注意：np.where返回的是tuple，[0]取索引数组；确保每个目标ID都能找到匹配
    # target_indices = []
    # missing_ids = []
    # for sid in unique_seg_ids:
    #     idx = np.where(distance_names == sid)[0]
    #     if len(idx) > 0:
    #         target_indices.append(idx[0])
    #     else:
    #         missing_ids.append(sid)
    # target_indices = np.array(target_indices)  # 转为numpy数组，支持多维索引
    # adj_mx = adj_mx[target_indices][:, target_indices]
    # distance_matrix = distance_matrix[target_indices][:, target_indices]
    
    # in_dim = len(data['x_vars'])
    # device = torch.device('cuda:0' if torch.cuda.is_available() else 'cpu')
    # model = RGCN_v1(in_dim, hidden_size, adj_mx, device=device, seed=100)
    # opt = optim.Adam(model.parameters(), lr=pretrain_learning_rate)
    # train_torch(model,
    #             loss_function=rmse_masked,
    #             optimizer=opt,
    #             x_train=data['x_trn'],
    #             y_train=data['y_pre_trn'],
    #             max_epochs=pt_epochs,
    #             early_stopping_patience=early_stopping,
    #             batch_size=num_segs,
    #             weights_file=pre_train_output0,
    #             log_file=pre_train_output1,
    #             device=device)
    # end_time = time.time()
    # total_seconds = end_time - start_time
    # total_hours = total_seconds / 3600  # 秒转小时
    # print(f"【{river_dir}】pre-training：{total_hours:.4f} 小时")
    

    

    
    # #print(river_dir + "without fin is finished!")
    # #####################################################################################
    # file = '../../river-dl_data_prep1/'+river_dir+'_data_out/temperature_observations_drb.csv'
    # if os.path.exists(file):
    #     # 3Finetune&train
    #     # Finetune/train the model on observations
    #     # input
    #     fin_input0 = out_dir_data+'/prepped.npz'
    #     fin_input1 = out_dir+'/pretrained_weights.pth'
    #     fin_input2 = out_dir+'/pretrain_log.csv'
    #     # output
    #     fin_output0 = out_dir+'/finetuned_weights.pth'
    #     fin_output1 = out_dir+'/finetune_log.csv'

    #     # run
    #     #data = np.load(fin_input0)
    #     #num_segs = len(np.unique(data['ids_trn']))
    #     #adj_mx = data['dist_matrix']
    #     #in_dim = len(data['x_vars'])
    #     device = torch.device('cuda:0' if torch.cuda.is_available() else 'cpu')
    #     model = RGCN_v1(in_dim, hidden_size, adj_mx, device=device, seed=100)
    #     opt = optim.Adam(model.parameters(), lr=finetune_learning_rate)
    #     scheduler = optim.lr_scheduler.LambdaLR(opt, lr_lambda=lambda epoch: 0.97 ** epoch)
    #     model.load_state_dict(torch.load(fin_input1))
    #     train_torch(model,
    #         loss_function=rmse_masked,
    #         optimizer=opt,
    #         x_train=data['x_trn'],
    #         y_train=data['y_obs_trn'],
    #         x_val=data['x_val'],
    #         y_val=data['y_obs_val'],
    #         max_epochs=ft_epochs,
    #         early_stopping_patience=early_stopping,
    #         batch_size = num_segs,
    #         weights_file=fin_output0,
    #         log_file=fin_output1,
    #         device=device)
    #     # print('finetuning done')
    # end_time = time.time()
    # total_seconds = end_time - start_time
    # total_hours = total_seconds / 3600  # 秒转小时
    # print(f"【{river_dir}】finetuning：{total_hours:.4f} 小时")
    # #####################################################################################
    # # 2-1make predictions_without_fin
    # # input
    
    # pred_input0 = out_dir+'/pretrained_weights.pth'

    # pred_input1 = out_dir_data+'/prepped1.npz'
    # # output
    # pred_output0 = out_dir_without_fin+'/trn_preds_365.feather'
    # pred_output1 = out_dir_without_fin+'/tst_preds_365.feather'
    # pred_output2 = out_dir_without_fin+'/val_preds_365.feather'

    # # run
    # #data = np.load(pred_input1, allow_pickle=True)
    # # adj_mx = data['dist_matrix']
    # # in_dim = len(data['x_vars'])
    # device = torch.device('cuda:0' if torch.cuda.is_available() else 'cpu')
    # model = RGCN_v1(in_dim, hidden_size, adj_mx, device=device, seed=100)
    # opt = optim.Adam(model.parameters(), lr=finetune_learning_rate)
    # model.load_state_dict(torch.load(pred_input0))
    

    # predict_from_io_data(model=model,
    #                      io_data=pred_input1,
    #                      partition='tst',
    #                      outfile=pred_output1,
    #                      trn_offset=trn_offset,
    #                      tst_val_offset=tst_val_offset)
    # predict_from_io_data(model=model,
    #                      io_data=pred_input1,
    #                      partition='trn',
    #                      outfile=pred_output0,
    #                      trn_offset=trn_offset,
    #                      tst_val_offset=tst_val_offset)
    # predict_from_io_data(model=model,
    #                      io_data=pred_input1,
    #                      partition='val',
    #                      outfile=pred_output2,
    #                      trn_offset=trn_offset,
    #                      tst_val_offset=tst_val_offset)
    # # print('val prediction done')
    # # print('prediction done')
    # #####################################################################################
    # # 3-1make predictions_fin
    # # input
    # if os.path.exists(out_dir+'/finetuned_weights.pth'):
    #     pred_input0 = out_dir+'/finetuned_weights.pth'
    # else:
    #     pred_input0 = out_dir+'/pretrained_weights.pth'

    # pred_input1 = out_dir_data+'/prepped1.npz'
    # # output
    # pred_output0 = out_dir+'/trn_preds_365.feather'
    # pred_output1 = out_dir+'/tst_preds_365.feather'
    # pred_output2 = out_dir+'/val_preds_365.feather'

    # # run
    # # data = np.load(pred_input1)
    # # adj_mx = data['dist_matrix']
    # # in_dim = len(data['x_vars'])
    # device = torch.device('cuda:0' if torch.cuda.is_available() else 'cpu')
    # model = RGCN_v1(in_dim, hidden_size, adj_mx, device=device, seed=100)
    # opt = optim.Adam(model.parameters(), lr=finetune_learning_rate)
    # model.load_state_dict(torch.load(pred_input0))
    

    # predict_from_io_data(model=model,
    #                      io_data=pred_input1,
    #                      partition='tst',
    #                      outfile=pred_output1,
    #                      trn_offset=trn_offset,
    #                      tst_val_offset=tst_val_offset)
    # predict_from_io_data(model=model,
    #                      io_data=pred_input1,
    #                      partition='trn',
    #                      outfile=pred_output0,
    #                      trn_offset=trn_offset,
    #                      tst_val_offset=tst_val_offset)
    # predict_from_io_data(model=model,
    #                      io_data=pred_input1,
    #                      partition='val',
    #                      outfile=pred_output2,
    #                      trn_offset=trn_offset,
    #                      tst_val_offset=tst_val_offset)
    # # print('val prediction done')
    # end_time = time.time()
    # total_seconds = end_time - start_time
    # total_hours = total_seconds / 3600  # 秒转小时
    # print(f"【{river_dir}】总运行时间：{total_hours:.4f} 小时")
    # # print('prediction done')

    

def main():
    
    os.chdir("/public4/home/a0s000325/run/river-dl_data_prep")
    out_dir = os.listdir()
    # out_dir.remove('logs_out')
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
    #print("首字母为6的路径列表：")
    
    
    basin_id = [s.replace("_data_out", "") for s in out_dir]
    for path in basin_id:
      print(path)
    print(f"\n共找到 {len(out_dir)} 个首字母为1的路径")
    #with multiprocessing.Pool(processes=3) as pool:
    #    pool.map(rgcn_river, basin_id)
    rgcn_river('7040050930')
    # rgcn_river('6040345000')
    


if __name__ == "__main__":
    main()
