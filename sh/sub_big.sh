#!/bin/bash
#SBATCH  -p amd_512
#SBATCH -N 1 
#SBATCH -n 1 
#SBATCH -c 64 
source /public4/soft/modules/module.sh

module load miniforge/24.11
source activate rdl_torch_tf_cpu_RGCN_xiaoma
python /public4/home/a0s000325/01_data_prep.py
python /public4/home/a0s000325/02_model_big1.py