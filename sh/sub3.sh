#!/bin/bash
#SBATCH  -p amd_512
#SBATCH -N 1 
#SBATCH -n 1 
#SBATCH -c 64 
source /public4/soft/modules/module.sh

module load miniforge/24.11
source activate  r423_env
Rscript /public4/home/a0s000325/create_daily_input_without3_modis.R
