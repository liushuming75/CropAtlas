#!/bin/bash
#SBATCH  -p amd_2T
#SBATCH -N 1 
#SBATCH -n 1 
#SBATCH -c 64 
source /public4/soft/modules/module.sh

module load miniforge/24.11
source activate  r423_env
Rscript create_daily_input_without1_modis_CONUS.R
