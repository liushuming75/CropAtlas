#!/bin/bash
#SBATCH  -p amd_512
#SBATCH -N 1 
#SBATCH -n 1 
#SBATCH -c 64 
source /public4/soft/modules/module.sh

module load miniforge/24.11
source activate  r423_env


NUMBER=${1}

echo "运行区域: ${NUMBER}"
number="${NUMBER}" Rscript /public4/home/a0s000325/Brazil_5_c1c21.R

