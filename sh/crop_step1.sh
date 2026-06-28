#!/bin/bash
#REGIONS=("NA" "AF" "AS" "CH" "EU" "IN" "JK" "OC" "SA" "SEAS")
#NUMBERS=(1 2 3 4 5 6 7 8 9 10 11)
NUMBERS=(16)
for NUMBER in "${NUMBERS[@]}"; do
    sbatch /public4/home/a0s000325/sub_region_step5.sh "${NUMBER}"
done