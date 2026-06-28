#!/bin/bash

crop_types="barley"
  
crop_types="maize millet rice rye sorghum wheat cassava potatoes sugar_beets sugar_caane pulses groundnuts rapeseed oil_palm_fruit soybeans sunflower cotton"

crop_types="potatoes sugar_beets sugar_caane pulses groundnuts rapeseed oil_palm_fruit soybeans sunflower cotton"
crop_types="rice soybeans"
crop_types="wheat rice"
crop_types="barley maize millet rye sorghum wheat cassava potatoes sugar_beets sugar_caane pulses groundnuts rapeseed oil_palm_fruit soybeans sunflower cotton"


crop_types="rice"
crop_types="maize"
crop_types="maize rice wheat sugar_beets sugar_caane groundnuts rapeseed cotton"
crop_types="barley maize millet rice rye sorghum wheat cassava potatoes sugar_beets sugar_caane pulses groundnuts rapeseed oil_palm_fruit soybeans sunflower cotton"
#crop_types="maize"
for i in $crop_types; do
  echo Processing for = $i
  #Step1. make observation array
  python3 mk_obs_array_ma_global.py $i

  #Step2. assimulation
  python3 data_assimulation_ma_global.py $i
 # python3 t.py $i
done

#Step3. plot 
#python3 d3plot.py 

exit
