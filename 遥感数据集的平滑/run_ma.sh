#!/bin/bash

crop_types="barley"
crop_types="rice"
crop_types="barley maize millet rice rye sorghum wheat cassava potatoes sugar_beets sugar_caane pulses groundnuts rapeseed oil_palm_fruit soybeans sunflower cotton"
crop_types="maize"
crop_types="barley millet rice rye sorghum wheat cassava potatoes sugar_beets sugar_caane pulses groundnuts rapeseed oil_palm_fruit soybeans sunflower cotton"
crop_types="rice"
crop_types="barley maize rice wheat sugar_beets sugar_caane pulses groundnuts rapeseed cotton vegetables"
crop_types="barley maize millet rice rye sorghum wheat cassava potatoes sugar_beets sugar_caane pulses groundnuts rapeseed oil_palm_fruit soybeans sunflower cotton"


for i in $crop_types; do
  echo Processing for = $i
  python3 tt_ma.py $i
  python3 harmo_data_ma_global.py $i
done
