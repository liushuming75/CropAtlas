# -*- coding: utf-8 -*-
"""
Created on Sat Nov  8 13:51:08 2025

@author: majiageng
"""



from river_dl.preproc_utils import prep_all_data_big
from river_dl.preproc_utils import prep_all_data

import inspect

print(inspect.getsource(prep_all_data))
print(inspect.getsource(prep_all_data_big))