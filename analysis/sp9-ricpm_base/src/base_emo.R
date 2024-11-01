#rm(list = ls())
library(tidyverse)
library(huxtable)
library(MplusAutomation)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "emo_wb_comp"
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_", var_y)), id_house, id_ind) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 
colnames(data)[1:3] = str_remove(colnames(data)[1:3], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:3)), .)
colnames(data)
#z_data = data %>% transmute(across(everything(), \(x) scale(x, scale = T) %>% as.numeric()))
# Model ---- 
source("analysis/func/F_RICPM.R")
F_RICMP(data, " ", var_y, y_waves = 3, 
        path = "sp9-ricpm_base", mod_type = "obs", dv_short = "emo", standardize = F, base = T)

