rm(list = ls())

library(tidyverse)
library(huxtable)
library(MplusAutomation)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "overall_life_eval"
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), id_house, id_ind) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 
colnames(data)[1:5] = str_remove(colnames(data)[1:5], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:5)), .)
colnames(data)

# Model ---- 
source("analysis/func/F_RICPM.R")
F_RICMP(data, " ", var_y, y_waves = 5, 
        path = "sp9-ricpm_base", mod_type = "obs", dv_short = "le", base = T, standardize = T)

