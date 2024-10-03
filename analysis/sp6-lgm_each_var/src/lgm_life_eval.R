# Setting ---- 
rm(list = ls())
# Load library ----
library(tidyverse)
library(MplusAutomation)
# Read in data 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var = "overall_life_eval"
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var))) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 
colnames(data) = str_remove(colnames(data), "t[1-2][0-8]") %>% str_c(str_c("t", c(1:5)), .)
colnames(data)
# LGM ----
source("./analysis/sp6-lgm_each_var/src/F_LGM_VAR.R")
source("./analysis/sp6-lgm_each_var/src/F_LGM_VAR_TAB.R")
mod = F_LGM_VAR(data, var)
F_LGM_VAR_TAB(var)