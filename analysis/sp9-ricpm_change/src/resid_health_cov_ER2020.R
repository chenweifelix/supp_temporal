rm(list = ls())

library(tidyverse)
library(huxtable)
library(MplusAutomation)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "overall_health"
var_x1 = "t12_supp_pos"
var_x2 = "t12_supp_neg"
var_x3 = "t12_reap_comp"
cov = c("t20_supp_pos", "t20_supp_neg", "t20_reap_comp")

data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), 
             all_of(c(var_x1,var_x2, var_x3)), all_of(cov), id_house, id_ind) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 

colnames(data)[1:5] = str_remove(colnames(data)[1:5], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:5)), .)
colnames(data)
#z_data = data %>% transmute(across(everything(), \(x) scale(x, scale = T) %>% as.numeric()))
# Model ---- 
#prepareMplusData(data, "analysis/sp9-ricpm_change/src/mplus/ricpm_LE.dat")

source("analysis/func/F_RICPM.R")

F_RICMP(data, c(var_x1, var_x2, var_x3), var_y, y_waves = 5, cov = cov, cov_ER = T, 
        path = "sp9-ricpm_change", mod_type = "resid", dv_short = "health_cov_ER2020", standardize = T)
