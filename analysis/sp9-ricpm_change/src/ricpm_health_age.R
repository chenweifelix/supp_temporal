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
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), 
             all_of(c(var_x1,var_x2, var_x3)), id_house, id_ind, t12_age) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 
colnames(data)[1:5] = str_remove(colnames(data)[1:5], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:5)), .)
colnames(data)
#z_data = data %>% transmute(across(everything(), \(x) scale(x, scale = T) %>% as.numeric()))
# Model ---- 
prepareMplusData(data, "analysis/sp9-ricpm_change/src/mplus/ricpm_health_age.dat")

lgm_fit = runModels("analysis/sp9-ricpm_change/src/mplus/ricpm_health_age.inp")
mod_out = readModels("analysis/sp9-ricpm_change/src/mplus/ricpm_health_age.out") 

#z_lgm_fit = runModels("analysis/sp7-lgm/src/mplus/z_life_eval_ER_age_mod.inp")