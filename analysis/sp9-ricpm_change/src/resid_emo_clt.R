#rm(list = ls())
library(tidyverse)
library(huxtable)
library(MplusAutomation)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "emo_wb_comp"
var_x1 = "t12_supp_pos"
var_x2 = "t12_supp_neg"
var_x3 = "t12_reap_comp"
cov = c("t12_age", "t12_ses_salary_range", "t12_gender")
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), 
             all_of(c(var_x1,var_x2, var_x3)), id_house, id_ind, 
             all_of(cov)) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 
colnames(data)[1:3] = str_remove(colnames(data)[1:3], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:3)), .)
colnames(data)
data = data %>% mutate(t12_gender = t12_gender + 1)
#z_data = data %>% transmute(across(everything(), \(x) scale(x, scale = T) %>% as.numeric()))
# Model ---- 
source("analysis/func/F_RICPM.R")

F_RICMP(data, c(var_x1, var_x2, var_x3), var_y, y_waves = 3, cov = cov,
        path = "sp9-ricpm_change", mod_type = "resid", dv_short = "emo_clt", standardize = F)
