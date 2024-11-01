rm(list = ls())
library(tidyverse)
library(huxtable)
library(MplusAutomation)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "emo_wb_comp"
var_x1 = "t12_supp_pos"
var_x2 = "t12_supp_neg"
var_x3 = "t12_reap_comp"
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), 
             all_of(c(var_x1,var_x2, var_x3)), id_house, id_ind, t12_gender) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 
colnames(data)[1:3] = str_c("x", c(1:3))
colnames(data)[ncol(data)] = "gender"
data = data %>% mutate(gender = gender + 1)
#data = data %>% mutate(across(x1:t12_reap_comp, ~ scale(.x, scale = T) %>% as.numeric())) 
str_var = "emo"
path = str_c("analysis/sp9-ricpm_change/out/resid_", str_var, "_gender")
file.copy("analysis/func/multi-gp-ripm_3w.inp", str_c(path,".inp"), overwrite = T)

str_inp = read_lines(str_c(path,".inp")) 
str_inp[4] = str_c("FILE = ", str_c(path,".dat"), ";")
str_inp %>% write_lines(str_c(path,".inp"))
prepareMplusData(data, str_c(path,".dat"))
# Model ---- 
runModels(str_c(path,".inp"))
insight::print_color(str_c("\nOutput: ",str_c(path,".out"), "\n" ), "cyan")