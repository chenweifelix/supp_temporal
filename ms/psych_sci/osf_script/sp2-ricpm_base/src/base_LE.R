library(tidyverse)
# Prep ----- 
df = read_csv("sp1-clean/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "overall_life_eval"
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), id_house, id_ind) 
      
colnames(data)[1:5] = str_remove(colnames(data)[1:5], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:5)), .)
colnames(data)

# Model ---- 
source("sp2-0-model_func/F_RICPM.R")

F_RICMP(data, " ", var_y, y_waves = 5, 
        path = "sp2-ricpm_base/out", 
        mod_type = "obs", dv_short = "le", base = T, standardize = F)

