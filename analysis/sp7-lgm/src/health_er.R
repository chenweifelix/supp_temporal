rm(list = ls())

library(tidyverse)
library(huxtable)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "overall_health"
var_x1 = "t12_supp_pos"
var_x2 = "t12_supp_neg"
var_x3 = "t12_reap_comp"

data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), 
             all_of(c(var_x1,var_x2, var_x3))) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 
colnames(data)[1:5] = str_remove(colnames(data)[1:5], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:5)), .)
#colnames(data)[6:8] = str_remove(colnames(data)[6:8], "t[1-2][0-8]") %>% str_c("t1", .)
colnames(data)

# Model ---- 
source("analysis/sp7-lgm/src/F_LGM.R")
source("analysis/sp7-lgm/src/F_LGM_TAB.R")

F_LGM(data, c(var_x1,var_x2, var_x3), var_y)

#tab_out = F_LGM_TAB(var_x1, var_y)
#tab_out
#tab_out %>% write_rds("analysis/lgm_sim/out/tab_ff_gq.rds")


