rm(list = ls())

library(tidyverse)
library(huxtable)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "emo_wb_comp"
var_x1 = "t12_supp_pos"
var_x2 = "t12_supp_neg"
var_x3 = "t12_reap_comp"
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), 
             all_of(c(var_x1,var_x2, var_x3))) %>% 
      select(-starts_with("z_t22"), -starts_with("t22")) %>% 
      select(contains("z_"), all_of(c(var_x1,var_x2, var_x3))) 
# colnames(data)[1:3] = str_remove(colnames(data)[1:3], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:3)), .)
colnames(data)

# Model ---- 
## Prep for data 
MplusAutomation::prepareMplusData(
  data,
  filename = file.path("analysis/sp7-lgm/src/mplus/emo_wb_comp_ER.dat"),
  inpfile = FALSE,
  overwrite = TRUE,
  writeData = "always"
)

runModels(
  target = "analysis/sp7-lgm/src/mplus/emo_wb_comp_ER.inp",
  replaceOutfile = "always",
  quiet = FALSE
)

