# Setting ---- 
rm(list = ls())
# Load library ----
library(tidyverse)
library(MplusAutomation)
# Read in data 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var = "emo_wb_comp"
data = 
            df %>% 
      select(matches(str_c("t[1-2][0-8]_",var))) %>% 
      select(-starts_with("z_t22"), -starts_with("t22")) %>% 
      select(contains("z_")) 
colnames(data)
# LGM ----
MplusAutomation::prepareMplusData(
  data,
  filename = file.path("analysis/sp6-lgm_each_var/src/mplus/emo_wb_comp.dat"),
  inpfile = FALSE,
  overwrite = TRUE,
  writeData = "always"
)

runModels(
  target = "analysis/sp6-lgm_each_var/src/mplus/emo_wb_comp.inp",
  replaceOutfile = "always",
  quiet = FALSE
)


