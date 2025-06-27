library(tidyverse)
library(dotenv)

func_path = "sp2-0-model_func/F_RICPM.R"
out_path = "sp2-ricpm_base/out"

df = read_csv("sp1-clean/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "emo_wb_comp"
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_", var_y)), id_house, id_ind) 
      
colnames(data)[1:3] = str_remove(colnames(data)[1:3], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:3)), .)
colnames(data)
#z_data = data %>% transmute(across(everything(), \(x) scale(x, scale = T) %>% as.numeric()))

# Model ---- 
source(func_path)

F_RICMP(data, " ", var_y, y_waves = 3, 
        path = out_path, mod_type = "obs", dv_short = "emo", standardize = F, base = T)
