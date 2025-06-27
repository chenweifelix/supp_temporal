library(tidyverse)

# Prep ----- 
df = read_csv("sp1-clean/out/psdf_sub_merge_2012_2020_wide.csv")
out_path = "sp2-ricpm_between/out"
func_path = "sp2-0-model_func/F_RICPM.R"
# For multiple group analyses, my code does not work. I need to write an Mplus input file manually and substitute the variables within. 
inp_path = "sp2-0-model_func/multi-gp-ripm_ri_5w.inp"
path = str_c(out_path, "/ri_health_gender")

var_y = "overall_health"
var_x1 = "t12_supp_pos"
var_x2 = "t12_supp_neg"
var_x3 = "t12_reap_comp"

data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), 
             all_of(c(var_x1,var_x2, var_x3)), id_house, id_ind, t12_gender)  
colnames(data)[1:5] = str_c("x", c(1:5))
colnames(data)[11] = "gender"

data = data %>% mutate(across(x1:t12_reap_comp, ~ scale(.x, scale = T) %>% as.numeric())) 

file.copy(inp_path, str_c(path,".inp"), overwrite = T)
str_inp = read_lines(str_c(path,".inp")) 
str_inp[4] = str_c("FILE = ", str_c(path,".dat"), ";")
str_inp %>% write_lines(str_c(path,".inp"))
prepareMplusData(data, str_c(path,".dat"))
# Model ---- 
runModels(str_c(path,".inp"))
insight::print_color(str_c("\nOutput: ",str_c(path,".out"), "\n" ), "cyan")