rm(list = ls())

library(tidyverse)
library(huxtable)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
var_y = "overall_life_eval"
var_x1 = "t12_supp_pos"
var_x2 = "t12_supp_neg"
var_x3 = "t12_reap_comp"
cov = "t12_age"
data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), 
             all_of(c(var_x1,var_x2, var_x3, cov))) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 
colnames(data)[1:5] = str_remove(colnames(data)[1:5], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:5)), .)
colnames(data)
z_data = data %>% transmute(across(everything(), \(x) scale(x, scale = T) %>% as.numeric()))
# Model ---- 
#source("analysis/sp7-lgm/src/F_LGM.R")
prepareMplusData(z_data, "analysis/sp7-lgm/src/mplus/z_life_eval_ER_age_mod.dat")

lgm_fit = runModels("analysis/sp7-lgm/src/mplus/life_eval_ER_age_mod.inp")
mod_out = readModels("analysis/sp7-lgm/src/mplus/life_eval_ER_age_mod.out") 

z_lgm_fit = runModels("analysis/sp7-lgm/src/mplus/z_life_eval_ER_age_mod.inp")
 bind_rows(
        tidy(mod_resid_life_eval_14, conf.int = T) %>% mutate(wave = str_c("2014 (n = ", nobs(mod_resid_life_eval_14), ")")),
        tidy(mod_resid_life_eval_16, conf.int = T) %>% mutate(wave = str_c("2016 (n = ", nobs(mod_resid_life_eval_16), ")")),
        tidy(mod_resid_life_eval_18, conf.int = T) %>% mutate(wave = str_c("2018 (n = ", nobs(mod_resid_life_eval_18), ")")),
        tidy(mod_resid_life_eval_20, conf.int = T) %>% mutate(wave = str_c("2018 (n = ", nobs(mod_resid_life_eval_20), ")")),
        ) %>% mutate(dv = "Life evaluation (cognitive WB)") %>% 
    filter(str_detect(term, "z_t12_supp_pos|z_t12_supp_neg|z_t12_reap_comp")) %>% 
    mutate(term = factor(term, levels = c("z_t12_reap_comp", "z_t12_supp_pos", "z_t12_supp_neg")))

# str_mod = "
#   i s |
#   t1_overall_life_eval@0
#   t2_overall_life_eval@1
#   t3_overall_life_eval@2
#   t4_overall_life_eval@3
#   t5_overall_life_eval@4;

#   i with s;

#   i on t12_supp_pos t12_supp_neg t12_reap_comp;
#   s on t12_supp_pos t12_supp_neg t12_reap_comp;
#   i on t12_age SupPos_age;
#   s on t12_age SupPos_age;"

# lgm_obj = 
#       mplusObject(
#       rdata = data, 
#       TITLE = "life_eval_ER_age_mod", 
#       MODEL = str_mod,
#       OUTPUT = "stdyx CINTERVAL", 
#       ANALYSIS = "ESTIMATOR = MLR", 
#       DEFINE =  "SupPos_age = t12_supp_pos*t12_age;")

#update(lgm_obj, usevariables ~ + "SupPos_age; ")
#x <- ~+"usevariables = SupPos_age;"

# lgm_obj = update(lgm_obj, usevariables = c(colnames(data), "SupPos_age"))


# lgm_fit = mplusModeler(lgm_obj,
#             modelout = "analysis/sp7-lgm/src/mplus/life_eval_ER_age_mod.inp", 
#             writeData = "always", 
#             hashfilename = F,
#             run = 1)

# "analysis/sp7-lgm/src/mplus/life_eval_ER_age_mod.out"


#insight::print_color((str_c("Output file: " , str_out_path, "\n")), color = "cyan")



#source("analysis/sp7-lgm/src/F_LGM_TAB.R")

F_LGM(data, c(var_x1,var_x2, var_x3), var_y, cov = cov)

tab_out = F_LGM_TAB(var_x1, var_y)
tab_out
tab_out %>% write_rds("analysis/lgm_sim/out/tab_ff_gq.rds")


