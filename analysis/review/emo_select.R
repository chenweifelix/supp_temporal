rm(list = ls())

library(tidyverse)
library(huxtable)
library(MplusAutomation)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")

df_wide_sub = df %>% select(id_ind, id_house, , t12_supp_pos, t12_supp_neg, t12_reap_comp) 

df_2016 = df %>% select(1, 2, t16_emo_nervous, t16_emo_pom, t16_emo_difficult, t16_emo_worry, t16_emo_happy)
out_alpha = psych::alpha(df_2016 %>% select(-c(id_ind, id_house)), check.keys = T)
vec_neg_emo = unlist(out_alpha$keys) %>% str_subset("^t16_emo")
vec_pos_emo = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_2016 = 
    df_2016 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 7-x, .names = str_c("r_", "{.col}"))) %>%  
    mutate(t16_emo_wb_comp_select = rowMeans(select(., all_of(str_c("r_", vec_neg_emo)), all_of(vec_pos_emo)), na.rm = T)) 

df_sub_psfd_2012 = read_csv("./analysis/sp2-desc/out/1.2-2012_desc.csv")
df_2012 = df_sub_psfd_2012 %>% select(id_ind, id_house, emo_nervous, emo_pom, emo_difficult, emo_worry, emo_happy) 
out_alpha = psych::alpha(df_2012 %>% select(-c(id_ind, id_house)), check.keys = T)
vec_neg_emo = unlist(out_alpha$keys) %>% str_subset("^emo_")
vec_pos_emo = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_2012 = 
    df_2012 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 5-x, .names = str_c("r_", "{.col}"))) %>%  
    mutate(t12_emo_wb_comp_select = rowMeans(select(., all_of(str_c("r_", vec_neg_emo)), all_of(vec_pos_emo)), na.rm = T))

df_sub_psfd_2020 = read_csv("./analysis/sp2-desc/out/1.2-2020_desc.csv")
df_2020 = df_sub_psfd_2020 %>% select(id_ind, id_house, emo_nervous, emo_pom, emo_difficult, emo_worry, emo_happy)
df_2020 = 
    df_2020 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 5-x, .names = str_c("r_", "{.col}"))) %>%  
    mutate(t20_emo_wb_comp_select = rowMeans(select(., all_of(str_c("r_", vec_neg_emo)), all_of(vec_pos_emo)), na.rm = T))

df_wide = 
    df_wide_sub %>% 
    left_join(df_2012 %>% select(id_ind, id_house, t12_emo_wb_comp_select), by = c("id_ind", "id_house")) %>%
    left_join(df_2016 %>% select(id_ind, id_house, t16_emo_wb_comp_select), by = c("id_ind", "id_house")) %>%   
    left_join(df_2020 %>% select(id_ind, id_house, t20_emo_wb_comp_select), by = c("id_ind", "id_house")) 

var_y = "emo_wb_comp"
var_x1 = "t12_supp_pos"
var_x2 = "t12_supp_neg"
var_x3 = "t12_reap_comp"
data = 
      df_wide %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), 
             all_of(c(var_x1,var_x2, var_x3)), id_house, id_ind) 

colnames(data)[1:3] = str_remove(colnames(data)[1:3], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:3)), .)
colnames(data)[1:3] = str_remove(colnames(data)[1:3], "_select")
colnames(data)
#z_data = data %>% transmute(across(everything(), \(x) scale(x, scale = T) %>% as.numeric()))
# Model ---- 
source("analysis/func/F_RICPM.R")

F_RICMP(data, c(var_x1, var_x2, var_x3), var_y, y_waves = 3, 
        path = "review", mod_type = "resid", dv_short = "emo", standardize = T)

F_RICMP(data, c(var_x1, var_x2, var_x3), var_y, y_waves = 3, 
        path = "review", mod_type = "ri", dv_short = "emo", standardize = T)
