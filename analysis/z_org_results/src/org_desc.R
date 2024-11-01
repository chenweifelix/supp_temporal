 rm(list = ls())
# Libraries ------
library(tidyverse)
library(rstatix)
library(officer)
library(flextable)

# Load data ------
df = read_csv("analysis/z_org_results/data/psdf_sub_merge_2012_2020_wide.csv")
df_sub = 
    df %>% 
    select(everything(), 
           -c(1, 2, 
              contains("regret"), 
              starts_with("t16_emo"), 
              starts_with("t20_emo"),
              ends_with("_bin"), 
              contains("trust"), 
              contains("lone"), 
              contains("happy"),
              contains("goodlife"),
              starts_with("z_"), 
              starts_with("t20_supp"), starts_with("t20_reap"), 
              starts_with("t22"), 
              contains("edu"), 
              contains("ses_sub")
              ), 
            t16_emo_wb_comp, t20_emo_wb_comp) %>% 
    select(t12_supp_pos, t12_supp_neg, t12_reap_comp, everything()) %>% 
    relocate(c(t12_gender, t12_age, t12_ses_salary_range), .after = last_col()) %>% 
    relocate(t12_overall_health, .after = t12_soc_ins_support_num) %>% 
    relocate(t14_overall_health, .after = t14_overall_life_eval) %>% 
    relocate(t16_overall_health, .after = t16_overall_life_eval) %>%
    relocate(t18_overall_health, .after = t18_soc_ins_support_num) %>% 
    relocate(t18_overall_life_eval, .before = t18_soc_emo_support_num) %>%
    relocate(t12_emo_wb_comp, .after = t12_overall_life_eval) %>% 
    relocate(t16_emo_wb_comp, .after = t16_overall_life_eval) %>% 
    relocate(t20_emo_wb_comp, .after = t20_overall_life_eval) 

df_cor_mat_er = 
    df_sub %>% 
    cor_mat() %>% 
    cor_mark_significant(., cutpoints = c(0, 0.001, 0.01, 0.05, .10, 1), 
                            symbols = c("***", "**", "*", ".", " "))

df_cor = df_sub %>% cor_mat() 

var_names = df_cor$rowname
var_names = 
    var_names %>% 
    str_replace("^t(\\d+)_", "20\\1 ") %>% 
    str_replace("supp_pos", "Suppression of positive emotions") %>%
    str_replace("supp_neg", "Suppression of negative emotions") %>%
    str_replace("reap_comp", "Reappraisal") %>%
    str_replace("overall_life_eval", "Cognitive well-being") %>%
    str_replace("overall_health", "Physical well-being") %>%
    str_replace("emo_wb_comp", "Affective well-being") %>%
    str_replace("soc_emo_support_num", "Emotional support") %>%
    str_replace("soc_ins_support_num", "Instrumental support") %>%
    str_replace("ses_salary_range", "Income") %>%
    str_replace("age", "Age") %>%
    str_replace("gender", "Gender")



df_cor_mat = df_cor %>% as.matrix() 
df_cor_mat = df_cor_mat[, -1]
df_cor_mat = round(as.numeric(df_cor_mat), 2)  # Flatten and round the matrix
df_cor_mat = matrix(df_cor_mat, nrow = nrow(df_cor))  # Reshape back to matrix form
df_cor_mat_lower = df_cor_mat
df_cor_mat_lower[upper.tri(df_cor_mat_lower, diag = T)] = ""
colnames(df_cor_mat_lower) = var_names
rownames(df_cor_mat_lower) = var_names
df_cor_mat_lower
df_cor_mat_lower_sub = df_cor_mat_lower[, c(1:3)]

# TODO
# P val cutpoints 
# r < .03 " "; .03 < r < .05 *; .05 < r < .06 **; .06 < r < .07 *** 

vec_mean = 
    df_sub %>% 
    summarize(across(everything(), \(x) mean(x, na.rm = T))) %>% 
    as.numeric() %>% round(2)

vec_sd = 
    df_sub %>% 
    summarize(across(everything(), \(x) sd(x, na.rm = T))) %>% 
    as.numeric() %>% round(2)

vec_min = 
    df_sub %>% 
    summarize(across(everything(), \(x) min(x, na.rm = T))) %>% 
    as.numeric() %>% round(2)

vec_max =
    df_sub %>% 
    summarize(across(everything(), \(x) max(x, na.rm = T))) %>% 
    as.numeric() %>% round(2)

vec_n = 
    df_sub %>% 
    summarize(across(everything(), function(x) sum(!is.na(x)))) %>% 
    as.numeric()

df_cor_mat_lower_sub = cbind(df_cor_mat_lower_sub, vec_mean, vec_sd, vec_min, vec_max, vec_n)
colnames(df_cor_mat_lower_sub)[4:8] = c("Mean", "SD", "Min", "Max", "Valid N")
df_cor_mat_lower_sub

df_cor_mat_lower_sub = as.data.frame(df_cor_mat_lower_sub) 

# Save to word -----
# ft = flextable(df_cor_mat_lower_sub)
# ft <- add_header_row(ft, )
# autofit(ft)

# doc <- read_docx() %>% 
#   body_add_flextable(ft) %>% 
#   body_add_par("Table generated from a matrix", style = "Normal")

# print(doc, target = "/Users/yuchenwei/Desktop/Academy/01 PhD/Northwestern/Research Projects/supp_temporal/analysis/z_org_results/out/cor_desc_mat.docx")

