# This code takes the cleaned data and produces the descriptive statistics and 
# correlation matrix for the variables of interest, including emotion regulation
# strategies, cognitive well-being, physical well-being, and affective 
# well-being. The results are saved in a Word document. 
# The implementation depends on the version of Word and permission setting 
# of your machine. If you simply want the results in terms of vaules, you don't 
# need to save it as a .docx file. 

# Libraries ------
library(tidyverse)
library(rstatix)
library(officer)
library(flextable)

# Load data ------
df = read_csv("sp1-clean/out/psdf_sub_merge_2012_2020_wide.csv")
df_sub = 
    df %>% 
    select(-c(1, 2, contains("ses_salary"))) %>% 
    select(t12_supp_pos, t12_supp_neg, t12_reap_comp, everything()) %>% 
    relocate(c(t12_gender, t12_age), .after = last_col()) %>% 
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
ft = flextable(df_cor_mat_lower_sub)

doc = read_docx() %>% 
  body_add_flextable(ft) %>% 
  body_add_par("Table generated from a matrix", style = "Normal")

# This is the descriptive table 
print(doc, target = "sp3-org_results/out/cor_desc_mat.docx")
