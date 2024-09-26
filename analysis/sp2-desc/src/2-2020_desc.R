# load libraries
library(tidyverse)
# load data
df_sub_psfd_2020 = read_csv("./analysis/sp1-clean/out/psdf_sub_2020.csv")
vec_colnames = colnames(df_sub_psfd_2020)

# Descriptives ----- 
## Gender, Age, Sub SES, Income, Edu ---- 
tib_gender = df_sub_psfd_2020 %>% summarize(gender_prop = mean(gender), gender_male = sum(gender), valid_n = sum(!is.na(gender)))
func_desc = function(df, var){
    out =  
        df %>% 
        summarize(mean = mean(get(var), na.rm = T), sd = sd(get(var), na.rm = T), min = min(get(var), na.rm = T), max = max(get(var), na.rm =T), valid_n = sum(!is.na(get(var)))) %>% 
        transmute(across(everything(), ~round(., 2), .names = str_c(var,"_{.col}")))
    return(out)
}

tib_age = func_desc(df_sub_psfd_2020, "age")
tib_ses_sub = func_desc(df_sub_psfd_2020, "ses_sub_ladder")
tib_ses_salary_range = func_desc(df_sub_psfd_2020, "ses_salary_range")
tib_ses_edu = func_desc(df_sub_psfd_2020, "ses_edu")

tib_supp_pos = func_desc(df_sub_psfd_2020, "supp_pos")
tib_supp_neg = func_desc(df_sub_psfd_2020, "supp_neg")
tib_reap = func_desc(df_sub_psfd_2020, "reap_comp")

tib_overall_life_eval = func_desc(df_sub_psfd_2020, "overall_life_eval")
tib_health = func_desc(df_sub_psfd_2020, "overall_health")
tib_health_affect = df_sub_psfd_2020 %>% summarize(health_affect = mean(health_affect_functioning, na.rm = T), yes = sum(health_affect_functioning, na.rm = T), valid_n = sum(!is.na(health_affect_functioning)))

tib_trust_taken_advan = df_sub_psfd_2020 %>% func_desc("trust_taken_advan")
tib_trust_no_care = df_sub_psfd_2020 %>% func_desc("trust_no_care")
tib_trust_collab = df_sub_psfd_2020 %>% func_desc("trust_collab")

tib_regret = func_desc(df_sub_psfd_2020, "regret_comp")

tib_emo_wb = func_desc(df_sub_psfd_2020, "emo_wb_comp")

list_desc = mget(c("tib_gender", "tib_age", 
                 "tib_ses_sub", "tib_ses_salary_range", "tib_ses_edu", 
                 "tib_supp_pos", "tib_supp_neg", "tib_reap",
                 "tib_overall_life_eval", "tib_health", "tib_health_affect",
                  "tib_trust_taken_advan", "tib_trust_no_care", "tib_trust_collab",
                 "tib_regret", "tib_emo_wb"))

list_desc %>% write_rds("./analysis/sp2-desc/out/1.2-2020_desc.rds")
df_sub_psfd_2020 = write_csv(df_sub_psfd_2020, "./analysis/sp2-desc/out/1.2-2020_desc.csv")

