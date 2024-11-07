# load libraries
library(tidyverse)
# load data
df_sub_psfd_2012 = read_csv("./analysis/sp1-clean/out/psdf_sub_2012.csv")
vec_colnames = colnames(df_sub_psfd_2012)

# Descriptives ----- 
## Gender, Age, Sub SES, Income, Edu ---- 
tib_gender = df_sub_psfd_2012 %>% summarize(gender_prop = mean(gender), gender_male = sum(gender), valid_n = sum(!is.na(gender)))
func_desc = function(df, var){
    out =  
        df %>% 
        summarize(mean = mean(get(var), na.rm = T), sd = sd(get(var), na.rm = T), min = min(get(var), na.rm = T), max = max(get(var), na.rm =T), valid_n = sum(!is.na(get(var)))) %>% 
        transmute(across(everything(), ~round(., 2), .names = str_c(var,"_{.col}")))
    return(out)
}

tib_age = func_desc(df_sub_psfd_2012, "age")
tib_ses_sub = func_desc(df_sub_psfd_2012, "ses_sub")
tib_ses_salary_range = func_desc(df_sub_psfd_2012, "ses_salary_range")
df_sub_psfd_2012$ses_salary_range %>% median(na.rm = T)
tib_ses_edu = func_desc(df_sub_psfd_2012, "ses_edu")

tib_supp_pos = func_desc(df_sub_psfd_2012, "supp_pos")
tib_supp_neg = func_desc(df_sub_psfd_2012, "supp_neg")
tib_reap = func_desc(df_sub_psfd_2012, "reap_comp")

tib_overall_life_eval = func_desc(df_sub_psfd_2012, "overall_life_eval")
tib_health = func_desc(df_sub_psfd_2012, "overall_health")
tib_health_affect = df_sub_psfd_2012 %>% summarize(health_affect = mean(health_affect_functioning, na.rm = T), yes = sum(health_affect_functioning, na.rm = T), valid_n = sum(!is.na(health_affect_functioning)))

tib_soc_emo_support_bin = df_sub_psfd_2012 %>% summarize(soc_emo_support_bin_prop = mean(soc_emo_support_bin, na.rm = T), yes = sum(soc_emo_support_bin, na.rm = T), valid_n = sum(!is.na(soc_emo_support_bin)))
tib_soc_emo_support_num = func_desc(df_sub_psfd_2012, "soc_emo_support_num")
tib_soc_ins_support_bin = df_sub_psfd_2012 %>% summarize(soc_ins_support_bin_prop = mean(soc_ins_support_bin, na.rm = T), yes = sum(soc_ins_support_bin, na.rm = T), valid_n = sum(!is.na(soc_ins_support_bin)))
tib_soc_ins_support_num = func_desc(df_sub_psfd_2012, "soc_ins_support_num")
df_sub_psfd_2012 %>% select(soc_emo_support_num, soc_ins_support_num) %>% cor_test()

tib_trust_taken_advan = df_sub_psfd_2012 %>% func_desc("trust_taken_advan")
tib_trust_no_care = df_sub_psfd_2012 %>% func_desc("trust_no_care")
tib_trust_collab = df_sub_psfd_2012 %>% func_desc("trust_collab")

tib_regret = func_desc(df_sub_psfd_2012, "regret_comp")
tib_emo_wb = func_desc(df_sub_psfd_2012, "emo_wb_comp")

list_desc = mget(c("tib_gender", "tib_age", 
                 "tib_ses_sub", "tib_ses_salary_range", "tib_ses_edu", 
                 "tib_supp_pos", "tib_supp_neg", "tib_reap",
                 "tib_overall_life_eval", "tib_health", "tib_health_affect",
                 "tib_soc_emo_support_bin", "tib_soc_emo_support_num", 
                  "tib_soc_ins_support_bin", "tib_soc_ins_support_num",
                  "tib_trust_taken_advan", "tib_trust_no_care", "tib_trust_collab",
                 "tib_regret", "tib_emo_wb"))

list_desc %>% write_rds("./analysis/sp2-desc/out/1.2-2012_desc.rds")
df_sub_psfd_2012 = write_csv(df_sub_psfd_2012, "./analysis/sp2-desc/out/1.2-2012_desc.csv")

