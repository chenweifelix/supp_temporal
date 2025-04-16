rm(list = ls())
# Load libraries ------
library(tidyverse)
library(haven)
library(rstatix)

df_psfd_2014 = sjlabelled::read_spss("raw_data/psfd/rr2014/RR2014_v201607_spss.sav", encoding = "latin1") 
vec_colnames_psfd_2014 = colnames(df_psfd_2014)
df_psfd_2014 = sjlabelled::remove_all_labels(df_psfd_2014) %>% as_tibble()

df_psfd_2016 = sjlabelled::read_spss("raw_data/psfd/rr2016/RR2016_v201801_spss.sav", encoding = "latin1")
vec_colnames_psfd_2016 = colnames(df_psfd_2016)
df_psfd_2016 = sjlabelled::remove_all_labels(df_psfd_2016) %>% as_tibble()

df_psfd_2018 = sjlabelled::read_spss("raw_data/psfd/rr2018/RR2018_v201907_spss.sav", encoding = "latin1")
vec_colnames_psfd_2018 = colnames(df_psfd_2018)
df_psfd_2018 = sjlabelled::remove_all_labels(df_psfd_2018) %>% as_tibble()

df_psfd_2022 = read_csv("raw_data/psfd/rr2022/psfd_rr2022_v202403_csv.csv")
vec_colnames_psfd_2022 = colnames(df_psfd_2022)

# Recode salary value to range ----
func_recode_sal = function(df){
    out = 
    df %>% 
    mutate(ses_salary_range = 
           case_when(
            ses_salary_value == 0 ~ ses_salary_range, 
            ses_salary_value > 0 & ses_salary_value < 10000 ~ 2, 
            ses_salary_value >= 10000 & ses_salary_value < 20000 ~ 3,
            ses_salary_value >= 20000 & ses_salary_value < 30000 ~ 4,
            ses_salary_value >= 30000 & ses_salary_value < 40000 ~ 5,
            ses_salary_value >= 40000 & ses_salary_value < 50000 ~ 6,
            ses_salary_value >= 50000 & ses_salary_value < 60000 ~ 7,
            ses_salary_value >= 60000 & ses_salary_value < 70000 ~ 8,
            ses_salary_value >= 70000 & ses_salary_value < 80000 ~ 9,
            ses_salary_value >= 80000 & ses_salary_value < 90000 ~ 10,
            ses_salary_value >= 90000 & ses_salary_value < 100000 ~ 11,
            ses_salary_value >= 100000 & ses_salary_value < 110000 ~ 12,
            ses_salary_value >= 110000 & ses_salary_value < 120000 ~ 13,
            ses_salary_value >= 120000 & ses_salary_value < 130000 ~ 14,
            ses_salary_value >= 130000 & ses_salary_value < 140000 ~ 15,
            ses_salary_value >= 140000 & ses_salary_value < 150000 ~ 16,
            ses_salary_value >= 150000 & ses_salary_value < 160000 ~ 17,
            ses_salary_value >= 160000 & ses_salary_value < 170000 ~ 18,
            ses_salary_value >= 170000 & ses_salary_value < 180000 ~ 19,
            ses_salary_value >= 180000 & ses_salary_value < 190000 ~ 20,
            ses_salary_value >= 190000 & ses_salary_value < 200000 ~ 21,
            ses_salary_value >= 200000 & ses_salary_value < 300000 ~ 22,
            ses_salary_value >= 300000 ~ 23, 
            is.na(ses_salary_value) ~ ses_salary_range))
    return(out)
    }

# 2014 ------
list_var_replace_2014 = 
    list(
    # Basic info   
    x01 = "id_ind", 
    x01d = "id_house",
    x05 = "residence",

    # Life evaluation 
    a03a = "overall_happy",
    a03b = "overall_goodlife",

    # Heatlth evaluation 
    a04a = "overall_health",

    # salary
    a08a = "ses_salary_value",
    a08b = "ses_salary_range"
    )

var_id_replace = match(names(list_var_replace_2014), vec_colnames_psfd_2014)
vec_colnames_psfd_2014[var_id_replace] = unlist(list_var_replace_2014)
colnames(df_psfd_2014) = vec_colnames_psfd_2014

## Clearn ------
vec_num_var = df_psfd_2014 %>% select(contains("id"), contains("overall"), contains("ses")) %>% colnames()
df_psfd_2014 = df_psfd_2014 %>% mutate(across(vec_num_var, \(x) as.numeric(as.character(x))))

df_psfd_2014 %>% select(all_of(vec_num_var)) %>% summary
df_psfd_2014 %>% select(ses_salary_value) %>% filter(ses_salary_value > 5000000) %>% table
df_psfd_2014 = 
    df_psfd_2014 %>% 
    mutate(across(c(overall_goodlife), \(x) ifelse(x > 7, NA_real_, x))) %>% 
    mutate(ses_salary_value = ifelse(ses_salary_value %in% c(9999991:9999999), NA_real_, ses_salary_value)) %>% 
    mutate(ses_salary_range = ifelse(ses_salary_range >= 24, NA_real_, ses_salary_range)) 
df_psfd_2014 = func_recode_sal(df_psfd_2014)

df_psfd_2014 %>% select(all_of(vec_num_var)) %>% summary

# df_psfd_2014 %>% select(overall_happy, overall_goodlife) %>% cor_test()
df_psfd_2014 = 
    df_psfd_2014 %>% 
    mutate(overall_life_eval = rowMeans(select(., overall_happy, overall_goodlife), na.rm = T), 
           overall_health = 6 - overall_health) 

# 2016 ------
list_var_replace_2016 = 
    list(
    # Basic info   
    x01 = "id_ind", 
    x01d = "id_house",
    x05 = "residence",
    # Life evaluation 
    a03a = "overall_happy",
    a03b = "overall_goodlife",

    # Heatlth evaluation 
    a04a = "overall_health",

    e03z01 = "emo_happy", e03z02 = "emo_secure", e03z03 = "emo_nervous", 
    e03z04 = "emo_worry", e03z05 = "emo_difficult", e03z06 = "emo_depressed",
    e03z07 = "emo_down", e03z08 = "emo_pom", e03z09 = "emo_peace",
    e03z10 = "emo_no_appetite", e03z11 = "emo_sleepless", e03z12 = "emo_lonely",
    e03z13 = "emo_unfriendly", e03z14 = "emo_dislike",

    # salary 
    a09a01 = "ses_salary_value",
    a09a02 = "ses_salary_range"
    )

var_id_replace = match(names(list_var_replace_2016), vec_colnames_psfd_2016)
vec_colnames_psfd_2016[var_id_replace] = unname(unlist(list_var_replace_2016))
colnames(df_psfd_2016) = vec_colnames_psfd_2016

## Clean -----
vec_num_var = df_psfd_2016 %>% select(contains("id"), contains("overall"), contains("emo"), contains("ses")) %>% colnames()
df_psfd_2016 = df_psfd_2016 %>% mutate(across(vec_num_var, \(x) as.numeric(as.character(x))))

df_psfd_2016 %>% select(all_of(vec_num_var)) %>% summary

df_psfd_2016 = 
    df_psfd_2016 %>% 
    mutate(across(c(overall_goodlife), \(x) ifelse(x > 7, NA_real_, x))) %>% 
    mutate(across(overall_health, \(x) ifelse(x > 5, NA_real_, x)), overall_health = 6 - overall_health) %>% 
    mutate(across(starts_with("emo_"), \(x) ifelse(x > 6 , NA_real_, 7 - x))) %>% 
    mutate(ses_salary_value = ifelse(ses_salary_value %in% c(9999991:9999999), NA_real_, ses_salary_value)) %>% 
    mutate(ses_salary_range = ifelse(ses_salary_range >= 24, NA_real_, ses_salary_range)) 
df_psfd_2016 = func_recode_sal(df_psfd_2016)

df_psfd_2016 %>% select(all_of(vec_num_var)) %>% summary

df_emo = df_psfd_2016 %>% select(starts_with("emo_"))
out_alpha = df_emo %>% psych::alpha(., check.keys = T)

vec_neg_emo = unlist(out_alpha$keys) %>% str_subset("^emo")
vec_pos_emo = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_psfd_2016 = 
    df_psfd_2016 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 7-x, .names = str_c("r_", "{.col}"))) %>%  
    mutate(emo_wb_comp = rowMeans(select(., all_of(str_c("r_", vec_neg_emo)), all_of(vec_pos_emo)), na.rm = T)) 

df_psfd_2016 %>% select(overall_happy, overall_goodlife) %>% cor_test()
df_psfd_2016 = df_psfd_2016 %>% mutate(overall_life_eval = rowMeans(select(., overall_happy, overall_goodlife), na.rm = T)) 

# 2018 ------
list_var_replace_2018 = 
    list(
    # Basic info   
    x01 = "id_ind", 
    x01d = "id_house",
    x05 = "residence",

    # Life evaluation 
    a03c = "overall_happy",
    a03d = "overall_goodlife",

    # Heatlth evaluation 
    a04a = "overall_health",

    e03c01 = "soc_emo_support_bin", 
    e03c02 = "soc_emo_support_num",
    e03d01 = "soc_ins_support_bin",
    e03d02 = "soc_ins_support_num", 

    # salary
    a09a01 = "ses_salary_value",
    a09a02 = "ses_salary_range"
    )

var_id_replace = match(names(list_var_replace_2018), vec_colnames_psfd_2018)
vec_colnames_psfd_2018[var_id_replace] = unname(unlist(list_var_replace_2018))
colnames(df_psfd_2018) = vec_colnames_psfd_2018

## Clean -----
vec_num_var = df_psfd_2018 %>% select(contains("id"), contains("overall"), contains("soc"), contains("ses")) %>% colnames()
df_psfd_2018 = df_psfd_2018 %>% mutate(across(vec_num_var, \(x) as.numeric(as.character(x))))

df_psfd_2018 = 
    df_psfd_2018 %>% 
    mutate(across(c(overall_happy, overall_goodlife), \(x) ifelse(x > 7, NA_real_, x))) %>% 
    mutate(across(overall_health, \(x) ifelse(x > 5, NA_real_, x))) %>% 
    mutate(across(ends_with("_bin"), \(x) ifelse(x > 2, NA_real_, x))) %>% 
    mutate(across(ends_with("_num"), \(x) ifelse(x > 900, NA_real_, x))) %>% 
    mutate(ses_salary_value = ifelse(ses_salary_value %in% c(9999991:9999999), NA_real_, ses_salary_value)) %>% 
    mutate(ses_salary_range = ifelse(ses_salary_range >= 24, NA_real_, ses_salary_range)) 
df_psfd_2018 = func_recode_sal(df_psfd_2018)

df_psfd_2018 %>% select(all_of(vec_num_var)) %>% summary

df_psfd_2018 %>% select(overall_happy, overall_goodlife) %>% cor_test()
df_psfd_2018 = 
    df_psfd_2018 %>% 
    mutate(overall_life_eval = rowMeans(select(., overall_happy, overall_goodlife), na.rm = T), 
           overall_health = 6 - overall_health) 

# 2022 ------
list_var_replace_2022 = 
    list(
    # Basic info   
    x01 = "id_ind", 
    x01d = "id_house",
    x05 = "residence",
    # Life evaluation 
    a06 = "overall_happy",
    a09 = "overall_goodlife",

    # Heatlth evaluation 
    a11 = "overall_health",

    m02z01 = "emo_nervous", m02z02 = "emo_difficult", m02z03 = "emo_worry", 
    m02z04 = "emo_secure", m02z05 = "emo_stable", m02z06 = "emo_content",
    m02z07 = "emo_depressed", m02z08 = "emo_down", m02z09 = "emo_sleepless",
    m02z10 = "emo_lonely", 

    # Social integration / loneliness
    m01z01 = "lone_1_rely",
    m01z02 = "lone_2_empty",
    m01z03 = "lone_3_accompany",
    m01z04 = "lone_4_trust",
    m01z05 = "lone_5_exclude",
    m01z06 = "lone_6_close"
    )

var_id_replace = match(names(list_var_replace_2022), vec_colnames_psfd_2022)
vec_colnames_psfd_2022[var_id_replace] = unname(unlist(list_var_replace_2022))
colnames(df_psfd_2022) = vec_colnames_psfd_2022

## Clean -----
vec_num_var = df_psfd_2022 %>% select(contains("id"), contains("overall"), contains("emo"), contains("lone")) %>% colnames()
df_psfd_2022 = df_psfd_2022 %>% mutate(across(vec_num_var, \(x) as.numeric(as.character(x))))

df_psfd_2022 %>% select(all_of(vec_num_var)) %>% summary

df_psfd_2022 = 
    df_psfd_2022 %>% 
    mutate(across(all_of(vec_num_var), \(x) ifelse(x < 1, NA_real_, x))) %>% 
    mutate(across(c(overall_happy, overall_goodlife), \(x) ifelse(x > 7, NA_real_, x))) %>% 
    mutate(across(overall_health, \(x) ifelse(x > 5, NA_real_, x))) %>% 
    mutate(across(starts_with("lone_"), \(x) ifelse(x > 5 , NA_real_, x)))

df_psfd_2022 %>% select(all_of(vec_num_var)) %>% summary

df_emo = df_psfd_2022 %>% select(starts_with("emo_"))
out_alpha = df_emo %>% psych::alpha(., check.keys = T)

vec_neg_emo = unlist(out_alpha$keys) %>% str_subset("^emo")
vec_pos_emo = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_psfd_2022 = 
    df_psfd_2022 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 5-x, .names = str_c("r_", "{.col}"))) %>%  
    mutate(emo_wb_comp = rowMeans(select(., all_of(str_c("r_", vec_neg_emo)), all_of(vec_pos_emo)), na.rm = T)) 

out_alpha = df_psfd_2022 %>% select(starts_with("lone_")) %>% psych::alpha(., check.keys = T)
vec_lone_r = unlist(out_alpha$keys) %>% str_subset("^lone")
vec_lone = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_psfd_2022 = 
    df_psfd_2022 %>% 
    mutate(across(all_of(vec_lone_r), \(x) 6-x, .names = str_c("r_", "{.col}")))%>% 
    mutate(lone_comp = rowMeans(select(., all_of(str_c("r_", vec_lone_r)), all_of(vec_lone)), na.rm = T))

df_psfd_2022 %>% select(overall_happy, overall_goodlife) %>% cor_test()
df_psfd_2022 = 
    df_psfd_2022 %>% 
    mutate(overall_life_eval = rowMeans(select(., overall_happy, overall_goodlife), na.rm = T), 
           overall_health = 6 - overall_health) 

# Reduce data dimension ----
df_sub_psfd_2014 = 
    df_psfd_2014 %>% 
    select(starts_with("id"), all_of(unname(unlist(list_var_replace_2014))), contains("comp"), overall_life_eval)

df_sub_psfd_2016 = 
    df_psfd_2016 %>% 
    select(starts_with("id"), all_of(unname(unlist(list_var_replace_2016))), contains("comp"), overall_life_eval)

df_sub_psfd_2018 = 
    df_psfd_2018 %>% 
    select(starts_with("id"), all_of(unname(unlist(list_var_replace_2018))), contains("comp"), overall_life_eval)

df_sub_psfd_2022 = 
    df_psfd_2022 %>% 
    select(starts_with("id"), all_of(unname(unlist(list_var_replace_2022))), contains("comp"), overall_life_eval)

# Save -----    
df_sub_psfd_2014 %>% write_csv("./analysis/sp1-clean/out/psdf_sub_2014.csv")
df_sub_psfd_2016 %>% write_csv("./analysis/sp1-clean/out/psdf_sub_2016.csv")
df_sub_psfd_2018 %>% write_csv("./analysis/sp1-clean/out/psdf_sub_2018.csv")
df_sub_psfd_2022 %>% write_csv("./analysis/sp1-clean/out/psdf_sub_2022.csv")


# Archive -----------

# Merge format -----

## Long ---- 
df_sub_merge_long = 
    bind_rows(
    df_sub_psfd_2014 %>% mutate(wave = "2014", .before = 1), 
    df_sub_psfd_2016 %>% mutate(wave = "2016", .before = 1),
    df_sub_psfd_2018 %>% mutate(wave = "2018", .before = 1),
    df_sub_psfd_2022 %>% mutate(wave = "2022", .before = 1)) 

## Save long -----
df_sub_merge_long %>% write_csv("./analysis/sp1-clean/out/psdf_sub_merge_other_years_long.csv")

