# Load libraries ----------
rm(list = ls())
library(tidyverse)
library(haven)
library(rstatix)
library(dotenv)
load_dot_env(file = ".env")
RAW_DATA_PATH = Sys.getenv("RAW_DATA_PATH")

df_psfd_2012 = sjlabelled::read_spss(paste0(RAW_DATA_PATH, "/rr2012/rr2012_v201605_spss.sav"), encoding = "latin1") 
vec_colnames_psfd_2012 = colnames(df_psfd_2012)
df_psfd_2012 = sjlabelled::remove_all_labels(df_psfd_2012) %>% as_tibble()

df_psfd_2014 = sjlabelled::read_spss(paste0(RAW_DATA_PATH, "/rr2014/RR2014_v201607_spss.sav"), encoding = "latin1") 
vec_colnames_psfd_2014 = colnames(df_psfd_2014)
df_psfd_2014 = sjlabelled::remove_all_labels(df_psfd_2014) %>% as_tibble()

df_psfd_2016 = sjlabelled::read_spss(paste0(RAW_DATA_PATH, "/rr2016/RR2016_v201801_spss.sav"), encoding = "latin1")
vec_colnames_psfd_2016 = colnames(df_psfd_2016)
df_psfd_2016 = sjlabelled::remove_all_labels(df_psfd_2016) %>% as_tibble()

df_psfd_2018 = sjlabelled::read_spss(paste0(RAW_DATA_PATH, "/rr2018/RR2018_v201907_spss.sav"), encoding = "latin1")
vec_colnames_psfd_2018 = colnames(df_psfd_2018)
df_psfd_2018 = sjlabelled::remove_all_labels(df_psfd_2018) %>% as_tibble()

df_psfd_2020 = read_csv(paste0(RAW_DATA_PATH, "/rr2020/psfd_rr2020_v202208_csv.csv"))
vec_colnames_psfd_2020 = colnames(df_psfd_2020)

# Recode salary value to range -------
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

# 2012 ------
list_var_replace_2012 = 
    list(
    # Basic info   
    x01 = "id_ind", 
    x01d = "id_house",
    a01 = "gender",
    a02a02 = "age",   
    a02a01 = "birth_year",
    
    # ER 
    c02f = "supp_neg",
    c02b = "supp_pos",
    c02d = "reap_upreg_pos",
    c02g = "reap_downreg_neg",
    c02e = "reap_gen", 

    # Life evaluation 
    a03a = "overall_happy",
    a03b = "overall_goodlife",

    # Heatlth evaluation 
    a04a = "overall_health",

    # Emo experiences
    c01a = "emo_nervous", c01b = "emo_satis", c01c = "emo_pom", 
    c01d = "emo_steady", c01e = "emo_difficult", c01f = "emo_worry", 
    c01g = "emo_happy", c01h = "emo_trouble", c01i = "emo_inconfident", 
    c01j = "emo_secure", c01k = "emo_unable", c01l = "emo_content", 
    c01m = "emo_stuck", c01n = "emo_stable", c01o = "emo_anxious",

    # SES 
    a10a = "ses_salary_value",
    a10b = "ses_salary_range"
    )

var_id_replace = match(names(list_var_replace_2012), vec_colnames_psfd_2012)
vec_colnames_psfd_2012[var_id_replace] = unlist(list_var_replace_2012)
colnames(df_psfd_2012) = vec_colnames_psfd_2012

## Clean -----
age_2012 = 
    df_psfd_2012 %>% 
    select(id_ind, birth_year, age) %>% 
    mutate(interview_year = 2012) %>% 
    mutate(birth_year = ifelse(birth_year == 96, NA_real_, birth_year + 1911)) %>% 
    mutate(age_2012 = ifelse(is.na(birth_year), age, as.numeric(interview_year - birth_year))) %>%
    mutate(age_2012 = ifelse(age_2012 == 96, NA_real_, age_2012)) %>%
    pull(age_2012) 

df_psfd_2012$age = age_2012

vec_num_var = df_psfd_2012 %>% select(contains("id"), contains("overall"), contains("ses"), contains("emo"), starts_with("supp"), starts_with("reap")) %>% colnames()
df_psfd_2012 = df_psfd_2012 %>% mutate(across(vec_num_var, \(x) as.numeric(as.character(x))))

df_psfd_2012 = 
    df_psfd_2012 %>% 
    mutate(across(c(overall_happy, overall_goodlife), \(x) ifelse(x > 7, NA_real_, x))) %>% 
    mutate(ses_salary_value = ifelse(ses_salary_value %in% c(9999991:9999999), NA_real_, ses_salary_value)) %>% 
    mutate(ses_salary_range = ifelse(ses_salary_range >= 24, NA_real_, ses_salary_range)) %>% 
    mutate(across(c(supp_pos, supp_neg,reap_upreg_pos,reap_downreg_neg, reap_gen), \(x) ifelse(x > 7, NA_real_, x))) %>% 
    mutate(reap_comp = rowMeans(select(., reap_upreg_pos, reap_downreg_neg, reap_gen), na.rm = T))  %>% 
    mutate(across(starts_with("emo_"), \(x) ifelse(x > 4, NA_real_, x))) 

# Correlation and alpha for emotion regulation 
df_psfd_2012 %>% select(supp_neg, supp_pos) %>% cor_test()
df_psfd_2012 %>% select(reap_upreg_pos, reap_downreg_neg, reap_gen) %>% psych::alpha()

df_psfd_2012 = func_recode_sal(df_psfd_2012)

df_psfd_2012 = 
    df_psfd_2012 %>% 
    mutate(overall_life_eval = rowMeans(select(., overall_happy, overall_goodlife), na.rm = T), 
           overall_health = 6 - overall_health) 

df_emo = df_psfd_2012 %>% select(starts_with("emo_"))
out_alpha = df_emo %>% psych::alpha(., check.keys = T)

vec_neg_emo = unlist(out_alpha$keys) %>% str_subset("^emo")
vec_pos_emo = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_psfd_2012 = 
    df_psfd_2012 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 5-x, .names = str_c("r_", "{.col}")))%>% 
    mutate(emo_wb_comp = rowMeans(select(., all_of(str_c("r_", vec_neg_emo)), all_of(vec_pos_emo)), na.rm = T)) 

# 2014 ------
list_var_replace_2014 = 
    list(
    # Basic info   
    x01 = "id_ind", 
    x01d = "id_house",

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

## Clean ------
vec_num_var = df_psfd_2014 %>% select(contains("id"), contains("overall"), contains("ses")) %>% colnames()
df_psfd_2014 = df_psfd_2014 %>% mutate(across(vec_num_var, \(x) as.numeric(as.character(x))))

df_psfd_2014 = 
    df_psfd_2014 %>% 
    mutate(across(c(overall_goodlife), \(x) ifelse(x > 7, NA_real_, x))) %>%  # No missing values in overall_happy
    mutate(ses_salary_value = ifelse(ses_salary_value %in% c(9999991:9999999), NA_real_, ses_salary_value)) %>% 
    mutate(ses_salary_range = ifelse(ses_salary_range >= 24, NA_real_, ses_salary_range)) 
df_psfd_2014 = func_recode_sal(df_psfd_2014)

df_psfd_2014 %>% select(overall_happy, overall_goodlife) %>% cor_test()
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

df_psfd_2016 = 
    df_psfd_2016 %>% 
    mutate(across(c(overall_goodlife), \(x) ifelse(x > 7, NA_real_, x))) %>% 
    mutate(across(overall_health, \(x) ifelse(x > 5, NA_real_, x)), overall_health = 6 - overall_health) %>% 
    mutate(across(starts_with("emo_"), \(x) ifelse(x > 6 , NA_real_, 7 - x))) %>% 
    mutate(ses_salary_value = ifelse(ses_salary_value %in% c(9999991:9999999), NA_real_, ses_salary_value)) %>% 
    mutate(ses_salary_range = ifelse(ses_salary_range >= 24, NA_real_, ses_salary_range)) 
df_psfd_2016 = func_recode_sal(df_psfd_2016)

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

    # Life evaluation 
    a03c = "overall_happy",
    a03d = "overall_goodlife",

    # Heatlth evaluation 
    a04a = "overall_health",

    # salary
    a09a01 = "ses_salary_value",
    a09a02 = "ses_salary_range"
    )

var_id_replace = match(names(list_var_replace_2018), vec_colnames_psfd_2018)
vec_colnames_psfd_2018[var_id_replace] = unname(unlist(list_var_replace_2018))
colnames(df_psfd_2018) = vec_colnames_psfd_2018

## Clean -----
vec_num_var = df_psfd_2018 %>% select(contains("id"), contains("overall"), contains("ses")) %>% colnames()
df_psfd_2018 = df_psfd_2018 %>% mutate(across(vec_num_var, \(x) as.numeric(as.character(x))))

df_psfd_2018 = 
    df_psfd_2018 %>% 
    mutate(across(c(overall_happy, overall_goodlife), \(x) ifelse(x > 7, NA_real_, x))) %>% 
    mutate(across(overall_health, \(x) ifelse(x > 5, NA_real_, x))) %>% 
    mutate(ses_salary_value = ifelse(ses_salary_value %in% c(9999991:9999999), NA_real_, ses_salary_value)) %>% 
    mutate(ses_salary_range = ifelse(ses_salary_range >= 24, NA_real_, ses_salary_range)) 
df_psfd_2018 = func_recode_sal(df_psfd_2018)

df_psfd_2018 %>% select(overall_happy, overall_goodlife) %>% cor_test()
df_psfd_2018 = 
    df_psfd_2018 %>% 
    mutate(overall_life_eval = rowMeans(select(., overall_happy, overall_goodlife), na.rm = T), 
           overall_health = 6 - overall_health) 

# 2020 ------
list_var_replace_2020 = 
    list(
    # Basic info     
    x01 = "id_ind",
    x01d = "id_house",  
    x02 = "interview_year",
    x03z01 = "interview_month",
    a02a = "birth_year",   
    a02b = "birth_month", 

    # Life evaluation 
    w01a = "overall_happy",
    w01c = "overall_goodlife",

    # Heatlth evaluation 
    w01e = "overall_health",

    # Emo experiences
    h03a = "emo_nervous", h03b = "emo_satis", h03c = "emo_pom", 
    h03d = "emo_steady", h03e = "emo_difficult", h03f = "emo_worry", 
    h03g = "emo_happy", h03h = "emo_trouble", h03i = "emo_inconfident", 
    h03j = "emo_secure", h03k = "emo_unable", h03l = "emo_content", 
    h03m = "emo_stuck", h03n = "emo_stable", h03o = "emo_anxious",

    # SES 
    w06a = "ses_salary_value",
    w06b = "ses_salary_range"
    )

var_id_replace = match(names(list_var_replace_2020), vec_colnames_psfd_2020)
vec_colnames_psfd_2020[var_id_replace] = unname(unlist(list_var_replace_2020))
colnames(df_psfd_2020) = vec_colnames_psfd_2020

## Clean -----
age_2020 = 
    df_psfd_2020 %>% 
    select(starts_with("interview"), starts_with("birth")) %>% 
    mutate(birth_year = birth_year + 1911) %>% 
    mutate(interview_data = as.Date(paste0(interview_year, "-", interview_month, "-01")), 
           birth_data = as.Date(paste0(birth_year, "-", birth_month, "-01"))) %>% 
    mutate(age = as.numeric(difftime(interview_data, birth_data, units = "weeks")/52.25)) %>% 
    mutate(age = round(age)) %>% 
    pull(age)
df_psfd_2020$age = age_2020

vec_num_var = df_psfd_2020 %>% select(contains("id"), contains("overall"), contains("ses"), contains("emo")) %>% colnames()
df_psfd_2020 = df_psfd_2020 %>% mutate(across(vec_num_var, \(x) as.numeric(as.character(x))))

df_psfd_2020 = 
    df_psfd_2020 %>% 
    mutate(across(c(overall_happy, overall_goodlife), \(x) ifelse(x > 7, NA_real_, x))) %>% 
    mutate(ses_salary_value = ifelse(ses_salary_value %in% c(9999991:9999999), NA_real_, ses_salary_value)) %>% 
    mutate(ses_salary_range = ifelse(ses_salary_range >= 24, NA_real_, ses_salary_range)) 

df_psfd_2020 = func_recode_sal(df_psfd_2020)

df_psfd_2020 = 
    df_psfd_2020 %>% 
    mutate(overall_life_eval = rowMeans(select(., overall_happy, overall_goodlife), na.rm = T), 
           overall_health = 6 - overall_health) %>% 
    mutate(across(starts_with("emo_"), \(x) ifelse(x > 4, NA_real_, x))) 

df_emo = df_psfd_2020 %>% select(starts_with("emo_"))
out_alpha = df_emo %>% psych::alpha(., check.keys = T)
vec_neg_emo = unlist(out_alpha$keys) %>% str_subset("^emo")
vec_pos_emo = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_psfd_2020 = 
    df_psfd_2020 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 5-x, .names = str_c("r_", "{.col}")))%>% 
    mutate(emo_wb_comp = rowMeans(select(., all_of(str_c("r_", vec_neg_emo)), all_of(vec_pos_emo)), na.rm = T)) 

# Reduce data dimension ----
df_sub_psfd_2012 = 
    df_psfd_2012 %>% 
    select(starts_with("id"),contains("cohort"), all_of(unname(unlist(list_var_replace_2012))), contains("comp"), overall_life_eval)

df_sub_psfd_2014 = 
    df_psfd_2014 %>% 
    select(starts_with("id"), all_of(unname(unlist(list_var_replace_2014))), contains("comp"), overall_life_eval)

df_sub_psfd_2016 = 
    df_psfd_2016 %>% 
    select(starts_with("id"), all_of(unname(unlist(list_var_replace_2016))), contains("comp"), overall_life_eval)

df_sub_psfd_2018 = 
    df_psfd_2018 %>% 
    select(starts_with("id"), all_of(unname(unlist(list_var_replace_2018))), contains("comp"), overall_life_eval)

df_sub_psfd_2020 = 
    df_psfd_2020 %>% 
    select(starts_with("id"),contains("cohort"), age, all_of(unname(unlist(list_var_replace_2020))), contains("comp"), overall_life_eval)

# Check emotional well-being validity 
df_psfd_2012 %>% select(emo_wb_comp, overall_life_eval, overall_health) %>% cor_mat() %>% cor_mark_significant()
df_psfd_2016 %>% select(emo_wb_comp, overall_life_eval, overall_health) %>% cor_mat() %>% cor_mark_significant()
df_psfd_2020 %>% select(emo_wb_comp, overall_life_eval, overall_health) %>% cor_mat() %>% cor_mark_significant()

# Merge format -----
## Long ---- 
df_sub_merge_long = 
    bind_rows(
    df_sub_psfd_2012 %>% mutate(wave = "2012", .before = 1), 
    df_sub_psfd_2014 %>% mutate(wave = "2014", .before = 1), 
    df_sub_psfd_2016 %>% mutate(wave = "2016", .before = 1),
    df_sub_psfd_2018 %>% mutate(wave = "2018", .before = 1),
    df_sub_psfd_2020 %>% mutate(wave = "2020", .before = 1)
    ) 

df_sub_merge_long %>% summary

df_sub_merge_long = 
    df_sub_merge_long %>%  
    mutate(gender = ifelse(gender == 1, 1, 0)) 

## Save long -----

df_sub_merge_long %>% write_csv("sp1-clean/out/psdf_sub_merge_long.csv")

## Save wide ---- 

# Wide formate -----
vec_dvs = c("overall_life_eval", "overall_health", "emo_wb_comp")
vec_ivs = c("supp_pos", "supp_neg", "reap_comp")

df_sub_psfd_2012_small = df_sub_psfd_2012 %>% select(id_ind, id_house, all_of(vec_dvs), all_of(vec_ivs), gender, age, ses_salary_range) 
colnames(df_sub_psfd_2012_small)[3:ncol(df_sub_psfd_2012_small)] = str_c("t12_", colnames(df_sub_psfd_2012_small)[3:ncol(df_sub_psfd_2012_small)])

df_sub_psfd_2014_small = df_sub_psfd_2014 %>% select(id_ind, id_house, all_of(vec_dvs[-3]), ses_salary_range) 
colnames(df_sub_psfd_2014_small)[3:ncol(df_sub_psfd_2014_small)] = str_c("t14_", colnames(df_sub_psfd_2014_small)[3:ncol(df_sub_psfd_2014_small)])

df_sub_psfd_2016_small = df_sub_psfd_2016 %>% select(id_ind, id_house, all_of(vec_dvs), ses_salary_range) 
colnames(df_sub_psfd_2016_small)[3:ncol(df_sub_psfd_2016_small)] = str_c("t16_", colnames(df_sub_psfd_2016_small)[3:ncol(df_sub_psfd_2016_small)])

df_sub_psfd_2018_small = df_sub_psfd_2018 %>% select(id_ind, id_house, all_of(vec_dvs[-3]), ses_salary_range) 
colnames(df_sub_psfd_2018_small)[3:ncol(df_sub_psfd_2018_small)] = str_c("t18_", colnames(df_sub_psfd_2018_small)[3:ncol(df_sub_psfd_2018_small)])

df_sub_psfd_2020_small = df_sub_psfd_2020 %>% select(id_ind, id_house, all_of(vec_dvs), ses_salary_range)
colnames(df_sub_psfd_2020_small)[3:ncol(df_sub_psfd_2020_small)] = str_c("t20_", colnames(df_sub_psfd_2020_small)[3:ncol(df_sub_psfd_2020_small)])

df_sub_psfd_wide = 
    df_sub_psfd_2012_small %>% 
    left_join(df_sub_psfd_2014_small, by = c("id_ind", "id_house")) %>% 
    left_join(df_sub_psfd_2016_small, by = c("id_ind", "id_house")) %>% 
    left_join(df_sub_psfd_2018_small, by = c("id_ind", "id_house")) %>% 
    left_join(df_sub_psfd_2020_small, by = c("id_ind", "id_house")) 

df_sub_psfd_wide %>% select(contains("overall_life_eval")) %>% cor_mat() %>% cor_mark_significant()

df_sub_psfd_wide %>% select(contains("emo_wb")) %>% cor_mat() %>% cor_mark_significant()

df_sub_psfd_wide %>% 
    select(contains("range")) %>% 
    summarize(across(everything(), \(x) sd(x, na.rm = T)))

df_sub_psfd_wide = df_sub_psfd_wide %>% mutate(income_mean = rowMeans(select(., contains("salary_range")), na.rm = TRUE)) 

df_sub_psfd_wide %>% write_csv("sp1-clean/out/psdf_sub_merge_2012_2020_wide.csv")
