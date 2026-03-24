####
# 2024-09-06: Rename vars and merge the 2012 and 2020 PSFD data
####

rm(list = ls())
# Load libraries ------
library(tidyverse)
library(haven)
library(rstatix)

df_psfd_2012 = sjlabelled::read_spss("raw_data/psfd/rr2012/rr2012_v201605_spss.sav", encoding = "latin1") 
vec_colnames_psfd_2012 = colnames(df_psfd_2012)
df_psfd_2012 = sjlabelled::remove_all_labels(df_psfd_2012) %>% as_tibble()
df_psfd_2020 = read_csv("raw_data/psfd/rr2020/psfd_rr2020_v202208_csv.csv")
vec_colnames_psfd_2020 = colnames(df_psfd_2020)
# 2012 ------
list_var_replace_2012 = 
    list(
    # Basic info   
    x01 = "id_ind", 
    x01a = "sample_src", 
    x01b = "age_cohort",
    x01d = "id_house",
    x01e = "id_child",
    x05 = "residence",
    a01 = "gender",
    a02a01 = "birth_year",
    a02a02 = "age",   
    a05 = "have_job",
    a07b = "retire_1", # 自願退休 = 3 
    a07c = "retire_2", # 屆齡退休 = 3
    
    # ER 
    c02f = "supp_neg",
    c02b = "supp_pos",
    c02a = "supp_gen",
    c02d = "reap_upreg_pos",
    c02g = "reap_downreg_neg",
    c02c = "calm_down",
    c02e = "reap_gen", 

    # Life evaluation 
    a03a = "overall_happy",
    a03b = "overall_goodlife",

    # Heatlth evaluation 
    a04a = "overall_health",
    a04b = "health_compare",
    a04c = "health_affect_functioning",

    # Emo experiences
    c01a = "emo_nervous", c01b = "emo_satis", c01c = "emo_pom", 
    c01d = "emo_steady", c01e = "emo_difficult", c01f = "emo_worry", 
    c01g = "emo_happy", c01h = "emo_trouble", c01i = "emo_inconfident", 
    c01j = "emo_secure", c01k = "emo_unable", c01l = "emo_content", 
    c01m = "emo_stuck", c01n = "emo_stable", c01o = "emo_anxious",

    # regret
    c03a = "regret_1", c03b = "regret_2", c03c = "regret_3", c03d = "regret_4",

    # SES 
    e01d = "ses_sub", 
    a03c = "ses_edu",
    a10a = "ses_salary_value",
    a10b = "ses_salary_range",

    # Perceived social resources
    e07c01 = "soc_emo_support_bin",  
    e07c02 = "soc_emo_support_num",
    e07d01 = "soc_ins_support_bin",
    e07d02 = "soc_ins_support_num",

    # Trust 
    e02a = "trust_1", 
    e02b = "trust_2",
    e02c = "trust_3",
    e02d = "trust_4",
    e02e = "trust_5",
    e02f = "trust_6",
    e02g = "trust_7"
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


df_psfd_2012 = 
    df_psfd_2012 %>% 
    mutate(
           across(c(soc_emo_support_bin, soc_ins_support_bin), \(x) ifelse(x %in% c(1, 2), x, NA_real_)), 
           across(c(soc_emo_support_num, soc_ins_support_num), \(x) ifelse(x %in% c(996, 998), NA_real_, x))
           ) %>% 
    mutate(across(c(soc_emo_support_bin, soc_ins_support_bin), \(x) plyr::mapvalues(x, from = c(3, 2), to = c(0, 1))))

# df_psfd_2012$soc_emo_support_bin %>% table()
# df_psfd_2012$soc_emo_support_num %>% table()

# df_psfd_2012$soc_ins_support_bin %>% table()
# df_psfd_2012$soc_ins_support_num %>% table()


# 2020 ------
list_var_replace_2020 = 
    list(
    # Basic info     
    x01 = "id_ind",
    x01a = "sample_src",
    x01b = "age_cohort",
    x01d = "id_house",
    x01e = "id_child",
    a01 = "gender",
    x02 = "interview_year", 
    x03z01 = "interview_month",
    x05 = "residence",
    a02a = "birth_year",   
    a02b = "birth_month",
    w03 = "have_job",
    
    # ER 
    h04f = "supp_neg",
    h04b = "supp_pos",
    h04a = "supp_gen",
    h04d = "reap_upreg_pos",
    h04g = "reap_downreg_neg",
    h04c = "calm_down", 
    h04e = "reap_gen", 

    # Life evaluation 
    w01a = "overall_happy",
    w01b = "overall_expect_happy",
    w01c = "overall_goodlife",
    w01d = "overall_execpt_goodlife",

    # Heatlth evaluation 
    w01e = "overall_health",
    w01f = "health_compare",
    w01g = "health_affect_functioning",

    # Emo experiences
    h03a = "emo_nervous", h03b = "emo_satis", h03c = "emo_pom", 
    h03d = "emo_steady", h03e = "emo_difficult", h03f = "emo_worry", 
    h03g = "emo_happy", h03h = "emo_trouble", h03i = "emo_inconfident", 
    h03j = "emo_secure", h03k = "emo_unable", h03l = "emo_content", 
    h03m = "emo_stuck", h03n = "emo_stable", h03o = "emo_anxious",

    # SES 
    h10a = "ses_sub_ladder", 
    h10b = "ses_sub_ladder_at16",
    h10c = "ses_sub_ladder_in10",
    a03a = "ses_edu",
    w06a = "ses_salary_value",
    w06b = "ses_salary_range",

    # Regret 
    h05a = "regret_1", 
    h05b = "regret_2", 
    h05c = "regret_3",
    h05d = "regret_4",

    # Perspective taking 
    h12a = "persp_take_1",
    h12b = "persp_take_2",
    h12c = "persp_take_3",
    h12d = "persp_take_4",
    h12e = "persp_take_5",
    h12f = "persp_take_6",
    h12g = "persp_take_7",

    # Social integration / loneliness
    h13a = "lone_1_rely",
    h13b = "lone_2_empty",
    h13c = "lone_3_accompany",
    h13d = "lone_4_trust",
    h13e = "lone_5_exclude",
    h13f = "lone_6_close",

    # Questions for older adults 
    ## Social resources
    f01 = "old_being_cared",
    f02 = "old_being_helped",
    f03 = "old_is_important",
    f04 = "old_consult",

    ## Activities
    f05z01 = "act_tv", 
    f05z02 = "act_listen", 
    f05z03 = "act_read",
    f05z04 = "act_play_vid_games", 
    f05z05 = "act_play_cards", 
    f05z06 = "act_socialize",
    f05z07 = "act_garden",
    f05z08 = "act_exercise", 
    f05z09 = "act_group_act", 

    # Trust 
    h08a = "trust_1",
    h08b = "trust_2",
    h08c = "trust_3",
    h08d = "trust_4",
    h08e = "trust_5",
    h08f = "trust_6",
    h08g = "trust_7", 

    # Relationship 
    ## Family relationship quality
    b08 = "fam_rel_satis", # 您對目前的家庭生活滿意嗎？ (1 = very satisfied; 4 = very dissatisfied)
    ## Satisfaction with marrigae (co-habitation)
    ### Has a co-hab partner 
    w54 = "rel_satis_cohab", # 整體而言，您對您的婚姻（同居）生活滿意嗎？ 1 = very satisfied; 4 = very dissatisfied
    w55a = "rel_talk_cohab", # 請問您平常會不會跟您的配偶（同居伴侶）說您的心事或煩惱？ 1 = always; 5 = never 
    w55b = "rel_talked_cohab", # 再請問您的配偶（同居伴侶）平常會不會跟您說他/她的心事或煩惱？ 1 = always; 5 = never 
    w56 = "rel_eval", # 您和配偶（同居伴侶）的感情好不好？ 1 = very bad; 5 = very good
    ### Has a partern but not co-hab 
    w57 = "rel_satis_noncohab", # 整體而言，您對您的感情生活滿意嗎？ 1 = very satisfied; 4 = very dissatisfied
    
    w58 = "rel_disagree" # 您和您的配偶/同居伴侶/交往對象平常會不會意見不合？ 1 = never; 5 = always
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

#df_psfd_2020 = df_psfd_2020 %>% mutate(overall_health = 6 - overall_health)

# Reduce data dimension ----
df_sub_psfd_2012 = 
    df_psfd_2012 %>% 
    select(starts_with("id"),contains("cohort"),sample_src, all_of(unname(unlist(list_var_replace_2012))))

df_sub_psfd_2020 = 
    df_psfd_2020 %>% 
    select(starts_with("id"),contains("cohort"),sample_src, age, all_of(unname(unlist(list_var_replace_2020))))

df_sub_psfd_2020 %>% pull(old_being_cared) %>% table
df_sub_psfd_2020 %>% pull(old_being_helped) %>% table
# Merge format -----
## Make sure the data types are the same
df_sub_psfd_2020$sample_src = as.factor(df_sub_psfd_2020$sample_src)
df_sub_psfd_2020$age_cohort = as.factor(df_sub_psfd_2020$age_cohort)
df_sub_psfd_2020$gender = as.factor(df_sub_psfd_2020$gender)
pos_gender = match("gender", unname(unlist(list_var_replace_2012)))
vec_num_var = unname(unlist(list_var_replace_2012))[-c(1:pos_gender)]

df_sub_psfd_2012 = 
    df_sub_psfd_2012 %>% 
    mutate(across(c(vec_num_var, residence), \(x) as.numeric(as.character(x))))


## Long ---- 
df_sub_merge_long = 
    bind_rows(
    df_sub_psfd_2012 %>% mutate(wave = "2012", .before = 1), 
    df_sub_psfd_2020 %>% mutate(wave = "2020", .before = 1)) 


## Recode ----
df_sub_merge_long = 
    df_sub_merge_long %>% 
    mutate(across(c(overall_health, health_compare), \(x) ifelse(x %in% c(1:5), 6-x, NA_real_))) %>% 
    mutate(across(starts_with("emo_"), \(x) ifelse(x > 4, NA_real_, x))) %>% 
    mutate(across(starts_with("regret_"), \(x) ifelse(x > 4, NA_real_, x))) %>% 
    mutate(across(starts_with("trust_"), \(x) ifelse(x > 5, NA_real_, x))) %>%
    mutate(ses_sub = ifelse(ses_sub >= 5, NA_real_, 5-ses_sub)) %>% 
    mutate(ses_salary_value = ifelse(ses_salary_value %in% c(9999991:9999999), NA_real_, ses_salary_value)) %>% 
    mutate(ses_salary_range = ifelse(ses_salary_range == 24, 23, ses_salary_range)) %>%  # The second wave has an extra category compared to the first 
    mutate(ses_salary_range = ifelse(ses_salary_range >= 24, NA_real_, ses_salary_range)) %>% 
    mutate(old_being_helped = ifelse(old_being_helped %in% c(1, 2), old_being_helped, NA_real_)) %>%
    mutate(old_being_cared = case_when(old_being_cared == 0 ~ old_being_cared, # 0 = no one
                                       old_being_cared > 5 ~ NA_real_, # invalid values
                                       T ~ 6 - old_being_cared)) %>% # reverse scale
    mutate(old_is_important = ifelse(old_is_important != 0 & old_is_important < 4, 5-old_is_important, NA_real_)) %>%
    mutate(old_consult = ifelse(old_consult != 0 & old_consult < 4, 5-old_consult, NA_real_)) %>% 
    mutate(across(c(lone_1_rely:lone_6_close), \(x) ifelse(x > 5, NA_real_, x))) %>% 
    mutate(across(starts_with("act_"), \(x) ifelse(x %in% c(0, 6, 8), NA_real_, x))) %>% # 0 na (younger sample), 6, 8 = invalid values
    mutate(across(starts_with("act_"), \(x) ifelse(x > 5, NA_real_, 6-x)))

df_sub_merge_long = 
    df_sub_merge_long  %>% 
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

df_sub_merge_long = 
    df_sub_merge_long %>%  
    mutate(gender = ifelse(gender == 1, 1, 0)) 

# Taking care of invalid values
vec_cols = df_sub_merge_long %>% colnames()
vec_vars = vec_cols[!vec_cols %>% str_detect("^id|age|sample|gender|ses_salary_value|year|soc_|residence")]
 df_sub_merge_long$ses_sub = abs(df_sub_merge_long$ses_sub)
df_sub_merge_long = 
    df_sub_merge_long %>% 
    mutate(across(all_of(vec_vars), \(x) ifelse(x >= 90, NA_real_, x))) %>% 
    mutate(health_affect_functioning = ifelse(health_affect_functioning > 2, NA_real_, health_affect_functioning) %>% plyr::mapvalues(from = 2, to = 0)) 

## Compute composite scores ----
df_sub_merge_long %>% filter(wave == "2012") %>% select(overall_happy, overall_goodlife) %>% cor_test()
df_sub_merge_long %>% filter(wave == "2020") %>% select(overall_happy, overall_goodlife) %>% cor_test()
df_sub_merge_long = df_sub_merge_long %>% mutate(overall_life_eval = rowMeans(select(., overall_happy, overall_goodlife), na.rm = T))

df_sub_merge_long %>% filter(wave == "2012") %>% select(supp_neg, supp_pos) %>% cor_test()


df_sub_merge_long %>% filter(wave == "2012") %>% select(reap_upreg_pos, reap_downreg_neg, reap_gen) %>% psych::alpha()
df_sub_merge_long %>% filter(wave == "2020") %>% select(reap_upreg_pos, reap_downreg_neg, reap_gen) %>% psych::alpha()
df_sub_merge_long = df_sub_merge_long %>% mutate(reap_comp = rowMeans(select(., contains("reap")), na.rm = T))


df_emo = df_sub_merge_long %>% filter(wave == "2012") %>% select(starts_with("emo_"))
out_alpha = df_emo %>% psych::alpha(., check.keys = T)
out_alpha
df_emo = df_sub_merge_long %>% filter(wave == "2020") %>% select(starts_with("emo_"))
out_alpha = df_emo %>% psych::alpha(., check.keys = T)
out_alpha

vec_neg_emo = unlist(out_alpha$keys) %>% str_subset("^emo")
vec_pos_emo = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_sub_merge_long = 
    df_sub_merge_long %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 5-x, .names = str_c("r_", "{.col}")))%>% 
    mutate(emo_wb_comp = rowMeans(select(., all_of(str_c("r_", vec_neg_emo)), all_of(vec_pos_emo)), na.rm = T)) 


df_sub_psfd_2012 %>% select(starts_with("regret_")) %>% psych::alpha()
df_sub_merge_long = df_sub_merge_long %>% mutate(regret_comp = rowMeans(select(., starts_with("regret_")), na.rm = T))

# Trust do not form a reliable scale
df_sub_merge_long %>% filter(wave == "2012") %>% select(trust_1, trust_2, trust_3, trust_5, trust_6) %>% psych::alpha(., check.keys = T)
#df_sub_merge_long %>% filter(wave == "2020") %>% select(starts_with("trust")) %>% cor_mat

df_sub_merge_long = df_sub_merge_long %>% mutate(trust_taken_advan = trust_3, trust_no_care = trust_4, trust_collab = trust_5)

out_alpha = df_sub_merge_long %>% filter(wave == "2020") %>% select(starts_with("lone_")) %>% psych::alpha(., check.keys = T)
vec_lone_r = unlist(out_alpha$keys) %>% str_subset("^lone")
vec_lone = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_sub_merge_long = 
    df_sub_merge_long %>% 
    mutate(across(all_of(vec_lone_r), \(x) 6-x, .names = str_c("r_", "{.col}")))%>% 
    mutate(lone_comp = rowMeans(select(., all_of(str_c("r_", vec_lone_r)), all_of(vec_lone)), na.rm = T))

# Age 
df_sub_merge_long = 
    df_sub_merge_long %>% 
    mutate(age_gp = cut(age, breaks = c(25, 36, 51, 64, 100), labels = c("25-35", "36-50", "51-64", "65+"))) 

## Save long -----

df_sub_merge_long %>% write_csv("./analysis/sp1-clean/out/psdf_sub_merge_2012_2020_long.csv")

## Wide -----
df_sub_merge_long_2012_half = df_sub_merge_long %>% filter(wave == "2012") %>% select(-wave)
df_sub_psfd_2012_wide = df_sub_merge_long_2012_half %>% select(all_of(colnames(df_sub_psfd_2012)), overall_life_eval, ends_with("comp"), trust_taken_advan, trust_no_care, trust_collab, age_gp)
df_sub_psfd_2012_wide %>% write_csv("./analysis/sp1-clean/out/psdf_sub_2012.csv")
colnames(df_sub_psfd_2012_wide)[6:length(colnames(df_sub_psfd_2012))] = paste0("t1_", colnames(df_sub_psfd_2012)[6:length(colnames(df_sub_psfd_2012))])

df_sub_merge_long_2020_half = df_sub_merge_long %>% filter(wave == "2020") %>% select(-wave)
df_sub_psfd_2020_wide = df_sub_merge_long_2020_half %>% select(all_of(colnames(df_sub_psfd_2020)), overall_life_eval, ends_with("comp"), trust_taken_advan, trust_no_care, trust_collab, age_gp)
df_sub_psfd_2020_wide %>% write_csv("./analysis/sp1-clean/out/psdf_sub_2020.csv")
colnames(df_sub_psfd_2020_wide)[6:length(colnames(df_sub_psfd_2020))] = paste0("t2_", colnames(df_sub_psfd_2020)[6:length(colnames(df_sub_psfd_2020))])


df_sub_merge_wide = 
    full_join(
    df_sub_psfd_2012_wide, 
    df_sub_psfd_2020_wide, 
    by = c("id_ind", "id_house", "id_child", "sample_src", "age_cohort")
    )

df_sub_merge_wide %>% write_csv("./analysis/sp1-clean/out/psdf_sub_merge_2012_2020_wide.csv")
