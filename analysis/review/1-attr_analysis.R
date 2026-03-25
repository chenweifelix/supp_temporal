library(tidyverse)
library(naniar)
library(lme4)

df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")

df %>% 
    group_by(id_house) %>% 
    summarize(n_in_house = n()) %>% 
    filter(n_in_house > 1) %>% 
    ungroup() %>% 
    summarize(n = sum(n_in_house))

df_var_of_interest = 
    df %>% 
    select(1,2,
    t12_supp_pos, t12_supp_neg, t12_reap_comp, 
    z_t12_supp_pos, z_t12_supp_neg, z_t12_reap_comp, 
    t12_age, t12_gender, z_t12_age, 
    income_mean, z_income_mean,
     contains("overall_life_eval"), 
     contains("health"), 
     contains("emo_wb_comp")
     ) %>% 
     select(-contains("t22")) #%>% 
    #  select(-matches("z_.*health"), -matches("z_.*life_eval")) %>% 
    #  select(-matches("^t.*emo"))



vis_miss(df_var_of_interest)
miss_var_summary(df_var_of_interest)

str(df)
str(df_var_of_interest)

glm(
  is.na(t14_overall_life_eval) ~
    t12_overall_life_eval +
    t12_overall_health +
    z_t12_emo_wb_comp + 
    t12_supp_pos +
    t12_supp_neg +
    t12_reap_comp + 
    t12_age + 
    t12_gender ,
  family = binomial,
  data = df
) %>% summary()


df_var_of_interest = df_var_of_interest %>% 
    mutate(t14_missing = ifelse((if_all(c(t14_overall_life_eval, t14_overall_health), is.na)), 1, 0))

glm(
  t14_missing ~
    t12_overall_life_eval +
    t12_overall_health +
    z_t12_emo_wb_comp + 
    t12_supp_pos +
    t12_supp_neg +
    t12_reap_comp + 
    t12_age + 
    t12_gender,
  family = binomial,
  data = df_var_of_interest
) %>% summary()



df_sub_psfd_2012 = read_csv("./analysis/sp2-desc/out/1.2-2012_desc.csv")
df_sub_psfd_2014 = read_csv("./analysis/sp1-clean/out/psdf_sub_2014.csv")
df_sub_psfd_2016 = read_csv("./analysis/sp1-clean/out/psdf_sub_2016.csv")
df_sub_psfd_2018 = read_csv("./analysis/sp1-clean/out/psdf_sub_2018.csv")
df_sub_psfd_2020 = read_csv("./analysis/sp2-desc/out/1.2-2020_desc.csv")

id_2012 = df_sub_psfd_2012$id_ind
id_2014 = df_sub_psfd_2014$id_ind
id_2016 = df_sub_psfd_2016$id_ind
id_2018 = df_sub_psfd_2018$id_ind
id_2020 = df_sub_psfd_2020$id_ind

df_sub_psfd_2012_sub = 
  df_sub_psfd_2012 %>% 
  select(id_ind, id_house, supp_pos, supp_neg, reap_comp, overall_life_eval, overall_health, emo_wb_comp,  age, gender, ses_salary_range)

df_sub_psfd_2012_sub %>% summarize(mean_age = mean(age, na.rm = TRUE))
df_sub_psfd_2012_sub$gender %>% table %>% prop.table

df_sub_psfd_2012_sub %>% 
  select(-id_ind, -id_house) %>%
  filter(!if_all(everything(), ~ !is.na(.))) 

df_var_of_interest = df_var_of_interest %>% 
    mutate(t14_missing = ifelse(id_2012 %in% id_2014 , 0, 1)) %>% 
    mutate(t20_missing = ifelse(id_2012 %in% id_2020 , 0, 1))

glm(
  t20_missing ~
    t12_overall_life_eval +
    t12_overall_health +
    z_t12_emo_wb_comp + 
    t12_supp_pos +
    t12_supp_neg +
    t12_reap_comp,
  family = binomial,
  data = df_var_of_interest
) %>% summary()

glmer(
    t14_missing ~
    z_t12_overall_life_eval +
    z_t12_overall_health +
    z_t12_emo_wb_comp + 
    z_t12_supp_pos +
    z_t12_supp_neg +
    z_t12_reap_comp +
    (1|id_house),
  family = binomial,
  data = df_var_of_interest, 
  control = glmerControl(optimizer = "bobyqa")
) %>% summary()

glmer(
    t20_missing ~
    z_t12_overall_life_eval +
    z_t12_overall_health +
    z_t12_emo_wb_comp + 
    z_t12_supp_pos +
    z_t12_supp_neg +
    z_t12_reap_comp +
    (1|id_house),
  family = binomial,
  data = df_var_of_interest, 
  control = glmerControl(optimizer = "bobyqa")
) %>% summary()

out = glmer(
    t20_missing ~
    z_t12_overall_life_eval +
    z_t12_overall_health +
    z_t12_emo_wb_comp + 
    z_t12_supp_pos +
    z_t12_supp_neg +
    z_t12_reap_comp +
    z_t12_age +
    z_income_mean + 
    t12_gender + 
    (1|id_house),
  family = binomial,
  data = df_var_of_interest, 
  control = glmerControl(optimizer = "bobyqa")
) %>% summary()

out$coefficients[, "Estimate"] %>% exp() %>% round(2) %>% t() %>% t()


df_var_of_interest %>% select(t14_missing, 
    z_t12_overall_life_eval, z_t12_overall_health, z_t12_emo_wb_comp, z_t12_supp_pos, z_t12_supp_neg, z_t12_reap_comp, z_t12_age, 
    z_t14_overall_life_eval, z_t14_overall_health) %>% 
    filter(t14_missing == 1) 
