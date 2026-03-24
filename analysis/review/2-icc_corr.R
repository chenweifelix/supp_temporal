library(tidyverse)
library(psych)

df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")

df_long_le = 
    df %>% 
    select(1, contains("overall_life_eval")) %>% select(-starts_with("t22"), -starts_with("z_")) %>% 
    pivot_longer(
        cols = -c(id_ind),
        names_to = "wave", 
        values_to = "overall_life_eval") %>% 
    mutate(wave = str_remove_all(wave, "_overall_life_eval"))

df_long_health = 
    df %>% 
    select(1, contains("health")) %>% select(-starts_with("t22"), -starts_with("z_")) %>% 
    pivot_longer(
        cols = -c(id_ind),
        names_to = "wave", 
        values_to = "overall_health") %>% 
    mutate(wave = str_remove_all(wave, "_overall_health"))

df_long_emo = 
    df %>% 
    select(1, contains("emo_wb_comp")) %>% select(-contains("t22")) %>% select(1, starts_with("z_")) %>% 
    pivot_longer(
        cols = -c(id_ind),
        names_to = "wave", 
        values_to = "emo_wb_comp") %>% 
    mutate(wave = str_remove_all(wave, "_emo_wb_comp") %>% str_remove("z_"))

df_long_combine = 
    df_long_le %>%
    left_join(df_long_health, by = c("id_ind", "wave")) %>% 
    left_join(df_long_emo, by = c("id_ind", "wave"))

out_corr_icc = statsBy(
    df_long_combine %>% select(-wave), 
    group = "id_ind")

print(out_corr_icc, short = F)

ICC(df %>% 
    select( contains("emo_wb_comp")) %>% select(-starts_with("t22")) %>% select(starts_with("z_"), -contains("22")) 
    )

