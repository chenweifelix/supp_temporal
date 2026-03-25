rm(list = ls())

library(tidyverse)
library(huxtable)
library(MplusAutomation)
# Prep ----- 
df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")

df_2016 = df %>% select(1, 2, t16_emo_nervous, t16_emo_pom, t16_emo_difficult, t16_emo_worry, t16_emo_happy)
colnames(df_2016)[3:7] = str_remove(colnames(df_2016)[3:7], "t16_")
out_alpha = psych::alpha(df_2016 %>% select(-c(id_ind, id_house)), check.keys = T)
vec_neg_emo = unlist(out_alpha$keys) %>% str_subset("^emo_")
vec_pos_emo = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_2016 = 
    df_2016 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 7-x, .names = str_c("r_", "{.col}"))) %>%    
    select(id_ind, id_house, all_of(vec_pos_emo), all_of(str_c("r_", vec_neg_emo)))

## Collpase 6 point to 4 point scale (to be consistent with 2012 and 2020)
# 1 -> 1, 2 -> 2, 3 -> 2, 4 -> 3, 5 -> 3, 6 -> 4
collapse_6_to_4 <- function(x) {
  ifelse(is.na(x), NA, round((x - 1) * 3 / 5 + 1))
}
df_2016 = df_2016 %>% 
    mutate(across(all_of(vec_pos_emo), collapse_6_to_4)) %>% 
    mutate(across(all_of(str_c("r_", vec_neg_emo)), collapse_6_to_4))

df_sub_psfd_2012 = read_csv("./analysis/sp2-desc/out/1.2-2012_desc.csv")
df_2012 = df_sub_psfd_2012 %>% select(id_ind, id_house, emo_nervous, emo_pom, emo_difficult, emo_worry, emo_happy) 
out_alpha = psych::alpha(df_2012 %>% select(-c(id_ind, id_house)), check.keys = T)
vec_neg_emo = unlist(out_alpha$keys) %>% str_subset("^emo_")
vec_pos_emo = unlist(out_alpha$keys) %>% str_subset("-") %>% str_remove_all("-")

df_2012 = 
    df_2012 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 5-x, .names = str_c("r_", "{.col}"))) %>% 
    select(id_ind, id_house, all_of(vec_pos_emo), all_of(str_c("r_", vec_neg_emo)))

df_sub_psfd_2020 = read_csv("./analysis/sp2-desc/out/1.2-2020_desc.csv")
df_2020 = df_sub_psfd_2020 %>% select(id_ind, id_house, emo_nervous, emo_pom, emo_difficult, emo_worry, emo_happy)
df_2020 = 
    df_2020 %>% 
    mutate(across(all_of(vec_neg_emo), \(x) 5-x, .names = str_c("r_", "{.col}"))) %>% 
    select(id_ind, id_house, all_of(vec_pos_emo), all_of(str_c("r_", vec_neg_emo)))

# Long
# df_long = 
#     bind_rows(
#         df_2012 %>% mutate(wave = 1),
#         df_2016 %>% mutate(wave = 2),
#         df_2020 %>% mutate(wave = 3)
#     ) 
# colnames(df_long) = str_remove(colnames(df_long), "emo_")

# df_long

# MplusAutomation::prepareMplusData(
#   df_long,
#   filename = file.path("analysis/review/m_invar/common_set/mplus/emo_common_3wave_mplus_MG.dat"),
#   inpfile = FALSE,
#   overwrite = TRUE,
#   writeData = "always"
# )


# Wide
colnames(df_2016)[3:7] = str_c("t16_", colnames(df_2016)[3:7])
colnames(df_2012)[3:7] = str_c("t12_", colnames(df_2012)[3:7])
colnames(df_2020)[3:7] = str_c("t20_", colnames(df_2020)[3:7])

df_wide =  
    df_2012 %>% 
    left_join(df_2016, by = c("id_ind", "id_house")) %>%   
    left_join(df_2020, by = c("id_ind", "id_house")) 

colnames(df_wide) = str_remove(colnames(df_wide), "emo_")
colnames(df_wide)

MplusAutomation::prepareMplusData(
  df_wide,
  filename = file.path("analysis/review/m_invar/common_set/mplus/emo_common_3wave_mplus.dat"),
  inpfile = FALSE,
  overwrite = TRUE,
  writeData = "always"
)
