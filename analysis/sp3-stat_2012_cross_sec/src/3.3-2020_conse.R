# load libraries ------
library(tidyverse)
library(rstatix)
library(hausekeep)
library(lmerTest)
library(emmeans)
library(sjPlot)
emm_options(pbkrtest.limit = 3610)
# Load data ----- 
df_sub_psfd_2020 = read_csv("./analysis/sp2-desc/out/1.2-2020_desc.csv")
vec_colnames_2020 = colnames(df_sub_psfd_2020)

df_sub_psfd_2020 = 
    df_sub_psfd_2020 %>%
    mutate(across(c(lone_comp, supp_pos, supp_neg, reap_comp, age), 
                  ~ scale(.) %>% as.numeric(), 
                  .names = "z_{.col}"))

alpha_pers = df_sub_psfd_2020 %>% select(starts_with("persp_")) %>% psych::alpha(., check.keys=TRUE)
rev_item = (alpha_pers$keys %>% unlist())[str_detect(alpha_pers$keys %>% unlist(), "-")]
pers_item = (alpha_pers$keys %>% unlist())[!str_detect(alpha_pers$keys %>% unlist(), "-")]
rev_item_select = str_remove(rev_item, "-") %>% str_c("_r")
df_sub_psfd_2020 = 
    df_sub_psfd_2020 %>% 
    mutate(persp_take_1_r = 8 - persp_take_1, persp_take_4_r = 8 - persp_take_4) %>% 
    mutate(persp_comp = rowMeans(select(., all_of(rev_item_select), all_of(pers_item)), na.rm = T)) %>% 
    mutate(z_persp_comp = scale(persp_comp) %>% as.numeric())

# Create quad terms 
df_sub_psfd_2020 = 
    df_sub_psfd_2020 %>%
    mutate(
      z_supp_pos_sq = z_supp_pos^2,
      z_supp_neg_sq = z_supp_neg^2,
      z_reap_comp_sq = z_reap_comp^2
    )


temp = 
    lmer(z_lone_comp ~ 
    z_supp_pos*z_supp_neg + z_reap_comp +
    (1|id_house), 
    df_sub_psfd_2020)

reghelper::simple_slopes(temp)


m_full = 
    lmer(z_lone_comp ~ 
    z_age + 
    z_supp_pos*z_age + 
    z_supp_pos_sq*z_age +
    z_supp_neg*z_age + 
    z_supp_neg_sq*z_age  + 
    z_reap_comp*z_age  + 
    z_reap_comp_sq*z_age  +
    (1|id_house), 
    df_sub_psfd_2020)

summary(m_full)

m_drop_pos_linint = update(m_full, . ~ . - z_age:z_supp_pos)
anova(m_drop_pos_linint, m_full)  # if non-sig -> drop it
m_drop_neg_linint = update(m_full, . ~ . - z_age:z_supp_neg)
anova(m_drop_neg_linint, m_full)  # if non-sig -> drop it

m_no_pos_quad = update(m_drop_pos_linint, . ~ . - z_supp_pos_sq - z_age:z_supp_pos_sq)
anova(m_no_pos_quad, m_drop_pos_linint) # significant -> keep it
m_no_neg_quad = update(m_drop_neg_linint, . ~ . - z_supp_neg_sq - z_age:z_supp_neg_sq)
anova(m_no_neg_quad, m_drop_neg_linint)  # significant -> keep it
m_no_reap_quad = update(m_drop_neg_linint, . ~ . - z_reap_comp_sq - z_age:z_reap_comp_sq)
anova(m_no_reap_quad, m_drop_neg_linint) # significant -> keep it

m_pars = lmer(
  z_lone_comp ~ z_age +
    z_supp_pos + z_supp_pos_sq + z_age:z_supp_pos_sq +
    z_supp_neg + z_supp_neg_sq + z_age:z_supp_neg_sq +
    z_reap_comp + z_reap_comp_sq + z_age:z_reap_comp + z_age:z_reap_comp_sq +
    (1|id_house),
  data = df_sub_psfd_2020,
  REML = FALSE
)

summary(m_pars)

# Check if effects are driven by tails 
q = quantile(df_sub_psfd_2020$z_reap_comp, c(.025, .975), na.rm = TRUE)
df_trim = subset(df_sub_psfd_2020, z_reap_comp >= q[1] & z_reap_comp <= q[2])

m_trim = update(m_pars, data = df_trim)
fixef(m_pars)[c("z_reap_comp","z_reap_comp_sq","z_age:z_reap_comp","z_age:z_reap_comp_sq")]
fixef(m_trim )[c("z_reap_comp","z_reap_comp_sq","z_age:z_reap_comp","z_age:z_reap_comp_sq")]

m_test = lm(
  old_being_cared ~ 
    z_supp_pos + 
    z_supp_neg + 
    z_reap_comp,
  data = df_sub_psfd_2020 %>% filter(age >= 60)
)
summary(m_test)

df_sub_psfd_2020 = 
    df_sub_psfd_2020 %>% 
    mutate(old_being_helped = 
             case_when(
               old_being_helped == 1 ~ 1,
               old_being_helped == 2 ~ 0,
               TRUE ~ NA_real_
             ))
m_test_logistic = glm(
  old_being_helped ~
    z_supp_pos + 
    z_supp_neg + z_supp_neg_sq + 
    z_reap_comp,
    data = df_sub_psfd_2020 %>% filter(age >= 60), 
    family = binomial
)
summary(m_test_logistic)

df_sub_psfd_2020 %>% filter(age >= 60) %>% pull(old_being_helped) %>% table


m_lone = lm(
  z_lone_comp ~ 
    z_supp_pos + 
    z_supp_neg + z_supp_neg_sq +
    z_reap_comp + z_reap_comp_sq,
  data = df_sub_psfd_2020 
)
summary(m_lone)


# 
m_emo = lmer(
   emo_wb_comp ~ 
    z_supp_pos + 
    z_supp_neg + z_supp_neg_sq + 
    z_reap_comp + 
    (1|id_house),
  data = df_sub_psfd_2020
)

summary(m_emo)

df_sub_psfd_2020 %>% select(matches("lone_[1-6]")) %>% psych::alpha(., check.keys=TRUE)

df_sub_psfd_2020 %>% select(lone_1_rely, lone_4_trust, lone_6_close) %>% psych::alpha(., check.keys=TRUE)

df_sub_psfd_2020 = 
    df_sub_psfd_2020 %>% 
    mutate(social_int = rowMeans(select(., lone_1_rely, lone_4_trust, lone_6_close), na.rm = T)) %>% 
    mutate(social_exclue = rowMeans(select(., lone_2_empty, lone_3_accompany, lone_5_exclude), na.rm = T)) 
  
m_soc_int = lm(
  social_int ~ 
    z_age + 
    gender + 
    ses_salary_range + 
    z_supp_pos+ 
    z_supp_neg + z_supp_neg_sq +
    z_reap_comp,
  data = df_sub_psfd_2020 
)
summary(m_soc_int)

m_soc_excl = lm(
  social_exclue ~ 
    z_age + 
    gender + 
    ses_salary_range + 
    z_supp_neg_sq + 
    z_supp_pos + 
    z_supp_neg +
    z_reap_comp,
  data = df_sub_psfd_2020 
)
summary(m_soc_excl)

colnames(df_sub_psfd_2020)

reghelper::simple_slopes(m_soc_excl) # Curve only significant for younger adults 

df_sub_psfd_2020 %>% select(lone_2_empty, lone_3_accompany, lone_5_exclude) %>% psych::alpha(., check.keys=TRUE)

