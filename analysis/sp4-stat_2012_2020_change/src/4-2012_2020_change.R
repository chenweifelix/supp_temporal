# For interpretation of the change-scores analyses
# see: https://www.econometrics-with-r.org/10.2-PDWTTP.html

# load libraries ------
library(tidyverse)
library(rstatix)
library(hausekeep)
library(lmerTest)
library(emmeans)
library(sjPlot)
library(broom.mixed)
library(huxtable)
emm_options(pbkrtest.limit = 3610)
# Load data ----- 
list_desc = readRDS("./analysis/sp2-desc/out/1.2-2012_desc.rds")
df_sub_psfd_2012 = read_csv("./analysis/sp2-desc/out/1.2-2012_desc.csv")
vec_colnames_2012 = colnames(df_sub_psfd_2012)
df_sub_psfd_2020 = read_csv("./analysis/sp2-desc/out/1.2-2020_desc.csv")
vec_colnames_2020 = colnames(df_sub_psfd_2020)



# Compute difference score -----
## DVS ----
vec_dvs = c("overall_life_eval", "overall_health", "emo_wb_comp", "regret_comp", "trust_no_care")
vec_ivs = c("supp_pos", "supp_neg", "reap_comp")
df_sub_psfd_2012_small = df_sub_psfd_2012 %>% select(id_ind, id_house, all_of(vec_dvs), all_of(vec_ivs)) 
colnames(df_sub_psfd_2012_small)[3:10] = str_c("t1_", colnames(df_sub_psfd_2012_small)[3:10])
df_sub_psfd_2020_small = df_sub_psfd_2020 %>% select(id_ind, id_house, all_of(vec_dvs), all_of(vec_ivs))
colnames(df_sub_psfd_2020_small)[3:10] = str_c("t2_", colnames(df_sub_psfd_2020_small)[3:10])

df_sub_psfd_diff = 
    df_sub_psfd_2012_small %>% 
    inner_join(df_sub_psfd_2020_small, by = c("id_ind", "id_house")) %>% 
    mutate(across(starts_with("t2"), 
                ~ . - get(str_replace(cur_column(), "t2", "t1")), 
                .names = "diff_{str_remove(.col, 't2_')}"))

df_sub_psfd_diff %>% 
    select(contains("diff")) %>%
    cor_mat() %>% 
    cor_mark_significant()

df_sub_psfd_diff = df_sub_psfd_diff %>%
     mutate(across(starts_with("diff_"), 
                ~ case_when(
                    . > 0 ~ "increase",
                    . < 0 ~ "decrease",
                    . == 0 ~ "no change"
                ), 
                .names = "dir_{str_remove(.col, 'diff_')}")) %>% 
    mutate(across(starts_with("dir_"), 
                ~ factor(., levels = c("no change", "increase", "decrease"))))

df_sub_psfd_diff = 
    df_sub_psfd_diff %>% 
    mutate(across(starts_with("diff"), function(x) scale(x, scale = T) %>% as.numeric(), .names = "z_{.col}")) %>%  
    mutate(across(starts_with("t1"), function(x) scale(x, scale = T) %>% as.numeric(), .names = "z_{.col}")) %>% 
    mutate(across(starts_with("t2"), function(x) scale(x, scale = T) %>% as.numeric(), .names = "z_{.col}"))

# Models -----
## Difference scores ------
mod_diff_life_eval = lmer(diff_overall_life_eval ~ diff_supp_pos + diff_supp_neg + diff_reap_comp + (1|id_house), data = df_sub_psfd_diff)
tib_diff_life_eval = tidy(mod_diff_life_eval)
vec_sig_eff_life_eval = tib_diff_life_eval %>% filter(`p.value` < .05, term != "(Intercept)") %>% pull(term)
plt_diff_life_eval = plot_model(mod_diff_life_eval, type = "pred")
mget(vec_sig_eff_life_eval, envir = as.environment(plt_diff_life_eval))

mod_diff_regret = lmer(diff_regret_comp ~ diff_supp_pos + diff_supp_neg  + diff_reap_comp + (1|id_house), data = df_sub_psfd_diff) 
tib_diff_regret = tidy(mod_diff_regret)
vec_sig_eff_regret = tib_diff_regret %>% filter(`p.value` < .05, term != "(Intercept)") %>% pull(term)
plt_diff_regret = plot_model(mod_diff_regret, type = "pred")
mget(vec_sig_eff_regret, envir = as.environment(plt_diff_regret))

mod_diff_emo_wb = lmer(diff_emo_wb_comp ~ diff_supp_pos + diff_supp_neg + diff_reap_comp + (1|id_house), data = df_sub_psfd_diff) 
tib_diff_emo_wb = tidy(mod_diff_emo_wb)
plt_diff_emo_wb = plot_model(mod_diff_emo_wb, type = "pred")
vec_sig_eff_emo_wb = tib_diff_emo_wb %>% filter(`p.value` < .05 , term != "(Intercept)") %>% pull(term)
mget(vec_sig_eff_emo_wb, envir = as.environment(plt_diff_emo_wb))

mod_diff_health = lmer(diff_overall_health ~ diff_supp_pos + diff_supp_neg + diff_reap_comp + (1|id_house), data = df_sub_psfd_diff)
tib_diff_health = tidy(mod_diff_health)
plt_diff_health = plot_model(mod_diff_health, type = "pred")
vec_sig_eff_health = tib_diff_health %>% filter(`p.value` < .05, term != "(Intercept)") %>% pull(term)
mget(vec_sig_eff_health, envir = as.environment(plt_diff_health))

mod_diff_trust_no_care = lmer(diff_trust_no_care ~ diff_supp_pos + diff_supp_neg + diff_reap_comp + (1|id_house), data = df_sub_psfd_diff)
tib_diff_trust_no_care = tidy(mod_diff_trust_no_care)
plt_diff_trust_no_care = plot_model(mod_diff_trust_no_care, type = "pred")
vec_sig_eff_trust_no_care = tib_diff_trust_no_care %>% filter(`p.value` < .05, term != "(Intercept)") %>% pull(term)
mget(vec_sig_eff_trust_no_care, envir = as.environment(plt_diff_trust_no_care))

tab_reg_change = 
    huxreg(mod_diff_life_eval, mod_diff_emo_wb, mod_diff_trust_no_care, mod_diff_health,
       statistics = c(N = "nobs"), 
       ci_level = .95,
       omit_coefs = c("(Intercept)", "sd__(Intercept)","sd__Observation"),
       number_format = "%.2f")
tab_reg_change[1, -1] = c("Difference in \nlife evaluation", "Difference in \nemotional well-being", "Difference in \nlack of support", "Difference in \nphysical health")
tab_reg_change$names[2] = "Difference in suppression of positive emotions"
tab_reg_change$names[4] = "Difference in suppression of negative emotions"
tab_reg_change$names[6] = "Difference in pro-hedonic reappraisal"
tab_reg_change
tab_reg_change %>% write_rds("./analysis/sp4-stat_2012_2020_change/out/tab_change_effects.rds")

## Direction  -----
lmer(z_diff_overall_life_eval ~ -1 + dir_supp_pos + dir_supp_neg + dir_reap_comp + (1|id_house), data = df_sub_psfd_diff) %>% summaryh()
lmer(z_diff_regret_comp ~ -1 + dir_supp_pos + dir_supp_neg + dir_reap_comp + (1|id_house), data = df_sub_psfd_diff) %>% summaryh()
lmer(diff_emo_wb_comp ~ -1 + dir_supp_pos + dir_supp_neg + dir_reap_comp + (1|id_house), data = df_sub_psfd_diff) %>% summaryh()
lmer(diff_overall_health ~ -1 + dir_supp_pos + dir_supp_neg + dir_reap_comp + (1|id_house), data = df_sub_psfd_diff) %>% summaryh()
lmer(diff_trust_no_care ~ dir_supp_pos + dir_supp_neg + dir_reap_comp + (1|id_house), data = df_sub_psfd_diff) %>% summaryh()

# Archive 

tibble(
    a = c(1:5), 
    b = (-5:-1), 
    c = c(-2:2)
) %>% cor()


lmer(z_diff_overall_life_eval ~ -1 + dir_reap_comp + (1|id_house), data = df_sub_psfd_diff) %>% summaryh()
lmer(z_t2_overall_life_eval ~ -1 + z_t1_overall_life_eval + dir_reap_comp + (1|id_house), data = df_sub_psfd_diff) %>% summaryh()


df_sub_psfd_diff %>% pull(dir_supp_pos) %>% table
df_sub_psfd_diff %>% pull(dir_supp_neg) %>% table
df_sub_psfd_diff %>% pull(dir_reap_comp) %>% table

temp = lmer(z_diff_trust_no_care ~ diff_supp_pos + diff_supp_neg + diff_reap_comp + (1|id_house), data = df_sub_psfd_diff)
temp %>% plot_model(type = "pred")
summary(temp)
lmer(z_diff_overall_life_eval ~ -1 + dir_supp_pos + dir_supp_neg + dir_reap_comp + (1|id_house), data = df_sub_psfd_diff) %>% emmeans(., specs = "dir_supp_pos") %>% summary()

df_sub_psfd_diff$diff_overall_life_eval %>% hist()
