# load libraries ------
library(tidyverse)
library(rstatix)
library(hausekeep)
library(lmerTest)

# Load data ----- 
list_desc = readRDS("./analysis/sp2-desc/out/1.2-2012_desc.rds")
df_sub_psfd_2012 = read_csv("./analysis/sp2-desc/out/1.2-2012_desc.csv")
vec_colnames = colnames(df_sub_psfd_2012)
emm_options(pbkrtest.limit = nrow(df_sub_psfd_2012) ,lmerTest.limit = nrow(df_sub_psfd_2012))

tab_summary = df_sub_psfd_2012 %>% summary() 
df_sub_psfd_2012 = df_sub_psfd_2012 %>% mutate(age_gp = as.factor(age_gp)) 
# Standardize ----
df_sub_psfd_2012 = 
    df_sub_psfd_2012 %>% 
    mutate(across(c(overall_life_eval, overall_health, health_compare, 
                    starts_with("emo_"), 
                    soc_emo_support_num, soc_ins_support_num, 
                    trust_taken_advan,trust_no_care,trust_collab,
                    starts_with("regret_"), 
                    contains("supp"), contains("reap"), 
                    age, 
                    contains("ses")), \(x) scale(x, scale = T) %>% as.numeric(), .names = "z_{.col}"))

# Trends of DV -----
## Age -----
lm(overall_life_eval ~ age + I(age**2), df_sub_psfd_2012) %>% summaryh()
plt_age_life_eval = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = age, y = overall_life_eval)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(1, 7, 1), limits = c(1, 7)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )

lm(regret_comp ~ age + I(age**2), df_sub_psfd_2012) %>% summaryh()
plt_age_regret = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = age, y = regret_comp)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(1, 4, 1), limits = c(1, 4)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )

list_desc$tib_emo_wb
lm(emo_wb_comp ~ age , df_sub_psfd_2012) %>% summaryh()
lm(emo_wb_comp ~ age + I(age**2) , df_sub_psfd_2012) %>% summaryh()
plt_age_emo_wb = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = age, y = emo_wb_comp)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(1, 7, 1), limits = c(1, 4)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )


lm(overall_health ~ age + I(age**2), df_sub_psfd_2012) %>% summaryh()
list_desc$tib_health
plt_age_health = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = age, y = overall_health)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(1, 5, 1), limits = c(1, 5)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )

lm(health_compare ~ age + I(age**2), df_sub_psfd_2012) %>% summaryh()
plt_age_health_compare = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = age, y = health_compare)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(1, 5, 1), limits = c(1, 5)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )

lm(soc_emo_support_num ~ age + I(age**2), df_sub_psfd_2012) %>% summaryh() # Removing outliers does not change the result
list_desc$tib_soc_emo_support_num
plt_age_emo_suppout = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = age, y = soc_emo_support_num)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(0, 7, 1), limits = c(0, 7)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )
lm(soc_ins_support_num ~ age + I(age**2), df_sub_psfd_2012) %>% summaryh() # Removing outliers does not change the result
plt_age_ins_support = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = age, y = soc_ins_support_num)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(0, 7, 1), limits = c(0, 7)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )

lm(trust_taken_advan ~ age + I(age**2), df_sub_psfd_2012) %>% summaryh()
plt_age_taken_trust_taken_advan = 
    df_sub_psfd_2012 %>%
    ggplot(aes(x = age, y = trust_taken_advan)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(1, 5, 1), limits = c(1, 5)) +
    theme_minimal() +
    theme(
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)
    )

lm(trust_no_care ~ age, df_sub_psfd_2012) %>% summaryh()
plt_age_trust_no_care = 
    df_sub_psfd_2012 %>%
    ggplot(aes(x = age, y = trust_no_care)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(1, 5, 1), limits = c(1, 5)) +
    theme_minimal() +
    theme(
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)
    )

lm(trust_collab ~ age, df_sub_psfd_2012) %>% summaryh() 
plt_age_trust_colab = 
    df_sub_psfd_2012 %>%
    ggplot(aes(x = age, y = trust_collab)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(26, 78, 1), limits = c(26, 78), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(1, 5, 1), limits = c(1, 5)) +
    theme_minimal() +
    theme(
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14)
    )

## Subjective SES -----
lmer(overall_life_eval ~ ses_sub + I(ses_sub**2) + (1|id_house), df_sub_psfd_2012) %>% summaryh()
plt_subSES_life_eval = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = ses_sub, y = overall_life_eval)) +
    labs(x = "Subjective SES", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(1, 4, 1), limits = c(1, 4)) +
    scale_y_continuous(breaks = seq(1, 7, 1), limits = c(1, 7)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )

lmer(regret_comp ~ ses_sub + I(ses_sub**2) + (1|id_house), df_sub_psfd_2012) %>% summaryh()
plt_subSES_regret = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = ses_sub, y = regret_comp)) +
    labs(x = "Subjective SES", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(1, 4, 1), limits = c(1, 4)) +
    scale_y_continuous(breaks = seq(1, 4, 1), limits = c(1, 4)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )

lmer(emo_wb_comp ~ ses_sub + I(ses_sub**2) + (1|id_house), df_sub_psfd_2012) %>% summaryh()
plt_subSES_emo_wb = 
    df_sub_psfd_2012 %>% 
    ggplot(aes(x = ses_sub, y = emo_wb_comp)) +
    labs(x = "Subjective SES", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(1, 4, 1), limits = c(1, 4)) +
    scale_y_continuous(breaks = seq(1, 7, 1), limits = c(1, 7)) + 
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14)
    )   