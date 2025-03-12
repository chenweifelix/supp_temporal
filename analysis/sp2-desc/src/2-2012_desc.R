# load libraries
library(tidyverse)
library(rstatix)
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

# Plot --------
library(gghalves)
library(ggpubr)
## original plot size parameters 
axis_title = 22
axis_text_x = 20
axis_text_y = 18
legend_text = 18
legend_title = 18 
## plot font size parameters for SAS -
sas_axis_title = 35
sas_axis_text_x = 33
sas_axis_text_y = 30
sas_legend_text = 30
sas_legend_title = 30

# Gender 
df_plt_gender = 
    df_sub_psfd_2012 %>% 
    select(gender, reap_comp, supp_pos, supp_neg) %>% 
    pivot_longer(cols = c(reap_comp, supp_pos, supp_neg), names_to = "strategy", values_to = "value") %>% 
    mutate(gender = factor(gender, levels = c(0, 1)), 
          strategy = factor(strategy, levels = c("reap_comp", "supp_pos", "supp_neg"))) %>% 
    mutate(gender = plyr::mapvalues(gender, from = c(0, 1), to = c("Female", "Male")), 
          strategy = plyr::mapvalues(strategy, from = c("reap_comp", "supp_pos", "supp_neg"), to = c("Reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")))

plt_gender = 
    df_plt_gender %>% 
    ggplot(aes(x = strategy, y = value, fill = strategy, shape = gender)) + 
    geom_half_violin(data = subset(df_plt_gender, gender == "Male"), aes(fill = strategy), position = position_nudge(x = 0.1), side = "r", alpha = 0.4, bw = 0.5) + 
    geom_half_violin(data = subset(df_plt_gender, gender == "Female"),aes(fill = strategy), position = position_nudge(x = -0.1), side = "l", alpha = 0.4, bw = 0.5) + 
    stat_summary(aes(group = gender), fun = "mean", geom = "point", position = position_dodge(width = .2), size = 6.5) +
    theme_minimal() +
    xlab("") + ylab("Value") +
    theme(
        axis.title = element_text(size = sas_axis_title, color = "black"),
        axis.text.y = element_text(size = sas_axis_text_y, color = "black"), 
        axis.text.x = element_text(size = sas_axis_text_x, face = "bold", color = "black"),
        legend.text = element_text(size = sas_legend_text),
        legend.title = element_text(size = sas_legend_title, face = "bold"),
        legend.position = "top", legend.box = "vertical"
    ) + 
    scale_y_continuous(n.breaks = 7, limits = c(1, 7)) +
    scale_shape(name = " ", breaks = c("Female", "Male")) + 
    scale_fill_manual(name = " ", values = c("#DF8F44FF", "#7601bee7", "#80796BFF")) +
    guides(fill = "none")
plt_gender
# Age 
df_plt_age = 
    df_sub_psfd_2012 %>% 
    select(age, reap_comp, supp_pos, supp_neg) %>% 
    pivot_longer(cols = c(reap_comp, supp_pos, supp_neg), names_to = "strategy", values_to = "value") %>% 
    mutate(strategy = factor(strategy, levels = c("reap_comp", "supp_pos", "supp_neg"))) %>% 
    mutate(strategy = plyr::mapvalues(strategy, from = c("reap_comp", "supp_pos", "supp_neg"), to = c("Reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")))

plt_age = 
    df_plt_age %>% 
    ggplot(aes(x = age, y = value, color = strategy)) +
    geom_smooth(method = "lm", se = T, size = 1.2) + 
    xlab("Age") + ylab("Value") +
    theme_minimal() +
    theme(
        axis.title = element_text(size = sas_axis_title, color = "black"),
        axis.text.y = element_text(size = sas_axis_text_y, color = "black"), 
        axis.text.x = element_text(size = sas_axis_text_x, face = "bold", color = "black"),
        legend.text = element_text(size = sas_legend_text),
        legend.title = element_text(size = sas_legend_title, face = "bold"),
        legend.position = "top", legend.box = "vertical"
    ) + 
    scale_y_continuous(n.breaks = 7, limits = c(1, 7)) +
    scale_x_continuous(breaks = seq(25, 75, 10), limits = c(25, 76)) +
    scale_color_manual(name = " ", values = c("#DF8F44FF", "#7601bee7", "#80796BFF")) 

# Income 
df_plt_income = 
    df_sub_psfd_2012 %>% 
    select(ses_salary_range, reap_comp, supp_pos, supp_neg) %>% 
    pivot_longer(cols = c(reap_comp, supp_pos, supp_neg), names_to = "strategy", values_to = "value") %>% 
    mutate(strategy = factor(strategy, levels = c("reap_comp", "supp_pos", "supp_neg"))) %>% 
    mutate(strategy = plyr::mapvalues(strategy, from = c("reap_comp", "supp_pos", "supp_neg"), to = c("Reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")))

plt_income =
    df_plt_income %>% 
    ggplot(aes(x = ses_salary_range, y = value, color = strategy)) +
    geom_smooth(method = "lm", se = T, size = 1.2) + 
    xlab("Income") + ylab("Value") +
    theme_minimal() +
    theme(
        axis.title.x = element_text(size = sas_axis_title, color = "black"),
        axis.title.y = element_blank(),
        axis.text.y = element_text(size = sas_axis_text_y, color = "black"), 
        axis.text.x = element_text(size = sas_axis_text_x, face = "bold", color = "black"),
        legend.text = element_text(size = sas_legend_text),
        legend.title = element_text(size = sas_legend_title, face = "bold"),
        legend.position = "top", legend.box = "vertical"
    ) + 
    scale_y_continuous(n.breaks = 7, limits = c(1, 7)) +
    scale_x_continuous(breaks = seq(0, 25, 5), limits = c(0, 23)) +
    scale_color_manual(name = " ", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"))
plt_income


plt_combine_reg = ggarrange(plt_age, plt_income, ncol = 2, common.legend = T)
plt_combine_all = ggarrange(plt_gender, plt_combine_reg, nrow = 2)
# ggsave(plt_combine_all, filename = "./analysis/sp2-desc/out/plt_demographics_er.pdf", width = 20, height = 14, dpi = 1200)
ggsave(plt_combine_all, filename = "./SAS_2025/poster_plt_demo.pdf", width = 28, height = 16, dpi = 1200)
