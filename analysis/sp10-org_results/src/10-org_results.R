rm(list = ls())
library(tidyverse)
library(huxtable)
library(MplusAutomation)
library(varhandle)

# Read in model -----
ricpm_le_resid = readModels("analysis/sp8-ricpm/src/mplus/ricpm_LE.out") 
ricpm_health_resid = readModels("analysis/sp8-ricpm/src/mplus/ricpm_health.out")
ricpm_emo_resid = readModels("analysis/sp8-ricpm/src/mplus/ricpm_emo.out")

ricpm_le_obs = readModels("analysis/sp9-ricpm_obs/src/mplus/ricpm_LE_obs.out") 
ricpm_health_obs = readModels("analysis/sp9-ricpm_obs/src/mplus/ricpm_health_obs.out")
ricpm_emo_obs = readModels("analysis/sp9-ricpm_obs/src/mplus/ricpm_emo_obs.out")

# Extract results -----
func_extract_para = function(mod_out){    
    tab_para = mod_out$parameters
    tab_para_p = 
        #tab_para[[1]] %>% # unstandardized
        tab_para[[4]] %>% # standardized
        mutate(across(everything(), \(x) ifelse(check.numeric(x), as.numeric(x), x)))%>% 
        mutate(sig = 
            ifelse(pval >= .10, " ", 
            ifelse(pval < .10 & pval >= .05, "†", 
            ifelse(pval < .05 & pval >= .01, "*", 
            ifelse(pval < .01 & pval >= .001, "**", 
            ifelse(pval < .001, "***", "NA")))))) 
    return(tab_para_p)
}

tab_ricpm_le_resid_p = func_extract_para(ricpm_le_resid) %>% filter(str_starts(param, "T12"))
tab_ricpm_health_resid_p = func_extract_para(ricpm_health_resid) %>% filter(str_starts(param, "T12"))
tab_ricpm_emo_resid_p = func_extract_para(ricpm_emo_resid) %>% filter(str_starts(param, "T12"))

tab_ricpm_le_obs_p = func_extract_para(ricpm_le_obs) %>% filter(str_starts(param, "T12"))
tab_ricpm_health_obs_p = func_extract_para(ricpm_health_obs) %>% filter(str_starts(param, "T12"))
tab_ricpm_emo_obs_p = func_extract_para(ricpm_emo_obs) %>% filter(str_starts(param, "T12"))

tab_ricpm_le_resid_ci = ricpm_le_resid$parameters[[5]] %>% filter(str_starts(param, "T12"))
tab_ricpm_health_resid_ci = ricpm_health_resid$parameters[[5]] %>% filter(str_starts(param, "T12"))
tab_ricpm_emo_resid_ci = ricpm_emo_resid$parameters[[5]] %>% filter(str_starts(param, "T12"))

tab_ricpm_le_obs_ci = ricpm_le_obs$parameters[[5]] %>% filter(str_starts(param, "T12"))
tab_ricpm_health_obs_ci = ricpm_health_obs$parameters[[5]] %>% filter(str_starts(param, "T12"))
tab_ricpm_emo_obs_ci = ricpm_emo_obs$parameters[[5]] %>% filter(str_starts(param, "T12"))

# Plot -----
df_plt_obs = 
    bind_rows(
        tab_ricpm_le_obs_ci %>% mutate(dv = "Life evaluation (cognitive WB)", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_health_obs_ci %>% mutate(dv = "Physical health", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_emo_obs_ci %>% mutate(dv = "Affective WB", wave = rep(c("2012", "2016", "2020"), each = 3))
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N"))) %>%
    mutate(dv = factor(dv, levels = c("Life evaluation (cognitive WB)", "Physical health", "Affective WB")))

plt_obs = 
    df_plt_obs %>% filter(wave != "2012") %>%
    ggplot(aes(x=wave, y=est, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.2, .25, .05), color = "gray90", alpha = .8) +
    geom_vline(xintercept = c(1.5, 2.5, 3.5), color = "gray70", linetype = "longdash") +
    geom_pointrange(aes(ymin=low2.5, ymax=up2.5), position=position_dodge(width = .8), size = 1.2, fatten = 5, linewidth = 1.2) +
    theme_blank() +
    xlab("") + ylab(TeX("$\\beta$")) +
    theme(
        axis.title = element_text(size = 22, color = "black"),
        axis.text.y = element_text(size = 18, color = "black"), 
        axis.text.x = element_text(size = 20, face = "bold", color = "black"),
        legend.text = element_text(size = 18),
        legend.title = element_text(size = 18, face = "bold"),
        legend.position = "top", legend.box = "vertical"
    ) +
    scale_fill_manual(name = " ", values = pal_jama("default")(3)) +
    scale_y_continuous(breaks = seq(-.2, .25, .05), limits = c(-.2, .25), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top", labels = c("2014 (observed values)", "2016 (observed values)", "2018 (observed values)", "2020 (observed values)")) +
    scale_color_manual(name = "ER measured at 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Pro-hedonic reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "WB indicies") + 
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))
plt_obs

df_plt_resid = 
    bind_rows(
        tab_ricpm_le_resid_ci %>% mutate(dv = "Life evaluation (cognitive WB)", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_health_resid_ci %>% mutate(dv = "Physical health", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_emo_resid_ci %>% mutate(dv = "Affective WB", wave = rep(c("2012", "2016", "2020"), each = 3))
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N"))) %>% 
    mutate(dv = factor(dv, levels = c("Life evaluation (cognitive WB)", "Physical health", "Affective WB"))) 

plt_resid = 
    df_plt_resid %>% filter(wave != "2012") %>%
    ggplot(aes(x=wave, y=est, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.2, .25, .05), color = "gray90", alpha = .8) +
    geom_vline(xintercept = c(1.5, 2.5, 3.5), color = "gray70", linetype = "longdash") +
    geom_pointrange(aes(ymin=low2.5, ymax=up2.5), position=position_dodge(width = .8), size = 1.2, fatten = 5, linewidth = 1.2) +
    theme_blank() +
    xlab("") + ylab(TeX("$\\beta$")) +
    theme(
        axis.title = element_text(size = 22, color = "black"),
        axis.text.y = element_text(size = 18, color = "black"), 
        axis.text.x = element_text(size = 20, face = "bold", color = "black"),
        legend.text = element_text(size = 18),
        legend.title = element_text(size = 18, face = "bold"),
        legend.position = "top", legend.box = "vertical"
    ) +
    scale_fill_manual(name = " ", values = pal_jama("default")(3)) +
    scale_y_continuous(breaks = seq(-.2, .25, .05), limits = c(-.2, .25), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top", labels = c("2014 (controlled for DV at t-1)", "2016 (controlled for DV at t-1)", "2018 (controlled for DV at t-1)", "2020 (controlled for DV at t-1)")) +
    scale_color_manual(name = "ER measured at 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Pro-hedonic reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "WB indicies") + 
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))
plt_resid

plt_combine = ggpubr::ggarrange(plt_obs, plt_resid, ncol = 1, nrow = 2, common.legend = T, legend = "bottom")
ggsave(plt_combine, filename = "./SAS_2025/plt_combine_ricpm.pdf", width = 23, height = 14, dpi = 1200)
