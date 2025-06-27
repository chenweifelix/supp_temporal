rm(list = ls())
library(tidyverse)
library(MplusAutomation)
library(varhandle)
library(sjPlot)
library(latex2exp)
library(ggsci)
# Read in model -----

## Within-person -----
within_out_path = "sp2-ricpm_within/out"
ricpm_le_resid = readModels(paste0(within_out_path, "/resid_le.out"))
ricpm_health_resid = readModels(paste0(within_out_path,"/resid_health.out"))
ricpm_emo_resid = readModels(paste0(within_out_path, "/resid_emo.out"))

## Between-person -----
between_out_path = "sp2-ricpm_between/out"
ricpm_le_ri = readModels(paste0(between_out_path, "/ri_le.out"))
ricpm_health_ri = readModels(paste0(between_out_path, "/ri_health.out"))
ricpm_emo_ri = readModels(paste0(between_out_path, "/ri_emo.out"))

# Extract info for plots -----
tab_ricpm_le_ri = ricpm_le_ri$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))
tab_ricpm_health_ri = ricpm_health_ri$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))
tab_ricpm_emo_ri = ricpm_emo_ri$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

tab_ricpm_le_resid_ci = ricpm_le_resid$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))
tab_ricpm_health_resid_ci = ricpm_health_resid$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))
tab_ricpm_emo_resid_ci = ricpm_emo_resid$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

# Plot -----
## plot font size parameters 
axis_title = 35
axis_text_x = 33
axis_text_y = 30
legend_text = 30
legend_title = 30
plot_title = 38

### Resid -----
df_plt_resid = 
    bind_rows(
        tab_ricpm_le_resid_ci %>% mutate(dv = "Cognitive", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_health_resid_ci %>% mutate(dv = "Physical", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_emo_resid_ci %>% mutate(dv = "Affective", wave = rep(c("2012", "2016", "2020"), each = 3))
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N"))) %>% 
    mutate(dv = factor(dv, levels = c("Cognitive", "Physical", "Affective"))) 

df_plt_resid %>% filter(param %>% str_detect("REAP") & str_detect(paramHeader, "WY1", negate = T)) %>% select(est) %>% range
df_plt_resid %>% filter(param %>% str_detect("SUPP_P") & str_detect(paramHeader, "WY1", negate = T)) %>% select(est) %>% range
df_plt_resid %>% filter(param %>% str_detect("SUPP_N") & str_detect(paramHeader, "WY1", negate = T)) %>% select(est) %>% range

plt_resid = 
    df_plt_resid %>%
    ggplot(aes(x=wave, y=est, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.2, .35, .05), color = "gray90", alpha = .8) +
    geom_vline(xintercept = c(1.5, 2.5, 3.5, 4.5), color = "gray70", linetype = "longdash") +
    geom_hline(yintercept=0, linetype="dashed", color = "black", linewidth=1, alpha = .4) +
    geom_pointrange(aes(ymin=low2.5, ymax=up2.5), position=position_dodge(width = .8), size = 1.2, fatten = 5, linewidth = 1.2) +
    theme_blank() +
    xlab("") + ylab(TeX("$\\beta$")) + ggtitle("Within-person variations in well-being") +
    theme(
        axis.title = element_text(size = axis_title, color = "black"),
        axis.text.y = element_text(size = axis_text_y, color = "black"), 
        axis.text.x = element_text(size = axis_text_x, face = "bold", color = "black"),
        legend.text = element_text(size = legend_text),
        legend.title = element_text(size = legend_title, face = "bold"),
        legend.position = "top", legend.box = "vertical", 
        plot.title = element_text(size = plot_title, color = "black", face = "bold", hjust = .5, vjust = -2)
    ) +
    scale_fill_manual(name = " ", values = pal_jama("default")(3)) +
    scale_y_continuous(breaks = seq(-.2, .35, .05), limits = c(-.2, .368), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top", labels = c("2012", "2014", "2016", "2018", "2020")) +
    scale_color_manual(name = "Emotion regulation measured in 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "Well-being indices") + 
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))
plt_resid

### RI -----
df_plt_ri = 
    bind_rows(
        tab_ricpm_le_ri %>% mutate(dv = "Cognitive"),
        tab_ricpm_health_ri %>% mutate(dv = "Physical"),
        tab_ricpm_emo_ri %>% mutate(dv = "Affective")
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N"))) %>% 
    mutate(dv = factor(dv, levels = c("Cognitive", "Physical", "Affective")))


plt_ri =
    df_plt_ri %>% 
    ggplot(aes(x=term, y=est, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.15, .30, .05), color = "gray90", alpha = .8) +
    geom_vline(xintercept = c(1.5, 2.5), color = "gray70", linetype = "longdash") +
    geom_hline(yintercept=0, linetype="dashed", color = "black", linewidth=1, alpha = .4) +
    geom_pointrange(aes(ymin=low2.5, ymax=up2.5), position=position_dodge(width = .8), size = 1.2, fatten = 5, linewidth = 1.2) +
    theme_blank() +
    xlab("") + ylab(TeX("$\\beta$")) + ggtitle("Between-person stability of well-being") +
    theme(
        axis.title = element_text(size = axis_title, color = "black"),
        axis.text.y = element_text(size = axis_text_y, color = "black"), 
        axis.text.x = element_blank(), 
        legend.text = element_text(size = legend_text),
        legend.title = element_text(size = legend_title, face = "bold"),
        legend.position = "top", legend.box = "vertical", 
        plot.title = element_text(size = plot_title, color = "black", face = "bold", hjust = .5, vjust = .5), 
        
    ) +
    scale_fill_manual(name = " ", values = pal_jama("default")(3)) +
    scale_y_continuous(breaks = seq(-.2, .30, .05), limits = c(-.17, .30), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "bottom", labels = c("Reappraisal", "Suppression of \npositive emotions", "Suppression of \nnegative emotions")) +
    scale_color_manual(name = "Emotion regulation measured in 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "Well-being indices") + 
    guides(shape = guide_legend(order = 2)) 

plt_ri

plt_combine = ggpubr::ggarrange(plt_ri, plt_resid, ncol = 1, nrow = 2, common.legend = T, legend = "top")
plt_combine
ggsave(plt_combine, filename = "sp3-org_results/out/plt_combine_model.pdf", width = 25, height = 22, dpi = 1200)


# Archive ----
# Other plots 
## Including cov -----
### Obs -----
df_plt_obs_clt = 
    bind_rows(
        tab_ricpm_le_obs_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Life evaluation (cognitive WB)", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)) ,
        tab_ricpm_health_obs_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Physical health", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_emo_obs_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Affective WB", wave = rep(c("2012", "2016", "2020"), each = 3))
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N"))) %>%
    mutate(dv = factor(dv, levels = c("Life evaluation (cognitive WB)", "Physical health", "Affective WB")))

plt_obs_clt = 
    df_plt_obs_clt %>% filter(wave != "2012") %>%
    ggplot(aes(x=wave, y=est, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.2, .3, .05), color = "gray90", alpha = .8) +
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
    scale_y_continuous(breaks = seq(-.2, .3, .05), limits = c(-.2, .3), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top", labels = c("2014 (observed values)", "2016 (observed values)", "2018 (observed values)", "2020 (observed values)")) +
    scale_color_manual(name = "ER measured in 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Pro-hedonic reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "WB indicies") + 
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))

### Resid -----
df_plt_resid_clt = 
    bind_rows(
        tab_ricpm_le_resid_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Life evaluation (cognitive WB)", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_health_resid_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Physical health", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_emo_resid_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Affective WB", wave = rep(c("2012", "2016", "2020"), each = 3))
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N")))%>% 
    mutate(dv = factor(dv, levels = c("Life evaluation (cognitive WB)", "Physical health", "Affective WB")))

plt_resid_clt =
    df_plt_resid_clt %>% filter(wave != "2012") %>%
    ggplot(aes(x=wave, y=est, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.25, .3, .05), color = "gray90", alpha = .8) +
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
    scale_y_continuous(breaks = seq(-.25, .3, .05), limits = c(-.25, .3), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top", labels = c("2014 (controlled for DV at t-1)", "2016 (controlled for DV at t-1)", "2018 (controlled for DV at t-1)", "2020 (controlled for DV at t-1)")) +
    scale_color_manual(name = "ER measured in 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Pro-hedonic reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "WB indicies") + 
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))

### RI -----
df_plt_ri_clt = 
    bind_rows(
        tab_ricpm_le_ri_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Life evaluation (cognitive WB)"),
        tab_ricpm_health_ri_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Physical health"),
        tab_ricpm_emo_ri_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Affective WB")
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N")))%>% 
    mutate(dv = factor(dv, levels = c("Life evaluation (cognitive WB)", "Physical health", "Affective WB")))

plt_ri_clt =
    df_plt_ri_clt %>% 
    ggplot(aes(x=term, y=est, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.20, .3, .05), color = "gray90", alpha = .8) +
    geom_vline(xintercept = c(1.5, 2.5), color = "gray70", linetype = "longdash") +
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
    scale_y_continuous(breaks = seq(-.20, .3, .05), limits = c(-.20, .3), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "bottom", labels = c("Pro-hedonic reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) +
    scale_color_manual(guide = "none", values = c("#DF8F44FF", "#7601bee7", "#80796BFF")) + 
    labs(shape = "WB indicies") + 
    guides(shape = guide_legend(order = 2))
plt_ri_clt

plt_clt_combine = ggpubr::ggarrange(plt_obs_clt, plt_resid_clt, ncol = 1, nrow = 2, common.legend = T, legend = "bottom")
ggsave(plt_clt_combine, filename = "./analysis/z_org_results/out/plt_clt_combine_ricpm.pdf", width = 23, height = 14, dpi = 1200)
ggsave(plt_ri_clt, filename = "./analysis/z_org_results/out/plt_ri_clt_ricpm.pdf", width = 23, height = 14, dpi = 1200)

## Age moderation -----
### Obs -----
df_plt_obs_ageMod = 
    bind_rows(
        tab_ricpm_le_obs_ageMod_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Life evaluation (cognitive WB)", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_health_obs_ageMod_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Physical health", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_emo_obs_ageMod_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Affective WB", wave = rep(c("2012", "2016", "2020"), each = 3))
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N"))) %>%
    mutate(dv = factor(dv, levels = c("Life evaluation (cognitive WB)", "Physical health", "Affective WB")))

plt_obs_ageMod = 
    df_plt_obs_ageMod %>% filter(wave != "2012") %>%
    ggplot(aes(x=wave, y=est, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.2, .3, .05), color = "gray90", alpha = .8) +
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
    scale_y_continuous(breaks = seq(-.2, .3, .05), limits = c(-.2, .3), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top", labels = c("2014 (observed values)", "2016 (observed values)", "2018 (observed values)", "2020 (observed values)")) +
    scale_color_manual(name = "ER measured at 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Pro-hedonic reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "WB indicies") + 
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))

### Resid -----
df_plt_resid_ageMod = 
    bind_rows(
        tab_ricpm_le_resid_ageMod_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Life evaluation (cognitive WB)", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_health_resid_ageMod_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Physical health", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_emo_resid_ageMod_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Affective WB", wave = rep(c("2012", "2016", "2020"), each = 3))
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N")))%>% 
    mutate(dv = factor(dv, levels = c("Life evaluation (cognitive WB)", "Physical health", "Affective WB")))

plt_resid_ageMod =
    df_plt_resid_ageMod %>% filter(wave != "2012") %>%
    ggplot(aes(x=wave, y=est, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.25, .3, .05), color = "gray90", alpha = .8) +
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
    scale_y_continuous(breaks = seq(-.25, .3, .05), limits = c(-.25, .3), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top", labels = c("2014 (controlled for DV at t-1)", "2016 (controlled for DV at t-1)", "2018 (controlled for DV at t-1)", "2020 (controlled for DV at t-1)")) +
    scale_color_manual(name = "ER measured at 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Pro-hedonic reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) +
    labs(shape = "WB indicies") +
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))