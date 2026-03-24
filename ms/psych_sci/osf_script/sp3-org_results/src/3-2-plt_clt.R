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
ricpm_le_resid_clt = readModels(paste0(within_out_path, "/resid_le_clt.out"))
ricpm_health_resid_clt = readModels(paste0(within_out_path, "/resid_health_clt.out"))
ricpm_emo_resid_clt = readModels(paste0(within_out_path, "/resid_emo_clt.out"))

## Between-person -----
between_out_path = "sp2-ricpm_between/out"
ricpm_le_ri_clt = readModels(paste0(between_out_path, "/ri_le_clt.out"))
ricpm_health_ri_clt = readModels(paste0(between_out_path, "/ri_le_clt.out"))
ricpm_emo_ri_clt = readModels(paste0(between_out_path, "/ri_emo_clt.out"))

# Extract info for plots -----
tab_ricpm_le_ri_clt_ci = ricpm_le_ri_clt$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))
tab_ricpm_health_ri_clt_ci = ricpm_health_ri_clt$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))
tab_ricpm_emo_ri_clt_ci = ricpm_emo_ri_clt$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

tab_ricpm_le_resid_clt_ci = ricpm_le_resid_clt$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))
tab_ricpm_health_resid_clt_ci = ricpm_health_resid_clt$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))
tab_ricpm_emo_resid_clt_ci = ricpm_emo_resid_clt$parameters[[5]] %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

# Plot -----
## plot font size parameters 
axis_title = 35
axis_text_x = 33
axis_text_y = 30
legend_text = 30
legend_title = 30
plot_title = 38

# Including cov -----
## 
### Resid -----
df_plt_resid_clt = 
    bind_rows(
        tab_ricpm_le_resid_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Cognitive", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_health_resid_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Physical", wave = rep(c("2012", "2014", "2016", "2018", "2020"), each = 3)),
        tab_ricpm_emo_resid_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Affective", wave = rep(c("2012", "2016", "2020"), each = 3))
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N"))) %>% 
    mutate(dv = factor(dv, levels = c("Cognitive", "Physical", "Affective"))) 

plt_resid_clt =
    df_plt_resid_clt %>%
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
    scale_y_continuous(breaks = seq(-.20, .35, .05), limits = c(-.25, .375), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top", labels = c("2012", "2014", "2016", "2018", "2020")) +
    scale_color_manual(name = "Emotion regulation measured in 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "Well-being indices") + 
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))
plt_resid_clt

### RI -----
df_plt_ri_clt = 
    bind_rows(
        tab_ricpm_le_ri_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Cognitive"),
        tab_ricpm_health_ri_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Physical"),
        tab_ricpm_emo_ri_clt_ci %>% filter(str_detect(param, "(SUPP)|(REAP)")) %>% mutate(dv = "Affective")
    ) %>% 
    mutate(term = factor(param, levels = c("T12_REAP_C", "T12_SUPP_P", "T12_SUPP_N"))) %>% 
    mutate(dv = factor(dv, levels = c("Cognitive", "Physical", "Affective")))

plt_ri_clt =
    df_plt_ri_clt %>% 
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
    scale_y_continuous(breaks = seq(-.205, .34, .05), limits = c(-.21, .35), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "bottom", labels = c("Reappraisal", "Suppression of \npositive emotions", "Suppression of \nnegative emotions")) +
    scale_color_manual(name = "Emotion regulation measured in 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "Well-being indices") + 
    guides(shape = guide_legend(order = 2)) 
plt_ri_clt

plt_clt_combine = ggpubr::ggarrange(plt_ri_clt, plt_resid_clt, ncol = 1, nrow = 2, common.legend = T, legend = "top")
ggsave(plt_clt_combine, filename = "sp3-org_results/out/plt_combine_model_clt.pdf", width = 25, height = 22, dpi = 1200)
