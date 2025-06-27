# This script extracts results from the Mplus output files for the RICPM models
# that tested the moderating effects of gender, age, and income. 
# For binary variable (i.e., gender), a multigroup analysis was conducted, and a 
# significant "DIFF" parameter indicates a significant difference between males and 
# females. Only when the DIFF parameter is significant should the simple effects 
# be interpreted. Otherwise, the interpretation is based on the pooled sample (the
# primary analyses). DIFF is labeled based on the order in which the parameter is esitmated. 
# In the between-person model, DIFF1–3 represents the difference in suppression of 
# positive emoiotns, of negative emotions, and reappraisal, respectively,
# In the within-person model, DIFF1–3 represents the same strategies but at W1. 
# DIFF4–6 represents the same strategies but at W2, etc. 
# For continuous variables (i.e., age and income), moderating effects were tested by
# interactions between the continuous variables and emotion regulation strategies.
# Simple slopes analyses were conducted if significant interactions were found.
# p-values were adjusted with BH-method for simple slopes analyses. 

library(tidyverse)
library(MplusAutomation)
library(varhandle)
# Read in model -----
## Within-person -----
within_model_path = "sp2-ricpm_within/out"
ricpm_le_resid_ageMod = readModels(paste0(within_model_path, "/resid_le_age.out"))
ricpm_le_resid_ageMod$errors 
ricpm_health_resid_ageMod = readModels(paste0(within_model_path, "/resid_health_age.out"))
ricpm_health_resid_ageMod$errors
ricpm_emo_resid_ageMod = readModels(paste0(within_model_path, "/resid_emo_age.out"))
ricpm_emo_resid_ageMod$errors # Model specification errors with the interaction between reap and age, particualrly at W3

ricpm_le_resid_incMod = readModels(paste0(within_model_path, "/resid_le_income_mean.out"))
ricpm_le_resid_incMod$errors
ricpm_health_resid_incMod = readModels(paste0(within_model_path,"/resid_health_income_mean.out"))
ricpm_health_resid_incMod$errors
ricpm_emo_resid_incMod = readModels(paste0(within_model_path, "/resid_emo_income_mean.out"))
ricpm_emo_resid_incMod$errors

ricpm_le_resid_genMod = readModels(paste0(within_model_path, "/resid_le_gender.out"))
ricpm_le_resid_genMod$errors
ricpm_health_resid_genMod = readModels(paste0(within_model_path, "/resid_health_gender.out"))
ricpm_health_resid_genMod$errors
ricpm_emo_resid_genMod = readModels(paste0(within_model_path, "/resid_emo_gender.out"))
ricpm_emo_resid_genMod$errors

## Between-person -----
between_model_path = "sp2-ricpm_between/out"

ricpm_le_ri_ageMod = readModels(paste0(between_model_path, "/ri_le_age.out"))
ricpm_le_ri_ageMod$errors
ricpm_health_ri_ageMod = readModels(paste0(between_model_path, "/ri_health_age.out"))
ricpm_health_ri_ageMod$errors
ricpm_emo_ri_ageMod = readModels(paste0(between_model_path, "/ri_emo_age.out"))
ricpm_emo_ri_ageMod$errors

ricpm_le_ri_incMod = readModels(paste0(between_model_path, "/ri_le_income_mean.out"))
ricpm_le_ri_incMod$errors
ricpm_health_ri_incMod = readModels(paste0(between_model_path, "/ri_health_income_mean.out"))
ricpm_health_ri_incMod$errors
ricpm_emo_ri_incMod = readModels(paste0(between_model_path, "/ri_emo_income_mean.out"))
ricpm_emo_ri_incMod$errors

ricpm_le_ri_genMod = readModels(paste0(between_model_path, "/ri_le_gender.out"))
ricpm_le_ri_genMod$errors
ricpm_health_ri_genMod = readModels(paste0(between_model_path, "/ri_health_gender.out"))
ricpm_health_ri_genMod$errors
ricpm_emo_ri_genMod = readModels(paste0(between_model_path, "/ri_emo_gender.out"))
ricpm_emo_ri_genMod$errors

# Function extracting results -----
source("sp3-org_results/src/2-0-org_func.R")

# Cognitive WB -----
## Between-person -----
### Age moderation -----
ricpm_le_ri_ageMod %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_AGE")) # No significant interaction effects

### Income moderation -----
ricpm_le_ri_incMod %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_INC")) # No significant interaction effects

### Gender moderation -----
ricpm_le_ri_genMod %>% func_extract_para(., standardize = F) %>% filter(str_detect(param, "DIFF")) # Reapraisal has differnet effects across gender 
sim_slopes = ricpm_le_ri_genMod %>% func_extract_para(., standardize = F) %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "T12_REAP_C"))
sdy = ricpm_le_ri_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "RIX") %>% pull(est)
sim_slopes %>% mutate(std_est = ifelse(Group == "G1", est/sdy[1], est/sdy[2]), .before = pval) %>% mutate(std_est = round(std_est, 2))

### Within-person -----
### Age moderation -----
ricpm_le_resid_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_AGE")) # Significant interaction at W1
sim_slopes = ricpm_le_resid_ageMod$parameters$unstandardized %>% filter(str_detect(param, "REAPW1")) 
adj_p = p.adjust(sim_slopes$pval, method = "BH", n = nrow(sim_slopes)) %>% round(4)
sdy = ricpm_le_resid_ageMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WY1") %>% pull(est)
sim_slopes %>% mutate(std_est = est/sdy, adj_p = adj_p) %>% mutate(std_est = round(std_est, 2))

#### Income moderation ----- 
ricpm_le_resid_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_INC")) # No significant interaction effects

#### Gender moderation -----
diff = ricpm_le_resid_genMod$parameters$unstandardized %>% filter(str_detect(param, "DIFF"))
diff$adj_p = p.adjust(diff$pval, method = "BH", n = nrow(diff)) %>% round(4) # No significant interaction effects (after p-adjustment)
diff$est %>% range

# Affective WB -----
## Between-person -----
### Age moderation -----
ricpm_emo_ri_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_AGE")) # No significant interaction effects

### Income moderation -----
ricpm_emo_ri_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_INC")) # No significant interaction effects

### Gender moderation -----
para = ricpm_emo_ri_genMod$parameters$unstandardized %>% func_mark_p() 
diff = para %>% filter(str_detect(param, "DIFF")) # Significant interaction for reappraisal
ricpm_emo_ri_genMod$parameters$stdyx.standardized %>% filter(str_detect(paramHeader,"ON"), str_detect(param, "REAP")) 

## Within-person -----
### Age moderation ----- 
std = ricpm_emo_resid_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) %>% filter(str_detect(param, "_AGE")) 
adj_p = p.adjust(std$pval, method = "BH", n = nrow(std)) %>% round(4) 
std$adj_p = adj_p
std # No significant interaction effects after p-adjustment

### Income moderation -----
std = ricpm_emo_resid_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) %>% filter(str_detect(param, "_INC"))  # No significant interaction effects
range(std$est)

### Gender -----
diff = ricpm_emo_resid_genMod$parameters$unstandardized %>% filter(str_detect(param, "DIFF")) %>% func_mark_p() 
diff$adj_p = p.adjust(diff$pval, method = "BH", n = nrow(diff)) %>% round(4)
diff # Significant difference at W1 for reapraisal
std = ricpm_emo_resid_genMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "WX1.ON"))
std %>% filter(str_detect(param, "REAP"))

# Physical health -----
## Between-person -----
### Age moderation -----
ricpm_health_ri_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_AGE")) # Significant interaction for suppression of positive emotions 
sim_slopes = ricpm_health_ri_ageMod$parameters$unstandardized %>% filter(str_detect(param, "SPE"))
sdy = ricpm_health_ri_ageMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "RIY") %>% pull(est)
sim_slopes$adj_p = p.adjust(sim_slopes$pval, method = "BH", n = nrow(sim_slopes)) %>% round(4)
sim_slopes %>% mutate(std_est = (est/sdy) %>% round(2), .before = pval) 

### Income moderation -----
ricpm_health_ri_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_INC")) # Significant interaction for reappraisal
sim_slopes = ricpm_health_ri_incMod$parameters$unstandardized %>% filter(str_detect(param, "REAP"))
sdy = ricpm_health_ri_incMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "RIY") %>% pull(est)
sim_slopes %>% mutate(std_est = (est/sdy) %>% round(2), .before = pval) 

### Gender moderation -----
para = ricpm_health_ri_genMod$parameters$unstandardized %>% func_mark_p()
diff = para %>% filter(str_detect(param, "DIFF"))
diff # Significant difference for suppression of positive emotions 
sdy = ricpm_health_ri_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "RIX") %>% pull(est)
sim_slopes = para %>% filter(paramHeader == "RIX.ON", str_detect(param, "SUPP_P")) %>% mutate(std_est = ifelse(Group == "G1", est/sdy[1], est/sdy[2]) %>% round(2), .before = pval)
sim_slopes$adj_p = p.adjust(sim_slopes$pval, method = "BH", n = nrow(sim_slopes)) %>% round(4)
sim_slopes

## Within-person -----
### Age moderation -----
ricpm_health_resid_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) %>% filter(str_detect(param, "_AGE")) # significant interaction for suppression of positive emotions at W1
sim_slopes_age = ricpm_health_resid_ageMod$parameters$unstandardized %>% filter(str_detect(param, "SPEW1"))
sdy = ricpm_health_resid_ageMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WY1") %>% pull(est)
sim_slopes_age$adj_p = p.adjust(sim_slopes_age$pval, method = "BH", n = nrow(sim_slopes_age)) %>% round(4)
sim_slopes_age %>% mutate(std_est = (est/sdy) %>% round(2), .before = pval)

### Income moderation -----
mod_effects = ricpm_health_resid_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) %>% filter(str_detect(param, "_INC"))
mod_effects
mod_effects %>% filter(str_detect(sig, "\\*")) # Significant interaction for suppression of positive emotions at W2 and reappraisal at W1 and W2

sim_slopes_reap = ricpm_health_resid_incMod$parameters$unstandardized %>% filter(str_detect(param, "REAPW1"))
sdy_w1 = ricpm_health_resid_incMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WY1") %>% pull(est)
sim_slopes_reap$adj_p = p.adjust(sim_slopes_reap$pval, method = "BH", n = nrow(sim_slopes_reap)) %>% round(4)
sim_slopes_reap %>% mutate(std_est = (est/sdy_w1) %>% round(2), .before = adj_p)

sim_slopes_reap = ricpm_health_resid_incMod$parameters$unstandardized %>% filter(str_detect(param, "REAPW2"))
sdy_w2 = ricpm_health_resid_incMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WY2") %>% pull(est)
sim_slopes_reap$adj_p = p.adjust(sim_slopes_reap$pval, method = "BH", n = nrow(sim_slopes_reap)) %>% round(4)
sim_slopes_reap %>% mutate(std_est = (est/sdy_w1) %>% round(2), .before = adj_p)

sim_slopes_spe = ricpm_health_resid_incMod$parameters$unstandardized %>% filter(str_detect(param, "SPEW2"))
sdy_w2 = ricpm_health_resid_incMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WY2") %>% pull(est)
sim_slopes_spe$adj_p = p.adjust(sim_slopes_spe$pval, method = "BH", n = nrow(sim_slopes_spe)) %>% round(4)
sim_slopes_spe %>% mutate(std_est = (est/sdy_w2) %>% round(2), .before = adj_p)

### Gender moderation -----
para = ricpm_health_resid_genMod$parameters$unstandardized %>% func_mark_p()
diff = ricpm_health_resid_genMod$parameters$unstandardized %>% filter(str_detect(param, "DIFF")) %>% func_mark_p() # Significant difference for suppression of positive emotions at W1–3
sdy_w1 = ricpm_health_resid_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WX1") %>% pull(est) # The first value is males and the second females
sdy_w2 = ricpm_health_resid_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WX2") %>% pull(est)
sdy_w3 = ricpm_health_resid_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WX3") %>% pull(est)
sim_slopes_gender = para %>% filter(str_detect(param, "SUPP_P"), str_detect(paramHeader, "WX[1-3]")) 
sim_slopes_gender$adj_p = p.adjust(sim_slopes_gender$pval, method = "BH", n = nrow(sim_slopes_gender)) %>% round(4)
sim_slopes_gender$sdy = c(sdy_w1, sdy_w2, sdy_w3)
sim_slopes_gender %>% mutate(std_est = (est/sdy) %>% round(2), .before = adj_p) 