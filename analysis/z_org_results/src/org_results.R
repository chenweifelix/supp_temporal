rm(list = ls())
library(tidyverse)
library(MplusAutomation)
library(varhandle)
library(sjPlot)
library(latex2exp)
library(ggsci)
# Read in model -----
## Base model -----
ricpm_le_base = readModels("analysis/sp9-ricpm_base/out/base_le.out")
ricpm_health_base = readModels("analysis/sp9-ricpm_base/out/base_health.out")
ricpm_emo_base = readModels("analysis/sp9-ricpm_base/out/base_emo.out")

## Within-person -----
ricpm_le_resid = readModels("analysis/sp9-ricpm_change/out/resid_le.out") 
ricpm_le_resid$errors
ricpm_health_resid = readModels("analysis/sp9-ricpm_change/out/resid_health.out")
ricpm_health_resid$errors
ricpm_emo_resid = readModels("analysis/sp9-ricpm_change/out/resid_emo.out")
ricpm_emo_resid$errors

# Model specification errors with gender -----
# Can ignore because gender is not the focal variable
ricpm_le_resid_clt = readModels("analysis/sp9-ricpm_change/out/resid_le_clt.out")
ricpm_le_resid_clt$errors
ricpm_health_resid_clt = readModels("analysis/sp9-ricpm_change/out/resid_health_clt.out")
ricpm_health_resid_clt$errors
ricpm_emo_resid_clt = readModels("analysis/sp9-ricpm_change/out/resid_emo_clt.out")
ricpm_emo_resid_clt$errors

ricpm_le_resid_ageMod = readModels("analysis/sp9-ricpm_change/out/resid_le_age.out")
ricpm_le_resid_ageMod$errors 
ricpm_health_resid_ageMod = readModels("analysis/sp9-ricpm_change/out/resid_health_age.out")
ricpm_health_resid_ageMod$errors
ricpm_emo_resid_ageMod = readModels("analysis/sp9-ricpm_change/out/resid_emo_age.out")
ricpm_emo_resid_ageMod$errors # Model specification errors with the interaction between reap and age, particualrly at W3

ricpm_le_resid_incMod = readModels("analysis/sp9-ricpm_change/out/resid_le_income.out")
ricpm_le_resid_incMod$errors
ricpm_health_resid_incMod = readModels("analysis/sp9-ricpm_change/out/resid_health_income.out")
ricpm_health_resid_incMod$errors
ricpm_emo_resid_incMod = readModels("analysis/sp9-ricpm_change/out/resid_emo_income.out")
ricpm_emo_resid_incMod$errors

ricpm_le_resid_genMod = readModels("analysis/sp9-ricpm_change/out/resid_le_gender.out")
ricpm_health_resid_genMod = readModels("analysis/sp9-ricpm_change/out/resid_health_gender.out")
ricpm_emo_resid_genMod = readModels("analysis/sp9-ricpm_change/out/resid_emo_gender.out")

## Between-person -----
ricpm_le_ri = readModels("analysis/sp9-ricpm_ri/out/ri_le.out")
ricpm_health_ri = readModels("analysis/sp9-ricpm_ri/out/ri_health.out")
ricpm_emo_ri = readModels("analysis/sp9-ricpm_ri/out/ri_emo.out")

ricpm_le_ri_clt = readModels("analysis/sp9-ricpm_ri/out/ri_le_clt.out")
ricpm_health_ri_clt = readModels("analysis/sp9-ricpm_ri/out/ri_le_clt.out")
ricpm_emo_ri_clt = readModels("analysis/sp9-ricpm_ri/out/ri_emo_clt.out")

ricpm_le_ri_ageMod = readModels("analysis/sp9-ricpm_ri/out/ri_le_age.out")
ricpm_health_ri_ageMod = readModels("analysis/sp9-ricpm_ri/out/ri_health_age.out")
ricpm_emo_ri_ageMod = readModels("analysis/sp9-ricpm_ri/out/ri_emo_age.out")

ricpm_le_ri_incMod = readModels("analysis/sp9-ricpm_ri/out/ri_le_income.out")
ricpm_health_ri_incMod = readModels("analysis/sp9-ricpm_ri/out/ri_health_income.out")
ricpm_emo_ri_incMod = readModels("analysis/sp9-ricpm_ri/out/ri_emo_income.out")

ricpm_le_ri_genMod = readModels("analysis/sp9-ricpm_ri/out/ri_le_gender.out")
ricpm_health_ri_genMod = readModels("analysis/sp9-ricpm_ri/out/ri_health_gender.out")
ricpm_emo_ri_genMod = readModels("analysis/sp9-ricpm_ri/out/ri_emo_gender.out")


# Function Extracting results -----
func_mark_p = function(tab){
    out = tab %>%
        mutate(across(everything(), \(x) ifelse(check.numeric(x), as.numeric(x), x)))%>% 
        mutate(sig = 
            ifelse(pval >= .10, " ", 
            ifelse(pval < .10 & pval >= .05, "†", 
            ifelse(pval < .05 & pval >= .01, "*", 
            ifelse(pval < .01 & pval >= .001, "**", 
            ifelse(pval < .001, "***", "NA")))))) 
    return(out)
}

func_extract_para = function(mod_out, standardize = T){    
    tab_para = mod_out$parameters
    if (standardize){
        tab_para_p = tab_para$stdyx.standardized
    }else{
        tab_para_p = tab_para$unstandardized
    }
    tab_para_p = func_mark_p(tab_para_p)
    return(tab_para_p)
}


# Cognitive WB -----
## Base model -----
ricpm_le_base$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_le_base$parameters$unstandardized %>% filter(str_detect(param,"WY[1-5]"))
ricpm_le_base %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"))
## Including ER -----
### Between-person -----
ricpm_le_ri$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_le_ri %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "T12"))

#### Including cov -----
ricpm_le_ri_clt %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "T12"))

#### Age moderation -----
ricpm_le_ri_ageMod %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_AGE"))

#### Income moderation -----
ricpm_le_ri_incMod %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_INC"))

#### Gender moderation -----
ricpm_le_ri_genMod %>% func_extract_para(., standardize = F) %>% filter(str_detect(param, "DIFF"))
sim_slopes = ricpm_le_ri_genMod %>% func_extract_para(., standardize = F) %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "T12_REAP_C"))
sdy = ricpm_le_ri_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "RIX") %>% pull(est)
sim_slopes %>% mutate(std_est = ifelse(Group == "G1", est/sdy[1], est/sdy[2]), .before = pval) %>% mutate(std_est = round(std_est, 2))

### Within-person -----
ricpm_le_resid$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
std = ricpm_le_resid$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
std %>% filter(str_detect(param, "SUPP_P")) %>% pull(est) %>% range %>% round(2)
std %>% filter(str_detect(param, "REAP")) %>% pull(est) %>% range %>% round(2)
std %>% filter(str_detect(param, "SUPP_N")) %>% pull(est) %>% range %>% round(2)

#### Including cov -----
std = ricpm_le_resid_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
std %>% filter(str_detect(param, "SUPP_P")) %>% pull(est) %>% range %>% round(2)
std %>% filter(str_detect(param, "REAP")) %>% pull(est) %>% range %>% round(2)
std %>% filter(str_detect(param, "SUPP_N")) %>% pull(est) %>% range %>% round(2)

#### Age moderation -----
ricpm_le_resid_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "_AGE"))
sim_slopes = ricpm_le_resid_ageMod$parameters$unstandardized %>% filter(str_detect(param, "REAPW1")) 
adj_p = p.adjust(sim_slopes$pval, method = "BH", n = nrow(sim_slopes)) %>% round(4)
sdy = ricpm_le_resid_ageMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WY1") %>% pull(est)
sim_slopes %>% mutate(std_est = est/sdy, adj_p = adj_p) %>% mutate(std_est = round(std_est, 2))

#### Income moderation ----- 
ricpm_le_resid_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
std = ricpm_le_resid_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
mod_est = std %>% filter(str_detect(param, "_INC"))
mod_est$est %>% range
#### Gender moderation -----
diff = ricpm_le_resid_genMod$parameters$unstandardized %>% filter(str_detect(param, "DIFF"))
diff$adj_p = p.adjust(diff$pval, method = "BH", n = nrow(diff)) %>% round(4)
diff$est %>% range


# Affective WB -----
## Base model -----
ricpm_emo_base$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_emo_base$parameters$unstandardized %>% filter(str_detect(param,"WY[1-5]"))
ricpm_emo_base$parameters$stdyx.standardized %>% func_mark_p()

## Between-person -----
### Including ER -----
ricpm_emo_ri$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_emo_ri$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

### Including cov -----
ricpm_emo_ri_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

### Age moderation -----
ricpm_emo_ri_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))

### Income moderation -----
ricpm_emo_ri_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))

### Gender moderation -----
para = ricpm_emo_ri_genMod$parameters$unstandardized %>% func_mark_p() 
diff = para %>% filter(str_detect(param, "DIFF"))
ricpm_emo_ri_genMod$parameters$stdyx.standardized %>% filter(str_detect(paramHeader,"ON"), str_detect(param, "REAP")) 

## Within-person -----
### Including ER -----
ricpm_emo_resid$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
std = ricpm_emo_resid$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
spe = std %>% filter(str_detect(param, "SUPP_P")) 
spe
spe %>% pull(est) %>% range %>% round(2)
sne = std %>% filter(str_detect(param, "SUPP_N"))
sne
sne %>% pull(est) %>% range %>% round(2)
reap = std %>% filter(str_detect(param, "REAP"))
reap
reap %>% pull(est) %>% range %>% round(2)

### Including cov -----
std = ricpm_emo_resid_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
std %>% filter(str_detect(param, "SUPP_P")) %>% pull(est) %>% range %>% round(2)
std %>% filter(str_detect(param, "REAP")) %>% pull(est) %>% range %>% round(2)
std %>% filter(str_detect(param, "SUPP_N")) %>% pull(est) %>% range %>% round(2)

### Age moderation ----- 
std = ricpm_emo_resid_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) %>% filter(str_detect(param, "_AGE")) 
adj_p = p.adjust(std$pval, method = "BH", n = nrow(std)) %>% round(4)
std$adj_p = adj_p
std

### Income moderation -----
std = ricpm_emo_resid_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) %>% filter(str_detect(param, "_INC")) 
range(std$est)

### Gender -----
diff = ricpm_emo_resid_genMod$parameters$unstandardized %>% filter(str_detect(param, "DIFF")) %>% func_mark_p() 
diff$adj_p = p.adjust(diff$pval, method = "BH", n = nrow(diff)) %>% round(4)
diff
std = ricpm_emo_resid_genMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
std %>% filter(str_detect(param, "REAP"))

# Physical health -----
## Base model -----
ricpm_health_base$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_health_base$parameters$unstandardized %>% filter(str_detect(param,"WY[1-5]"))
ricpm_health_base$parameters$stdyx.standardized %>% func_mark_p()
## Between-person -----
### Including ER -----
ricpm_health_ri$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_health_ri$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

### Including cov -----
ricpm_health_ri_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

### Age moderation -----
ricpm_health_ri_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
sim_slopes = ricpm_health_ri_ageMod$parameters$unstandardized %>% filter(str_detect(param, "SPE"))
sdy = ricpm_health_ri_ageMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "RIY") %>% pull(est)
sim_slopes$adj_p = p.adjust(sim_slopes$pval, method = "BH", n = nrow(sim_slopes)) %>% round(4)
sim_slopes %>% mutate(std_est = (est/sdy) %>% round(2), .before = pval) 

### Income moderation -----
ricpm_health_ri_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
sim_slopes = ricpm_health_ri_incMod$parameters$unstandardized %>% filter(str_detect(param, "SPE"))
sdy = ricpm_health_ri_incMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "RIY") %>% pull(est)
sim_slopes %>% mutate(std_est = (est/sdy) %>% round(2), .before = pval) 

### Gender moderation -----
para = ricpm_health_ri_genMod$parameters$unstandardized %>% func_mark_p()
diff = para %>% filter(str_detect(param, "DIFF"))
diff
sdy = ricpm_health_ri_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "RIX") %>% pull(est)
sim_slopes = para %>% filter(paramHeader == "RIX.ON", str_detect(param, "SUPP_P")) %>% mutate(std_est = ifelse(Group == "G1", est/sdy[1], est/sdy[2]) %>% round(2), .before = pval)
sim_slopes$adj_p = p.adjust(sim_slopes$pval, method = "BH", n = nrow(sim_slopes)) %>% round(4)
sim_slopes
## Within-person -----
### Including ER -----
ricpm_health_resid$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
std = ricpm_health_resid$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
spe = std %>% filter(str_detect(param, "SUPP_P")); spe
spe %>% pull(est) %>% range %>% round(2)
sne = std %>% filter(str_detect(param, "SUPP_N")); sne
sne %>% pull(est) %>% range %>% round(2)
reap = std %>% filter(str_detect(param, "REAP")); reap
reap %>% pull(est) %>% range %>% round(2)

### Including cov -----
std = ricpm_health_resid_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
std %>% filter(str_detect(param, "SUPP_P")) %>% pull(est) %>% range %>% round(2)
std %>% filter(str_detect(param, "REAP")) %>% pull(est) %>% range %>% round(2)
std %>% filter(str_detect(param, "SUPP_N")) %>% pull(est) %>% range %>% round(2)

### Age moderation -----
ricpm_health_resid_ageMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) %>% filter(str_detect(param, "_AGE"))
sim_slopes_age = ricpm_health_resid_ageMod$parameters$unstandardized %>% filter(str_detect(param, "SPEW1"))
sdy = ricpm_health_resid_ageMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WY1") %>% pull(est)
sim_slopes_age$adj_p = p.adjust(sim_slopes_age$pval, method = "BH", n = nrow(sim_slopes_age)) %>% round(4)
sim_slopes_age %>% mutate(std_est = (est/sdy) %>% round(2), .before = pval)

### Income moderation -----
mod_effects = ricpm_health_resid_incMod$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) %>% filter(str_detect(param, "_INC")); mod_effects
mod_effects %>% filter(str_detect(sig, "\\*"))

sim_slopes_reap = ricpm_health_resid_incMod$parameters$unstandardized %>% filter(str_detect(param, "REAPW1"))
sdy_w1 = ricpm_health_resid_incMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WY1") %>% pull(est)
sim_slopes_reap$adj_p = p.adjust(sim_slopes_reap$pval, method = "BH", n = nrow(sim_slopes_reap)) %>% round(4)
sim_slopes_reap %>% mutate(std_est = (est/sdy_w1) %>% round(2), .before = adj_p)

sim_slopes_spe = ricpm_health_resid_incMod$parameters$unstandardized %>% filter(str_detect(param, "SPEW2"))
sdy_w2 = ricpm_health_resid_incMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WY2") %>% pull(est)
sim_slopes_spe$adj_p = p.adjust(sim_slopes_spe$pval, method = "BH", n = nrow(sim_slopes_spe)) %>% round(4)
sim_slopes_spe %>% mutate(std_est = (est/sdy_w2) %>% round(2), .before = adj_p)

sim_slopes_sne = ricpm_health_resid_incMod$parameters$unstandardized %>% filter(str_detect(param, "SNEW2"))
sim_slopes_sne$adj_p = p.adjust(sim_slopes_sne$pval, method = "BH", n = nrow(sim_slopes_sne)) %>% round(4)
sim_slopes_sne %>% mutate(std_est = (est/sdy_w2) %>% round(2), .before = adj_p)

### Gender moderation -----
para = ricpm_health_resid_genMod$parameters$unstandardized %>% func_mark_p()
diff = ricpm_health_resid_genMod$parameters$unstandardized %>% filter(str_detect(param, "DIFF")) %>% func_mark_p()
sdy_w1 = ricpm_health_resid_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WX1") %>% pull(est)
sdy_w2 = ricpm_health_resid_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WX2") %>% pull(est)
sdy_w3 = ricpm_health_resid_genMod$parameters$stdyx.standardized %>% filter(paramHeader == "Residual.Variances" & param == "WX3") %>% pull(est)
sim_slopes_gender = para %>% filter(str_detect(param, "SUPP_P"), str_detect(paramHeader, "WX[1-3]")) 
sim_slopes_gender$adj_p = p.adjust(sim_slopes_gender$pval, method = "BH", n = nrow(sim_slopes_gender)) %>% round(4)
sim_slopes_gender$sdy = c(sdy_w1, sdy_w2, sdy_w3)
sim_slopes_gender %>% mutate(std_est = (est/sdy) %>% round(2), .before = adj_p) 

# Save -----
