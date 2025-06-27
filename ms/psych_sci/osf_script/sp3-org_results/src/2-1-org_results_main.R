# This script extracts results from the Mplus output files for the RICPM models

library(tidyverse)
library(MplusAutomation)
library(varhandle)

# Read in model -----
## Base model -----
base_model_path = "sp2-ricpm_base/out"
ricpm_le_base = readModels(paste0(base_model_path, "/base_le.out"))
ricpm_health_base = readModels(paste0(base_model_path, "/base_health.out"))
ricpm_emo_base = readModels(paste0(base_model_path, "/base_emo.out"))

## Within-person -----
within_model_path = "sp2-ricpm_within/out"
ricpm_le_resid = readModels(paste0(within_model_path,"/resid_le.out"))
ricpm_health_resid = readModels(paste0(within_model_path, "/resid_health.out"))
ricpm_emo_resid = readModels(paste0(within_model_path, "/resid_emo.out"))

## Between-person -----
between_model_path = "sp2-ricpm_between/out"
ricpm_le_ri = readModels(paste0(between_model_path, "/ri_le.out"))
ricpm_health_ri = readModels(paste0(between_model_path, "/ri_health.out"))
ricpm_emo_ri = readModels(paste0(between_model_path, "/ri_emo.out"))

# Function extracting results -----
source("sp3-org_results/src/2-0-org_func.R")

# Cognitive WB -----
## Base model -----
ricpm_le_base$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_le_base$parameters$unstandardized %>% filter(str_detect(param,"WY[1-5]"))
ricpm_le_base %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"))
## Including ER -----
### Between-person -----
ricpm_le_ri$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_le_ri %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "T12"))

### Within-person -----
ricpm_le_resid$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
std = ricpm_le_resid$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) %>% filter(param %>% str_detect("T12"))
spe = std %>% filter(str_detect(param, "SUPP_P")) 
spe # suppression of positive emotions
spe %>% pull(est) %>% range %>% round(2)
sne = std %>% filter(str_detect(param, "SUPP_N"))
sne # suppression of negative emotions
sne %>% pull(est) %>% range %>% round(2)
reap = std %>% filter(str_detect(param, "REAP"))
reap # reappraisal 
reap %>% pull(est) %>% range %>% round(2)

# Affective WB -----
## Base model -----
ricpm_emo_base$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_emo_base$parameters$unstandardized %>% filter(str_detect(param,"WY[1-5]"))
ricpm_emo_base$parameters$stdyx.standardized %>% func_mark_p()

## Between-person -----
### Including ER -----
ricpm_emo_ri$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_emo_ri$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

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

# Physical health -----
## Base model -----
ricpm_health_base$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_health_base$parameters$unstandardized %>% filter(str_detect(param,"WY[1-5]"))
ricpm_health_base$parameters$stdyx.standardized %>% func_mark_p()

## Between-person -----
### Including ER -----
ricpm_health_ri$summaries[c("RMSEA_Estimate", "SRMR", "CFI")]
ricpm_health_ri$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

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
