# This script extracts results from the Mplus output files for the RICPM models
# with control variables included (i.e., gender, age, and income). 
# Gender has an estimation issue with respect to its standard error 
# but can be ignored because it is not the focal variable of interest.

library(tidyverse)
library(MplusAutomation)
library(varhandle)

# Read in model -----

## Within-person -----
within_model_path = "sp2-ricpm_within/out"

# Model specification errors with gender -----
# Can ignore because gender is not the focal variable
ricpm_le_resid_clt = readModels(paste0(within_model_path, "/resid_le_clt.out"))
ricpm_health_resid_clt = readModels(paste0(within_model_path, "/resid_health_clt.out"))
ricpm_emo_resid_clt = readModels(paste0(within_model_path, "/resid_emo_clt.out"))

## Between-person -----
between_model_path = "sp2-ricpm_between/out"

ricpm_le_ri_clt = readModels(paste0(between_model_path,"/ri_le_clt.out"))
ricpm_health_ri_clt = readModels(paste0(between_model_path, "/ri_le_clt.out"))
ricpm_emo_ri_clt = readModels(paste0(between_model_path, "/ri_emo_clt.out"))

source("sp3-org_results/src/2-0-org_func.R")

# Cognitive WB -----
## Including ER -----
### Between-person -----
#### Including cov -----
ricpm_le_ri_clt %>% func_extract_para() %>% filter(str_detect(paramHeader, "ON"), str_detect(param, "T12"))

### Within-person -----
#### Including cov -----
std = ricpm_le_resid_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON")) 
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
## Between-person -----
### Including ER -----
### Including cov -----
ricpm_emo_ri_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

## Within-person -----
### Including ER -----
### Including cov -----
std = ricpm_emo_resid_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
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
## Between-person -----
### Including ER -----
### Including cov -----
ricpm_health_ri_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_starts(param, "T12")) %>% filter(str_detect(paramHeader, "ON"))

## Within-person -----
### Including ER -----
#### Including cov -----
std = ricpm_health_resid_clt$parameters$stdyx.standardized %>% func_mark_p() %>% filter(str_detect(paramHeader, "ON"))
spe = std %>% filter(str_detect(param, "SUPP_P")) 
spe
spe %>% pull(est) %>% range %>% round(2)
sne = std %>% filter(str_detect(param, "SUPP_N"))
sne
sne %>% pull(est) %>% range %>% round(2)
reap = std %>% filter(str_detect(param, "REAP"))
reap
reap %>% pull(est) %>% range %>% round(2)

