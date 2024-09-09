rm(list=ls())
#Load packages#####
library(tidyverse)
library(hausekeep)
library(rstatix)
library(Hmisc)
library(hausekeep)
library(readr) 
library(gghalves)
library(meta)
library(metafor)
library(pwr)
library(ggsignif)
library(ggplot2)
library(ggpubr)
library(lavaan) # CFA to get omega 
library(semTools)
library(MBESS)
library(reghelper)
#####
#load("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/2023-05-12.RData")

#Load the datasets####
df_temporal = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Temporal Data/Final df.csv")
df_thesis = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Semester 3/WB/df with z.csv")
df_dyad = read.csv("~/Desktop/Academy/NTU/Dyad Data/0910 Dyad Data.csv")
df_moral = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/df_moral2.csv")
load("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/MIDUS/MIDUS 2 R/DS0001/28683-0001-Data.rda")
df_MIDUS_2wave = da28683.0001 #Midlife in the United States (MIDUS 2): Neuroscience Project, 2004-2009.
load("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/MIDUS/MIDUS 2 R/MIDUS2-Projet1/DS0001/04652-0001-Data.rda") #MIDUS2: Project 1: 
df_MIDUS_2wave_all = da04652.0001
load("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/MIDUS/Refresher R/DS0001/37094-0001-Data.rda")
df_MIDUS_refresher = da37094.0001 #MIDUS refresher: Neuroscience Project, 2012-2016
load("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/MIDUS/MIDUS-refresher-1-R/DS0001/36532-0001-Data.rda")
df_MIDUS_refresher_all = da36532.0001 
load("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/Common cold project/ICPSR_36365/DS0005/36365-0005-Data.rda")
df_commoncold = da36365.0005 
rm(da28683.0001,da37094.0001, da36532.0001, da04652.0001,da36365.0005) 
df_us_new = haven::read_sav("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/US new sample/ERQ wellbeing (US)_May 12, 2023_02.59.sav")

# Rename the var names for consistency reason ####
## Temporal----
df_temporal = 
  df_temporal %>% 
  mutate(
    #T2 suppression
    supp_original_t2 = t2erq_suppression, 
    supp_general_t2 = rowMeans(select(df_temporal, t2erq2, t2erq6)), 
    supp_pos_t2 = t2erq4, supp_neg_t2 = t2erq9,
    #T3 suppression 
    supp_original_t3 = t3erq_suppression, 
    supp_general_t3 = rowMeans(select(df_temporal, t3erq2, t3erq6)), 
    supp_pos_t3 = t3erq4, supp_neg_t3 = t2erq9,
    #PANA 
    pana_pa_t2 = t2pana_pa, pana_na_t2 = t2pana_na, 
    pana_pa_t3 = t3pana_pa, pana_na_t3 = t3pana_na,
    #SWLS 
    swls_t2 = t2swls_total, swls_t3 = t3swls_total,
    #swb 
    swb_t2 = t2_swb, swb_t3 = t3_swb, 
    #PSS 
    pss_total_t2 = t2pss_total, pss_total_t3 = t3pss_total, 
    #COPE  @t2
    cope_distraction_t2 = t2cope_distraction, cope_actcope_t2 = t2cope_actcope, 
    cope_deny_t2 = t2cope_deny, cope_substance_t2 = t2cope_substance, 
    cope_emotionalsupport_t2 = t2cope_emotionalsupport, cope_instrumentalsupport_t2 = t2cope_instrumentalsupport, 
    cope_behavioraldisengagement_t2 = t2cope_behavioraldisengagement, cope_venting_t2 = t2cope_venting,
    cope_posrefram_t2 = t2cope_posrefram, cope_plan_t2 = t2cope_plan, cope_humor_t2 = t2cope_humor, 
    cope_accept_t2 = t2cope_accept, cope_religion_t2 = t2cope_religion, cope_selfblame_t2 = t2cope_selfblame, 
    #COPE @t3
    cope_distraction_t3 = t3cope_distraction, cope_actcope_t3 = t3cope_actcope, 
    cope_deny_t3 = t3cope_deny, cope_substance_t3 = t3cope_substance, 
    cope_emotionalsupport_t3 = t3cope_emotionalsupport, cope_instrumentalsupport_t3 = t3cope_instrumentalsupport, 
    cope_behavioraldisengagement_t3 = t3cope_behavioraldisengagement, cope_venting_t3 = t3cope_venting,
    cope_posrefram_t3 = t3cope_posrefram, cope_plan_t3 = t3cope_plan, cope_humor_t3 = t3cope_humor, 
    cope_accept_t3 = t3cope_accept, cope_religion_t3 = t3cope_religion, cope_selfblame_t3 = t3cope_selfblame, 
    #scs 
    scs_independent_t3 = t3scs_independent, scs_interdependent_t3 = t3scs_interdependent
    )
## thesis-----
df_thesis = 
  df_thesis %>% 
  rename(supp_pos = `pos_supp`, supp_neg = `neg_supp`,
         `pwb_total_comp` = pwb_total,
         pwb_auto_comp = `pwb_Autonomy`, pwb_mastery_comp = `pwb_Mastery`, 
         pwb_growth_comp = `pwb_Growth`,pwb_rel_comp = `pwb_Relations`, 
         pwb_meaning_comp = `pwb_Meaning`,
         scs_independent = `scs_Independet`, scs_interdependent = `scs_Interdependent`)

### 2022.09.27. Compute self-acceptance ----

df_thesis = 
  df_thesis %>% 
  mutate(pwb_accept_comp = pwb_meaning_comp,
         pwb3 = as.numeric(pwb3), pwb7r = as.numeric(pwb7r), pwb10r = as.numeric(pwb10r), 
         pwb_meaning_comp = rowMeans(select(., pwb3, pwb7r, pwb10r)) %>% round(3)) 

df_thesis = df_thesis %>% 
  mutate(across(matches("comp$"), scale, scale = T, .names = "z_{col}"))

## dyad -----
df_dyad = 
  df_dyad %>% 
  mutate(supp_original_a = erq_suppression_a, supp_original_p = erq_suppression_p, 
         supp_general_a = rowMeans(select(df_dyad, erq2, erq6)), #I don't neeed partner's effect
         supp_pos_a = pos_supp_a, supp_neg_a = neg_supp_a,
         supp_pos_p = pos_supp_p, supp_neg_p = neg_supp_p)

## moral ----
df_moral = 
  df_moral %>% 
  mutate(
    supp_original = ERQsupp, supp_general = rowMeans(select(df_moral, erq2, erq6)), 
    supp_pos = pos_supp, supp_neg = neg_supp, 
    swls = SWLS, 
    scs_independent = SCSin, scs_interdependent = SCSinter, 
    pwb_relations = PWBrela, 
    pana_pa = MeanPA, pana_na = MeanNA)
## MIDUS ----
df_MIDUS_2wave = 
  df_MIDUS_2wave %>% 
  mutate(
    #ERQ
    supp_original = B5SES,
    supp_pos = B5SES04, supp_neg = B5SES09, 
    supp_general = rowMeans(select(df_MIDUS_2wave, B5SES02, B5SES06)),
    #dispositional PA scale
    dispa_contentment = B5SDPC,dispa_joy = B5SDPJ, dispa_love = B5SDPL, dispa_compassion = B5SDPO, dispa_gratitude = B5SDPG,
    dispa_hope = B5SDPH, dispa_desire = B5SDPD, dispa_pride = B5SDPP, dispa_amusement = B5SDPA,
    dispa_awe = B5SDPW, dispa_interest = B5SDPI,
    
    #PANAS
    pana_pa_general = B5SPGP,pana_na_general = B5SPGN, #general form
    pana_pa_t1 = B5SP1P,pana_na_t1 = B5SP1N, #"now" form @t1
    pana_pa_t2 = B5SP2P,pana_na_t2 = B5SP2N, #"now" form @t2
    
    #trait anxiety
    trait_anx = B5SST, #trait form
    state_anx_t1 = B5SS1, #"now" form @t1
    state_anx_t2 = B5SS2) %>%  #"now" form @t2
    
    mutate(dispa_all = rowSums(select(., starts_with("dispa_")), na.rm = T))

df_MIDUS_2wave_merge = 
  df_MIDUS_2wave_all %>% 
  transmute(
    M2ID = M2ID, 
    Month_1 = B1PIDATE_MO, Year_1 = B1PIDATE_YR, Race = B1PF7A,
    satis_comp = B1SSATIS, satis_comp2 = B1SSATIS2, 
    satis_health = B1SA1, satis_work = B1SF1, satis_money = B1SG1, 
    satis_child = B1SK1, satis_rel = B1SL1, satis_overall = B1SQ1, 
    
    self_esteem_comp = B1SESTEE, 
    self_esteem1 = B1SE4M, self_esteem2 = B1SE4N, self_esteem3 = B1SE4O, self_esteem4 = B1SE4P, 
    self_esteem5 = B1SE4Q, self_esteem6 = B1SE4R, self_esteem7 = B1SE4S, 
    
    pwb_auto_comp2 = B1SPWBA2, 
    pwb_auto1 = B1SE1A, pwb_auto2 = B1SE1G, pwb_auto3 = B1SE1M, pwb_auto4 = B1SE1S, 
    pwb_auto5 = B1SE1Y, pwb_auto6 = B1SE1EE, pwb_auto7 = B1SE1KK, 
    
    pwb_mastery_comp2 = B1SPWBE2, 
    pwb_mastery1 = B1SE1B, pwb_mastery2 = B1SE1H, pwb_mastery3 = B1SE1N, pwb_mastery4 = B1SE1T, 
    pwb_mastery5 = B1SE1Z, pwb_mastery6 = B1SE1FF, pwb_mastery7 = B1SE1LL, 
    
    pwb_growth_comp2 = B1SPWBG2, 
    pwb_growth1 = B1SE1C, pwb_growth2 = B1SE1I, pwb_growth3 = B1SE1O, pwb_growth4 = B1SE1U, 
    pwb_growth5 = B1SE1AA, pwb_growth6 = B1SE1GG, pwb_growth7 = B1SE1MM, 
    
    pwb_rel_comp2 = B1SPWBR2, 
    pwb_rel1 = B1SE1D, pwb_rel2 = B1SE1J, pwb_rel3 = B1SE1P, pwb_rel4 = B1SE1V, 
    pwb_rel5 = B1SE1BB, pwb_rel6 = B1SE1HH, pwb_rel7 = B1SE1NN, 
    
    pwb_purpose_comp2 = B1SPWBU2, 
    pwb_purpose1 = B1SE1E, pwb_purpose2 = B1SE1K, pwb_purpose3 = B1SE1Q, pwb_purpose4 = B1SE1W, 
    pwb_purpose5 = B1SE1CC, pwb_purpose6 = B1SE1OO, pwb_purpose7 = B1SE1QQ, 
    
    pwb_accept_comp2 = B1SPWBS2, 
    pwb_accept1 = B1SE1F, pwb_accept2 = B1SE1L, pwb_accept3 = B1SE1R, pwb_accept4 = B1SE1X, 
    pwb_accept5 = B1SE1DD, pwb_accept6 = B1SE1JJ, pwb_accept7 = B1SE1PP, 
    
    social_int_comp = B1SSWBSI, 
    soc_int1 = B1SH16B,soc_int2 = B1SH16F,soc_int3 = B1SH16K,
    
    fam_support_comp = B1SKINPO, 
    fam_support1 = B1SJ2A, fam_support2 = B1SJ2B, fam_support3 = B1SJ2C, fam_support4 = B1SJ2D, 
    fam_strain_comp = B1SKINNE, 
    fam_strain1 = B1SJ2G, fam_strain2 = B1SJ2H, fam_strain3 = B1SJ2I, fam_strain4 = B1SJ2J, 
    
    friend_support_comp = B1SFDSPO, 
    friend_support1 = B1SJ4A, friend_support2 = B1SJ4B, friend_support3 = B1SJ4C, friend_support4 = B1SJ4D,
    friend_strain_comp = B1SFDSNE, 
    friend_strain1 = B1SJ4E, friend_strain2 = B1SJ4F, friend_strain3 = B1SJ4G, friend_strain4 = B1SJ4H,
    
    scs_inter_comp = B1SINTER, scs_inter1 = B1SE4V, scs_inter2 = B1SE4W, scs_inter3 = B1SE4Y, 
    scs_inde_comp = B1SINDEP, scs_inde1 = B1SE4T, scs_inde2 = B1SE4U, scs_inder3 = B1SE4X
  ) %>% 
  right_join(., df_MIDUS_2wave, by = "M2ID") %>% 
  mutate(across(.cols = c(supp_pos, supp_neg, scs_inter_comp, scs_inde_comp), .fns = scale, scale = T, .names = "z_{.col}")) %>% 
  mutate(across(where(is.factor), function(x) str_extract(x, "\\([0-9]"))) %>%
  mutate(across(everything(), function(x) str_remove_all(x, "\\("))) %>% 
  mutate(across(everything(), function(x) as.numeric(x))) %>% 
  mutate(pwb_auto1_r = 8 - pwb_auto1, pwb_auto2_r = 8-pwb_auto2, pwb_auto4_r = 8-pwb_auto4,pwb_auto7_r = 8-pwb_auto7,
         pwb_mastery1_r = 8-pwb_mastery1, pwb_mastery4_r = 8-pwb_mastery4, pwb_mastery7_r = 8-pwb_mastery7,
         pwb_growth2_r = 8-pwb_growth2, pwb_growth4_r = 8-pwb_growth4, pwb_growth5_r = 8-pwb_growth5, 
         pwb_rel1_r = 8-pwb_rel1, pwb_rel4_r = 8-pwb_rel4, pwb_rel5_r = 8-pwb_rel5, pwb_rel7_r = 8-pwb_rel7, 
         pwb_purpose2_r = 8-pwb_purpose2, pwb_purpose5_r = 8-pwb_purpose5, pwb_purpose6 = 8-pwb_purpose6, 
         pwb_accept1_r = 8-pwb_accept1, pwb_accept2_r = 8-pwb_accept2, pwb_accept4_r = 8-pwb_accept4, pwb_accept7_r = 8-pwb_accept7, 
  ) %>% 
  mutate(pwb_all_comp2 = rowMeans(across(matches("pwb_.*_comp2")), na.rm = T))


df_MIDUS_refresher = 
  df_MIDUS_refresher %>%
  mutate(
    #ERQ
    supp_original = RA5SES, 
    supp_general = rowMeans(select(df_MIDUS_refresher,RA5SES02,RA5SES06)),
    supp_pos = RA5SES04, supp_neg = RA5SES09, 
    #dispositional affect
    dispa_joy = RA5SDPJ , dispa_love = RA5SDPL, dispa_compassion = RA5SDPO, dispa_gratitude = RA5SDPG,
    dispa_contentment = RA5SDPC, dispa_hope = RA5SDPH, dispa_desire = RA5SDPD, dispa_pride = RA5SDPP, 
    dispa_amusement = RA5SDPA,dispa_awe = RA5SDPW, dispa_interest = RA5SDPI, 
    #PANA 
    pana_pa_general = RA5SPGP, pana_na_general = RA5SPGN, #gneral PA
    pana_pa_t1 = RA5SP1P, pana_na_t1 = RA5SP1N, #"now" @t1
    pana_pa_t2 = RA5SP2P, pana_na_t2 = RA5SP2N, #"now" @t2
    #trait anx 
    trait_anx = RA5SST, 
    #state anx 
    state_anx_t1 = RA5SS1, state_anx_t2 = RA5SS2,
    #IRI 
    iri_fantasy = RA5SIRFS, iri_ec = RA5SIREC, iri_pt = RA5SIRPT, iri_pd = RA5SIRPD) %>%  #fantasy, empathic concern, perspective taking, personal distress
  mutate(
      dispa_all = rowSums(select(., starts_with("dispa_")), na.rm = T), 
      iri_all = rowSums(select(., starts_with("iri_")), na.rm = T)
    )

df_MIDUS_refresher_merge = 
  df_MIDUS_refresher_all %>% 
  transmute(
    MRID = MRID, Month_1 = RA1PIDATE_MO, Year_1 = RA1PIDATE_YR, Race = RA1PF7A, 
    satis_comp = RA1SSATIS, satis_comp2 = RA1SSATIS2,
    satis_overall = RA1SR1, satis_rel = RA1SM2, satis_child = RA1SL2, 
    satis_money = RA1SH1, satis_work = RA1SG1, satis_health = RA1SA1, 
    
    self_esteem_comp = RA1SESTEE, self_esteem1 = RA1SF4M, self_esteem2 = RA1SF4N, self_esteem3 = RA1SF4O,
    self_esteem4 = RA1SF4P, self_esteem5 = RA1SF4Q, self_esteem6 = RA1SF4R, self_esteem7 = RA1SF4S, 
    
    pwb_auto_comp1 = RA1SPWBA1,pwb_auto_comp2 = RA1SPWBA2, 
    pwb_auto1 = RA1SF1A, pwb_auto2 = RA1SF1G, pwb_auto3 = RA1SF1M, 
    pwb_auto4 = RA1SF1S, pwb_auto5 = RA1SF1Y, pwb_auto6 = RA1SF1EE, pwb_auto7 = RA1SF1KK, 
    
    pwb_mastery_comp1 = RA1SPWBE1, pwb_mastery_comp2 = RA1SPWBE2, 
    pwb_mastery1 = RA1SF1B, pwb_mastery2 = RA1SF1H, pwb_mastery3 = RA1SF1N, 
    pwb_mastery4 = RA1SF1T, pwb_mastery5 = RA1SF1Z, pwb_mastery6 = RA1SF1FF, pwb_mastery7 = RA1SF1LL, 
    
    
    pwb_growth_comp1 = RA1SPWBG1, pwb_growth_comp2 = RA1SPWBG2, 
    pwb_growth1 = RA1SF1C, pwb_growth2 = RA1SF1I, pwb_growth3 = RA1SF1O, 
    pwb_growth4 = RA1SF1U, pwb_growth5 = RA1SF1AA, pwb_growth6 = RA1SF1GG, pwb_growth7 = RA1SF1MM, 
    
    
    pwb_rel_comp1 = RA1SPWBR1, pwb_rel_comp2 = RA1SPWBR2, 
    pwb_rel1 = RA1SF1D, pwb_rel2 = RA1SF1J, pwb_rel3 = RA1SF1P, 
    pwb_rel4 = RA1SF1V, pwb_rel5 = RA1SF1BB, pwb_rel6 = RA1SF1HH, pwb_rel7 = RA1SF1NN, 
    
    
    pwb_purpose_comp1 = RA1SPWBU1, pwb_purpose_comp2 = RA1SPWBU2,
    pwb_purpose1 = RA1SF1E, pwb_purpose2 = RA1SF1K, pwb_purpose3 = RA1SF1Q, 
    pwb_purpose4 = RA1SF1W, pwb_purpose5 = RA1SF1CC, pwb_purpose6 = RA1SF1OO, pwb_purpose7 = RA1SF1QQ, 
    
    
    pwb_accept_comp1 = RA1SPWBS1, pwb_accept_comp2 = RA1SPWBS2,
    pwb_accept1 = RA1SF1F, pwb_accept2 = RA1SF1L, pwb_accept3 = RA1SF1R, 
    pwb_accept4 = RA1SF1X, pwb_accept5 = RA1SF1DD, pwb_accept6 = RA1SF1JJ, pwb_accept7 = RA1SF1PP, 
    
    
    social_int_comp = RA1SSWBSI, social_int1 = RA1SI16B, social_int2 = RA1SI16F, social_int3 = RA1SI16K,
    
    fam_support_comp = RA1SKINPO, fam_support1 = RA1SK4A, fam_support2 = RA1SK4B, fam_support3 = RA1SK4C, fam_support4 = RA1SK4D,
    fam_strain_comp = RA1SKINNE, fam_strain1 = RA1SK4E, fam_strain2 = RA1SK4F, fam_strain3 = RA1SK4G, fam_strain4 = RA1SK4H,
    
    friend_support_comp = RA1SFDSPO, friend_support1 = RA1SK8A, friend_support2 = RA1SK8B, friend_support3 = RA1SK8C, friend_support4 = RA1SK8D,
    friend_strain_comp = RA1SFDSNE, friend_strain1 = RA1SK8E, friend_strain2 = RA1SK8F, friend_strain3 = RA1SK8G, friend_strain4 = RA1SK8H, 
    
    scs_inter_comp = RA1SINTER, scs_inter1 = RA1SF4V, scs_inter2 = RA1SF4W, scs_inter3 = RA1SF4Y, 
    scs_inde_comp = RA1SINDEP, scs_inde1 = RA1SF4T, scs_inde2 = RA1SF4U, scs_inder3 = RA1SF4X, 
    ) %>% 
  right_join(., df_MIDUS_refresher, by = "MRID") %>% 
  mutate(across(.cols = c(supp_pos, supp_neg, scs_inter_comp, scs_inde_comp), .fns = scale, scale = T, .names = "z_{.col}")) %>% 
  mutate(across(where(is.factor), function(x) str_extract(x, "\\([0-9]"))) %>%
  mutate(across(everything(), function(x) str_remove_all(x, "\\("))) %>% 
  mutate(across(everything(), as.numeric)) %>% 
  mutate(pwb_auto1_r = 8 - pwb_auto1, pwb_auto2_r = 8-pwb_auto2, pwb_auto4_r = 8-pwb_auto4,pwb_auto7_r = 8-pwb_auto7,
         pwb_mastery1_r = 8-pwb_mastery1, pwb_mastery4_r = 8-pwb_mastery4, pwb_mastery7_r = 8-pwb_mastery7,
         pwb_growth2_r = 8-pwb_growth2, pwb_growth4_r = 8-pwb_growth4, pwb_growth5_r = 8-pwb_growth5, 
         pwb_rel1_r = 8-pwb_rel1, pwb_rel4_r = 8-pwb_rel4, pwb_rel5_r = 8-pwb_rel5, pwb_rel7_r = 8-pwb_rel7, 
         pwb_purpose2_r = 8-pwb_purpose2, pwb_purpose5_r = 8-pwb_purpose5, pwb_purpose6 = 8-pwb_purpose6, 
         pwb_accept2_r = 8-pwb_accept2, pwb_accept4_r = 8-pwb_accept4, pwb_accept7_r = 8-pwb_accept7, 
         ) %>% 
  mutate(pwb_all_comp2 = rowMeans(across(matches("pwb_.*_comp2")), na.rm = T))

df_commoncold =
  df_commoncold %>% 
  mutate(across(everything(), as.numeric)) %>% 
  mutate(
    supp_original = rowMeans(select(., ERQ2,ERQ4,ERQ6,ERQ9)),
    supp_pos = ERQ4, supp_neg = ERQ9, 
    supp_general = rowMeans(select(., ERQ2, ERQ6)),
    
    pss_comp = PSS10TOT, #Perceived Stress Scale
    
    pwb_comp = PWB_TOTAL,   #Ryff Scales of Psychological Well-Being  # Don't have autonomy 
    pwb_accept_comp = PWB_ACCEPT, 
    pwb_mastery_comp = PWB_MASTERY,
    pwb_rel_comp = PWB_POSRELAT, 
    pwb_purpose_comp = PWB_PURPOSE,
    
    tas_comp = TAS20TOTAL, #Toronto Alexithymia Scale 
    tas_ident_comp = TAS20IDENT, #TAS: Toronto Alexithymia Scale - Difficulty Identifying Emotions 
    tas_desc_comp = TAS20DESC, #TAS: Toronto Alexithymia Scale - Difficulty Describing Emotions
    tas_extrn_comp = TAS20EXTRN, #TAS: Toronto Alexithymia Scale - Externally Oriented Thinking
    
    pcom_comp = PCOM_TOTAL, # Perceived Community #Loneliness #Interpersonal Support Evaluation List
    
    spm_comp = SPM_TOTAL ,# SPM: Total Social Participation
    
    loneliness_comp = LON_TOTAL, #LON: Total Loneliness Scale Score
    
    isel_comp = ISEL12TOT, #ISEL: 12-item Overall Total Interpersonal Support
    isel_appraisal_comp = ISEL4APPRS,  # ISEL: 4-item Appraisal Support subscore
    isel_belong_comp = ISEL4BELNG, #ISEL: 4-item Belonging Support subscore
    isel_tangible_comp = ISEL4TANG, # ISEL: 4-item Tangible Support subscore 
    )

df_commoncold = 
  df_commoncold %>% 
  mutate(z_supp_pos = scale(supp_pos, scale= T), 
         z_supp_neg = scale(supp_neg, scale = T),
         Sex = as.factor(SEX),
         z_Age = scale(AGE, scale = T))


## US new -----

pwb_temp = (df_us_new %>% colnames())[df_us_new %>% colnames() %>% str_detect("PWB")]
pwb_cols = c(str_c("pwb", c(1:13)),"check2",str_c("pwb", c(14:18))) %>% str_to_lower()
pwb_no_rev = 
  c("PWB_1", "PWB_2", "PWB_3", "PWB_8", "PWB_9", "PWB_11", "PWB_12", "PWB_13", "PWB_17", "PWB_18") %>% 
  str_to_lower() %>% str_remove_all("_")
pwb_rev = pwb_cols[!pwb_cols %in% pwb_no_rev]
data.table::setnames(df_us_new,
                    old = pwb_temp,
                    new = pwb_cols)
data.table::setnames(df_us_new,
                     old = "SWLS_6",
                     new = "check1")
pwb_rev = pwb_rev[!pwb_rev == "check2"]

df_us_new = 
  df_us_new %>% 
  mutate(cesd5_r = 5-CESD_5, cesd8_r = 5-CESD_8, #reverse coding 
         across(all_of(pwb_rev), function(x) 8-x, .names = "{.col}r")
         ) %>% 
  mutate(across(contains("CESD"), function(x) x-1)) %>%  # rescale it from 0-3
  mutate(supp_neg_comp_4 = rowMeans(across(suppression_1:suppression_4)),
         supp_neg_comp_2 = rowMeans(across(c(suppression_1,suppression_3))),
         supp_pos_comp_4 = rowMeans(across(suppression_5:suppression_8)), 
         supp_pos_comp_2 = rowMeans(across(c(suppression_5,suppression_7))), 
        
         swls_comp = rowMeans(across(SWLS_1:SWLS_5)),
         
         depression_comp = rowMeans(across(c(CESD_1:CESD_4,cesd5_r,CESD_6,CESD_7,cesd8_r,CESD_9, CESD_10))), 
         pwb_comp = rowMeans(across(all_of(c(pwb_no_rev, str_c(pwb_rev, "r"))))), 
         pwb_auto_comp = rowMeans(across(c(pwb15r, pwb17, pwb18))),
         pwb_mastery_comp =  rowMeans(across(c(pwb4r, pwb8, pwb9))), 
         pwb_growth_comp = rowMeans(across(c(pwb11, pwb12, pwb14r))), 
         pwb_rel_comp = rowMeans(across(c(pwb6r, pwb13, pwb16r))), 
         pwb_accept_comp = rowMeans(across(c(pwb1, pwb2, pwb5r))),
         pwb_meaning_comp = rowMeans(across(c(pwb3, pwb7r, pwb10r))) 
         )

df_us_new = 
  df_us_new %>% 
  mutate(across(ends_with("comp"), scale, scale = T, .names = "z_{col}")) %>% 
  mutate(across(matches("comp_[24]$"), scale, scale = T, .names = "z_{col}"))

# Exclusion 
df_us_prolic = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/US new sample/prolific_export_64441d48b9bcd40159d504d8.csv") %>% tibble
not_approve_ID = df_us_prolic %>% filter(!Status == "APPROVED") %>% pull(Participant.id)

time_med = df_us_new %>% pull(Duration__in_seconds_) %>% median()
time_sd = df_us_new %>% pull(Duration__in_seconds_) %>% sd()

df_us_new = 
  df_us_new %>% 
  filter(!ID == "61509f0576598bbf74387211") %>%  # no completion code and short duration (1:51)
  mutate(not_approved = case_when(ID %in% not_approve_ID ~ 1, 
                             .default = 0), 
         time_anomaly = case_when(abs(Duration__in_seconds_ - time_med) > 2*time_sd ~ 1, # less than 3 minutes 
                                  .default = 0),
         exclude = case_when(not_approved == 1 ~ 1, 
                             time_anomaly == 1 ~ 1,  
                             live_in_US == 0 ~ 1, 
                             .default = 0))


df_us_new =  df_us_new %>% filter(check1 == 4 & check2 == 7) # attention checks 

df_us_new %>% select(supp_pos_comp_2, supp_pos_comp_4, supp_neg_comp_4) %>% cor_mat() %>% cor_mark_significant()

#####
# Save SPSS files#####
#haven::write_sav(df_temporal,"/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/SPSS files/df_temporal.sav")
#haven::write_sav(df_dyad,"/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/SPSS files/df_dyad.sav")
#haven::write_sav(df_moral,"/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/SPSS files/df_moral.sav")
#haven::write_sav(df_MIDUS_2wave,"/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/SPSS files/df_MIDUS_2wave.sav")
#haven::write_sav(df_MIDUS_refresher,"/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/SPSS files/df_MIDUS_refresher.sav")
#df_us_new %>% haven::write_sav("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/US new sample/2023-05-12 US sample.sav")


# Column names ----
df_moral_cols = df_moral %>% colnames()
df_dyad_cols = df_dyad %>% colnames()
df_temporal_cols = df_temporal %>% colnames()
df_thesis_cols = df_thesis %>% colnames()
df_MIDUS_2wave_cols = df_MIDUS_2wave %>% colnames()
df_MIDUS_2wave_merge_cols = df_MIDUS_2wave_merge %>% colnames()
df_MIDUS_refresher_cols = df_MIDUS_refresher %>% colnames()
df_MIDUS_refresher_merge_cols = df_MIDUS_refresher_merge %>% colnames()
df_commoncold_cols = df_commoncold %>% colnames()
DV_common_cold = (df_commoncold_cols[df_commoncold_cols %>% str_detect(".*_comp")]) 
df_commoncold = df_commoncold %>% mutate(across(DV_common_cold, scale, scale = T, .names = "z_{col}"))
df_us_new_cols = df_us_new %>% colnames()

# MIDUS COMBINED ----- 
DV_list = c("trait_anx","state_anx_t1","state_anx_t2",
            "satis_overall", "satis_rel", "satis_child")
other_DV = (df_MIDUS_2wave_merge_cols[df_MIDUS_2wave_merge_cols %>% str_detect(".*_comp")]) %>% head(14)
DV_MIDUS = c(DV_list, other_DV, "pwb_all_comp2")

df_MIDUS_combined = 
  bind_rows(
    df_MIDUS_2wave_merge %>% 
      rename(ID = `M2ID`, Age = `B1PAGE_M2`, Sex = `B1PRSEX`, Month_2 = `B5PEEGDATE_MO`, Year_2 = `B5PEEGDATE_YR`,
             supp_gen_1 = `B5SES02`, supp_gen_2 = `B5SES06`) %>% 
      select(ID, Age, Sex, Month_1, Year_1,  Month_2, Year_2, Race, 
             all_of(DV_MIDUS), contains("supp")) %>% 
      mutate(source = "MIDUS2"),
    df_MIDUS_refresher_merge %>% 
      rename(ID = `MRID`,Age = `RA1PRAGE`,Sex = `RA1PRSEX`, Month_2 = `RA5PDATE_MO`, Year_2 = `RA5PDATE_YR`,  
             supp_gen_1 = `RA5SES02`, supp_gen_2 = `RA5SES06`) %>% 
      select(ID, Age, Sex, Month_1, Year_1, Month_2, Year_2,Race,
             all_of(DV_MIDUS), contains("supp")) %>% 
      mutate(source = "MIDUS_refresher")
  )

df_MIDUS_combined = 
  df_MIDUS_combined %>% 
  mutate(z_supp_pos = scale(supp_pos, scale= T), 
         z_supp_neg = scale(supp_neg, scale = T),
         Sex = as.factor(Sex),
         across(DV_MIDUS, scale, scale = T, .names = "z_{col}"))

df_MIDUS_combined_cols = df_MIDUS_combined %>% colnames()

#df_MIDUS_refresher_cols #RA1PF8A

# Sample characteristics#####
## sex----
df_dyad %>% filter(!gender == 8) %>% pull(gender) %>% table()
 
df_MIDUS_2wave %>% filter(!is.na(supp_pos))%>% pull(B1PRSEX) %>% table() 
df_MIDUS_refresher %>% filter(!is.na(supp_pos))%>% pull(RA1PRSEX) %>% table()

df_us_new %>% pull(gender) %>% table %>% prop.table() %>% round(4) %>% (function(x) x * 100)  # 1 = Male, 3 = Non-binary, 4 = Self-describe 
df_us_new %>% filter(gender == 4) %>% pull(gender_4_TEXT) # transgender man

## age ----
df_MIDUS_2wave %>% filter(!is.na(supp_pos))%>% pull(B5PAGE) %>% mean() 
df_MIDUS_refresher %>% filter(!is.na(supp_pos))%>% pull(RA1PRAGE) %>% mean()
df_thesis %>% pull(age) %>% mean()
df_thesis %>% pull(age) %>% sd()
df_thesis %>% pull(student) %>% table() %>% prop.table() %>% round(3)
df_thesis_cols
df_dyad %>% pull(age) %>% mean()
df_dyad %>% pull(age) %>% sd()

df_moral %>% pull(age) %>% na.omit() %>% mean()
df_moral %>% pull(age) %>% na.omit() %>% sd()

df_temporal %>% pull(t3age) %>% na.omit() %>% mean()
df_temporal %>% pull(t3age) %>% na.omit() %>% sd()

df_MIDUS_combined %>% filter(!is.na(supp_pos), !is.na(supp_neg)) %>% pull(Age) %>% mean() %>% round(2)
df_MIDUS_combined %>% filter(!is.na(supp_pos), !is.na(supp_neg)) %>% pull(Age) %>% range

df_MIDUS_combined %>% filter(!is.na(supp_pos), !is.na(supp_neg)) %>% pull(Age) %>% sd() %>% round(2)

df_MIDUS_combined %>% filter(!is.na(supp_pos), !is.na(supp_neg)) %>% pull(Race) %>% table %>% prop.table() %>% round(4) %>% (function(x) (x * 100))
# 1 = White; 2= Black/African American, 3 = Native American or Alaska Native Aleutian Islander/Eskimo; 4 = Asian; 6 = Other; 

df_MIDUS_combined %>% filter(!is.na(supp_pos), !is.na(supp_neg)) %>% pull(Sex) %>% table %>% prop.table() %>% round(4)

df_MIDUS_combined %>% filter(!is.na(supp_pos), !is.na(supp_neg)) %>% 
  select(Year_1, Month_1, Year_2, Month_2) %>% 
  mutate(Project_1_time = make_datetime(Year_1, Month_1), 
         Project_5_time = make_datetime(Year_2, Month_2)
         ) %>% 
  mutate(Interval = Project_5_time - Project_1_time) %>% 
  mutate(Interval = ((Interval %>% as.numeric())/365) %>% round(2)) %>% 
  summarise(mean(Interval, na.rm = T))

df_us_new %>% pull(age) %>% mean %>% round(2)
df_us_new %>% pull(age) %>% sd %>% round(2)

df_us_new %>% select(race) %>% table %>% prop.table() %>% (function(x) round(x, 4) * 100)


# Zero-order correlation among suppression ######
df_temporal %>% 
  select(supp_original_t2, supp_general_t2, supp_neg_t2, supp_pos_t2) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_temporal %>% 
  select(supp_original_t3, supp_general_t3, supp_neg_t3, supp_pos_t3) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_moral %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_dyad %>% 
  select(supp_original_a, supp_general_a, supp_neg_a, supp_pos_a) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_thesis %>% 
  select(supp_neg, supp_pos) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_thesis %>% 
  select(neg_supp2, pos_supp1) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_thesis %>% 
  select(neg_supp1, pos_supp2) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_MIDUS_2wave %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_MIDUS_refresher %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_MIDUS_refresher_merge %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  cor(use = "complete.obs") %>% round(3) 
df_MIDUS_combined %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  cor_mat %>% cor_mark_significant()
df_commoncold %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  cor_mat %>% cor_mark_significant()

## correlation p values ----
df_temporal %>% 
  select(supp_original_t2, supp_general_t2, supp_neg_t2, supp_pos_t2) %>% 
  as.matrix() %>% Hmisc::rcorr() 
df_temporal %>% 
  select(supp_original_t3, supp_general_t3, supp_neg_t3, supp_pos_t3) %>% 
  as.matrix() %>% Hmisc::rcorr()
df_moral %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  as.matrix() %>% Hmisc::rcorr()
df_dyad %>% 
  select(supp_original_a, supp_general_a, supp_neg_a, supp_pos_a) %>% 
  as.matrix() %>% Hmisc::rcorr()
df_MIDUS_2wave %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  as.matrix() %>% Hmisc::rcorr()
df_MIDUS_refresher %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  as.matrix() %>% Hmisc::rcorr()
df_commoncold %>% 
  select(supp_original, supp_general, supp_neg, supp_pos) %>% 
  as.matrix() %>% Hmisc::rcorr()

df_thesis %>% 
  select(neg_supp2, pos_supp1) %>% 
  as.matrix() %>% Hmisc::rcorr()
df_thesis %>% 
  select(neg_supp1, pos_supp2) %>% 
  as.matrix() %>% Hmisc::rcorr()
df_thesis %>% 
  select(supp_pos, supp_neg) %>% 
  as.matrix() %>% Hmisc::rcorr()

df_us_new %>% 
  select(supp_pos_comp_4, supp_neg_comp_4) %>% 
  as.matrix() %>% Hmisc::rcorr()

# df_nz %>% 
#   select(supp_original, supp_general, supp_neg, supp_pos) %>% 
#   as.matrix() %>% Hmisc::rcorr()
# df_boston_merge %>% 
#   select(supp_original, supp_general, supp_neg, supp_pos) %>% 
#   as.matrix() %>% Hmisc::rcorr()


# all ds combined corr 
all_df_for_cor = 
  bind_rows(
  df_temporal %>% 
    select(supp_original_t2, supp_general_t2, supp_neg_t2, supp_pos_t2) %>% 
    rename(original = `supp_original_t2`, general = `supp_general_t2`, negative = `supp_neg_t2`, positive = `supp_pos_t2`), 
  df_moral %>% 
    select(supp_original, supp_general, supp_neg, supp_pos) %>% 
    rename(original = `supp_original`, general = `supp_general`, negative = `supp_neg`, positive = `supp_pos`), 
  df_dyad %>% 
    select(supp_original_a, supp_general_a, supp_neg_a, supp_pos_a) %>% 
    rename(original = `supp_original_a`, general = `supp_general_a`, negative = `supp_neg_a`, positive = `supp_pos_a`), 
)
all_df_for_cor %>%
  GGally::ggpairs(mapping  = aes(alpha = .1), lower = list(continuous  = "smooth"))

# Means and SDs of all the measurements -----
## Temporal ----
df_temporal %>% 
  select(supp_original_t2, swls_t2) %>% colMeans(na.rm = T) %>% round(2)
df_temporal %>% 
  select(supp_original_t2, swls_t2) %>% apply(FUN=sd, MARGIN = 2, na.rm = T) %>% round(2)

## Moral ----

bind_cols(
  df_moral %>% 
    select(supp_original, SWLS,
           PWB_total, PWBauto, PWBenvir, PWBgrow, PWBrela, PWBmean, PWBaccept, 
           CESD) %>% colMeans(na.rm = T) %>% round(2) %>% tibble(mean = .), 
  df_moral %>% 
    select(supp_original, SWLS,
           PWB_total, PWBauto, PWBenvir, PWBgrow, PWBrela, PWBmean, PWBaccept, 
           CESD) %>% apply(FUN=sd, MARGIN = 2, na.rm = T) %>% round(2) %>% tibble(sd = .)
  ) %>% 
  mutate(vars = c("supp_original", "SWLS","PWB_total", "PWBauto", "PWBenvir", "PWBgrow", 
                  "PWBrela", "PWBmean", "PWBaccept", "CESD")) %>% 
  select(vars, everything()) %>% t() 

df_moral %>% 
  select(supp_original, SWLS,
         PWB_total, PWBauto, PWBenvir, PWBgrow, PWBrela, PWBmean, PWBaccept, 
         CESD) %>% 
  summarise(across(everything(), mean))

## Dyad ----
df_dyad %>% 
  select(supp_original_a, swls_a,pom_a) %>% colMeans(na.rm = T) %>% round(2)
df_dyad %>% 
  select(supp_original_a, swls_a,pom_a) %>% apply(FUN=sd, MARGIN = 2, na.rm = T) %>% round(2)

all_df_for_cor %>% 
  cor(use = "complete.obs") %>% round(3) 
all_df_for_cor %>% 
  as.matrix() %>% Hmisc::rcorr()

## MIDUS2 ----
(df_MIDUS_2wave_merge %>% nrow()) - (df_MIDUS_2wave_merge %>% 
  select(B1PAGE_M2, supp_original, 
         satis_overall,
         pwb_auto_comp2,pwb_mastery_comp2,pwb_growth_comp2,pwb_rel_comp2,
         pwb_purpose_comp2,pwb_accept_comp2,fam_support_comp,
         friend_support_comp,pwb_all_comp2, trait_anx, state_anx_t1) %>% 
  summarise(across(everything(), is.na)) %>% apply(FUN= sum, MARGIN = 2, na.rm = T))

df_MIDUS_2wave$B1PRSEX %>% table %>% prop.table() %>% round(4)

## MIDUS refresher ----
df_MIDUS_refresher_merge %>% 
  select(RA1PRAGE, supp_original, 
         satis_overall,
         pwb_auto_comp2,pwb_mastery_comp2,pwb_growth_comp2,pwb_rel_comp2,
         pwb_purpose_comp2,pwb_accept_comp2,social_int_comp,
         fam_support_comp,friend_support_comp,pwb_all_comp2, 
         trait_anx, state_anx_t1) %>% 
  summarise(across(everything(), sd, na.rm = T)) %>% round(2)

df_MIDUS_refresher$RA1PRSEX %>% table %>% prop.table() %>% round(4)

(df_MIDUS_refresher_merge %>% nrow()) - (df_MIDUS_refresher_merge %>% 
  select(RA1PRAGE, supp_original, 
         satis_overall,
         pwb_auto_comp2,pwb_mastery_comp2,pwb_growth_comp2,pwb_rel_comp2,
         pwb_purpose_comp2,pwb_accept_comp2,social_int_comp,
         fam_support_comp,friend_support_comp,pwb_all_comp2, 
         trait_anx, state_anx_t1) %>% 
  summarise(across(everything(), is.na)) %>% apply(FUN= sum, MARGIN = 2, na.rm = T))

## US new  ----- 
bind_rows(
  df_us_new %>% 
    select(contains("comp")) %>% 
    summarise(across(everything(), mean, na.rm = T)) %>% round(2),
  df_us_new %>% 
    select(contains("comp")) %>% 
    summarise(across(everything(), sd, na.rm = T)) %>% round(2)
) %>% htmlTable::htmlTable()



## Alpha for DV MIDUS Combined ----- 
df_MIDUS_combined

DV_MIDUS

df_MIDUS_combined %>% 
  select(everything(), -c(1:8) ) %>% 
  summarise(across(everything(), mean, na.rm = T)) %>% round(2) %>% t() %>% htmlTable::htmlTable(.)
df_MIDUS_combined %>% 
  select(everything(), -c(1:8) ) %>% 
  summarise(across(everything(), sd, na.rm = T)) %>% round(2) %>% t

df_MIDUS_combined %>% 
  select(matches("fam_support[1-9]")) %>% 
  psych::alpha()


pwb_items = c()
for (pwb_facet in c("auto", "mastery", "growth", "rel", "purpose", "accept")){
  pwb_pattern = str_c("pwb_",pwb_facet, "[1-7]$") 
  pwb_items_original = df_MIDUS_refresher_merge_cols[str_detect(df_MIDUS_refresher_merge_cols, pwb_pattern)]
  pwb_pattern_rev = str_c("pwb_",pwb_facet, "[1-7]_r")
  pwb_items_rev = df_MIDUS_refresher_merge_cols[str_detect(df_MIDUS_refresher_merge_cols, pwb_pattern_rev)]
  pwb_items_final = c(pwb_items_original[!(pwb_items_original) %in% (pwb_items_rev %>% str_remove_all("_r$"))], pwb_items_rev)
  pwb_items = c(pwb_items,pwb_items_final)
  temp = bind_rows(df_MIDUS_refresher_merge %>% 
                     filter(!is.na(supp_pos) & !is.na(supp_neg))%>% 
                     select(pwb_items_final),
                   df_MIDUS_2wave_merge %>% 
                     filter(!is.na(supp_pos) & !is.na(supp_neg)) %>% 
                     select(pwb_items_final))
  alpha = 
    temp %>% 
    mutate(across(everything(), as.numeric)) %>% psych::alpha(., check.keys = T) 
  cat("alpha of", pwb_facet,":", alpha$total$raw_alpha %>% round(2), "\n")
  print(temp %>% 
          mutate(across(everything(), as.numeric)) %>% 
          transmute(pwb_mean_comp = rowMeans(across(everything()),na.rm = T)) %>% 
          summarise(mean = mean(pwb_mean_comp, na.rm = T) %>% round(2), 
                    sd = sd(pwb_mean_comp, na.rm = T) %>% round(2), 
                    n = sum(!is.na(pwb_mean_comp))))
}

temp = bind_rows(df_MIDUS_refresher_merge %>% 
                   filter(!is.na(supp_pos) & !is.na(supp_neg))%>% 
                   select(all_of(pwb_items)),
                 df_MIDUS_2wave_merge %>% 
                   filter(!is.na(supp_pos) & !is.na(supp_neg)) %>% 
                   select(all_of(pwb_items)))
temp %>% 
  mutate(across(everything(), as.numeric)) %>% 
  transmute(pwb_mean_comp = rowMeans(across(everything()),na.rm = T)) %>% 
  summarise(mean = mean(pwb_mean_comp, na.rm = T) %>% round(2), 
            sd = sd(pwb_mean_comp, na.rm = T) %>% round(2), 
            n = sum(!is.na(pwb_mean_comp)))

Anx_MIDUS2 = df_MIDUS_2wave_merge %>% filter(!is.na(supp_pos) & !is.na(supp_neg)) %>% select(matches("B5SS1[0-9]+"))
colnames(Anx_MIDUS2) = c(as.character(c(1:20)))
Anx_MIDUS_Re = df_MIDUS_refresher_merge %>% filter(!is.na(supp_pos) & !is.na(supp_neg)) %>% select(matches("RA5SS1[0-9]+"))
colnames(Anx_MIDUS_Re) = c(as.character(c(1:20)))
temp = bind_rows(
  Anx_MIDUS2,Anx_MIDUS_Re
  )
temp %>% 
  mutate(across(everything(), as.numeric)) %>% psych::alpha(., check.keys = T) 
## Common cold ----
df_commoncold %>% select(AGE) %>% summarise(across(everything(), sd, na.rm = T)) %>% round(2)
df_commoncold %>% pull(Sex) %>% table %>% prop.table() 
df_commoncold %>% pull(RACE) %>% table %>% prop.table() %>% (function(x) round((x*100), 2))
df_commoncold %>% transmute(ERQ_SUPP_mean = ERQ_SUPP/4) %>% pull(ERQ_SUPP_mean) %>%  sd %>% round(2)

DV_common_cold
df_commoncold = 
  df_commoncold %>% 
  mutate(
    pwb_mean = pwb_comp/36, 
    pwb_accept_mean = pwb_accept_comp/9,
    pwb_mastery_mean = pwb_mastery_comp/9,
    pwb_rel_mean = pwb_rel_comp/9,
    pwb_purpose_mean = pwb_purpose_comp/9,
    
    pss_mean = pss_comp/10, 
    spm_mean = spm_comp/16,
    pcom_mean = pcom_comp/10,
         
    isel_mean = isel_comp/12, 
    isel_appraisal_mean = isel_appraisal_comp/4,
    isel_belong_mean = isel_belong_comp/4,
    isel_tangible_mean = isel_tangible_comp/4,
         
    tas_mean = tas_comp/20,
    tas_ident_mean = tas_ident_comp/7,
    tas_desc_mean = tas_desc_comp/5,
    tas_extrn_mean = tas_extrn_comp/8,
         
    loneliness_mean = loneliness_comp/3
    )

cbind(
df_commoncold %>% 
  select(contains("mean")) %>% 
  summarise(across(everything(), mean, na.rm = T)) %>% round(2) %>% t(),
df_commoncold %>% 
  select(contains("mean"), -c(1:8) ) %>% 
  summarise(across(everything(), sd, na.rm = T)) %>% round(2) %>% t()) %>% htmlTable::htmlTable(.)

### Alpha of the DV ---- 
Items = df_commoncold_cols[df_commoncold_cols %>% str_detect(., "^PSS_[A-Z]*+($|_R)")]
Rev_items = Items[str_detect(Items, "_R")]
Items = Items[!str_detect(Items, "_R")]
Items[match((Rev_items %>% str_remove_all("_R")), Items)] = Rev_items
df_commoncold %>% select(all_of(Items)) %>% psych::alpha(., check.keys = T)

c("isel.sick, isel.lkaft_r, isel.strn, isel.help_r") %>% str_to_upper() %>% str_replace_all("\\.", '_')
df_commoncold %>% 
  select(ISEL_SICK, ISEL_LKAFT_R, ISEL_STRN, ISEL_HELP_R) %>% 
  psych::alpha()

df_commoncold %>% select(contains("PSS"))

# Mean difference######
## temporal @t2----
df_temporal %>% select(supp_original_t2,supp_general_t2 ,supp_neg_t2, supp_pos_t2) %>% rapply(., f = sd, na.rm = T)
df_temporal %>% select(supp_original_t2,supp_general_t2 ,supp_neg_t2, supp_pos_t2) %>% rapply(., f = mean, na.rm = T)

df_temporal %>% 
  select(id,supp_general_t2 ,supp_neg_t2, supp_pos_t2) %>% 
  pivot_longer(cols = c(supp_general_t2 ,supp_neg_t2, supp_pos_t2)) %>% 
  anova_test(within = name, dv = value, wid = id, effect.size = "pes", detailed = T) 
df_temporal %>% 
  select(id,supp_general_t2 ,supp_neg_t2, supp_pos_t2) %>% 
  pivot_longer(cols = c(supp_general_t2 ,supp_neg_t2, supp_pos_t2)) %>% 
  pairwise_t_test(value~name, paired=TRUE, p.adjust.method = "holm", data = .) %>% data.frame() %>% mutate_if(is.numeric, round, digits = 3)

df_temporal %>% 
  select(id, supp_neg_t2, supp_pos_t2) %>% 
  pivot_longer(cols = c(supp_neg_t2, supp_pos_t2)) %>% 
  cohens_d(value ~ name, paired = T)

## temporal @t3----
df_temporal %>% select(supp_original_t3,supp_general_t3 ,supp_neg_t3, supp_pos_t3) %>% rapply(., f = sd, na.rm = T)
df_temporal %>% select(supp_original_t3,supp_general_t3 ,supp_neg_t3, supp_pos_t3) %>% rapply(., f = mean, na.rm = T)

df_temporal %>% 
  select(id, supp_original_t3,supp_general_t3 ,supp_neg_t3, supp_pos_t3) %>% 
  pivot_longer(cols = c(supp_original_t3,supp_general_t3 ,supp_neg_t3, supp_pos_t3)) %>% 
  anova_test(within = name, dv = value, wid = id, effect.size = "pes", detailed = T) 
t.test(df_temporal$supp_neg_t3, df_temporal$supp_pos_t3, paired = T)
df_temporal %>% 
  select(id, supp_neg_t3, supp_pos_t3) %>% 
  pivot_longer(cols = c(supp_neg_t3, supp_pos_t3)) %>% 
  cohens_d(value ~ name, paired = T)
## moral ----
df_moral %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = sd, na.rm = T)
df_moral %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = mean, na.rm = T)

df_moral %>% 
  select(ID,supp_general ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_general ,supp_neg, supp_pos)) %>% 
  anova_test(within = name, dv = value, wid = ID, effect.size = "pes", detailed = T) 
df_moral %>% 
  select(ID,supp_general ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_general ,supp_neg, supp_pos)) %>% 
  pairwise_t_test(value~name, paired=TRUE, p.adjust.method = "holm", data = .) %>% data.frame() %>% mutate_if(is.numeric, round, digits = 3)

df_moral %>% 
  select(ID, supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_neg, supp_pos)) %>% 
  cohens_d(value ~ name, paired = T)
## dyad ----
df_dyad %>% select(supp_original_a,supp_general_a ,supp_neg_a, supp_pos_a) %>% rapply(., f = sd, na.rm = T)
df_dyad %>% select(supp_original_a,supp_general_a ,supp_neg_a, supp_pos_a) %>% rapply(., f = mean, na.rm = T)

df_dyad %>% tibble() %>% mutate(id = 1:nrow(.)) %>% 
  select(id,supp_general_a ,supp_neg_a, supp_pos_a) %>% 
  pivot_longer(cols = c(supp_general_a ,supp_neg_a, supp_pos_a)) %>% 
  anova_test(within = name, dv = value, wid = id, effect.size = "pes", detailed = T) 
df_dyad %>% tibble() %>% mutate(id = 1:nrow(.)) %>% 
  select(id,supp_general_a ,supp_neg_a, supp_pos_a) %>% 
  pivot_longer(cols = c(supp_general_a ,supp_neg_a, supp_pos_a)) %>% 
  pairwise_t_test(value~name, paired=TRUE, p.adjust.method = "holm", 
                  comparisons = list(c("supp_general_a", "supp_pos_a"), c("supp_general_a", "supp_neg_a")),
                  data = .) %>% data.frame() %>% mutate_if(is.numeric, round, digits = 3)

df_dyad %>% tibble() %>% mutate(id = 1:nrow(.)) %>% 
  select(id ,supp_neg_a, supp_pos_a) %>% 
  pivot_longer(cols = c(supp_neg_a, supp_pos_a)) %>% 
  cohens_d(value ~ name, paired = T)
## MIDUS 2 ----
df_MIDUS_2wave %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = sd, na.rm = T) %>% round(2)
df_MIDUS_2wave %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = mean, na.rm = T) %>% round(2)

df_MIDUS_2wave %>% 
  select(M2ID, supp_original,supp_general ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_original,supp_general ,supp_neg, supp_pos)) %>% 
  anova_test(within = name, dv = value, wid = M2ID, effect.size = "pes", detailed = T) 

t.test(df_MIDUS_2wave$supp_neg, df_MIDUS_2wave$supp_pos, paired = T)
df_MIDUS_2wave %>% 
  select(M2ID ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_neg, supp_pos)) %>% 
  cohens_d(value ~ name, paired = T)
## MIDUS refresher ----
df_MIDUS_refresher %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = sd, na.rm = T)
df_MIDUS_refresher %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = mean, na.rm = T)

df_MIDUS_refresher %>% 
  select(MRID, supp_original,supp_general ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_original,supp_general ,supp_neg, supp_pos)) %>% 
  anova_test(within = name, dv = value, wid = MRID, effect.size = "pes", detailed = T) 
t.test(df_MIDUS_refresher$supp_neg, df_MIDUS_refresher$supp_pos, paired = T)

df_MIDUS_refresher %>% 
  select(MRID ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_neg, supp_pos)) %>% 
  cohens_d(value ~ name, paired = T)

## MIDUS combined ---- 
df_MIDUS_combined %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = mean, na.rm = T) %>% round(2)
df_MIDUS_combined %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = sd, na.rm = T) %>% round(2)

df_MIDUS_combined %>% 
  select(ID, supp_original,supp_general ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_original,supp_general ,supp_neg, supp_pos)) %>% 
  anova_test(within = name, dv = value, wid = ID, effect.size = "pes", detailed = T) 
t.test(df_MIDUS_combined$supp_neg, df_MIDUS_combined$supp_pos, paired = T)

df_MIDUS_combined %>% 
  select(ID ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_neg, supp_pos)) %>% 
  cohens_d(value ~ name, paired = T)

## Common cold ------
df_commoncold %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = sd, na.rm = T) %>% round(2)
df_commoncold %>% select(supp_original,supp_general ,supp_neg, supp_pos) %>% rapply(., f = mean, na.rm = T) %>% round(2)

df_commoncold %>% 
  select(SUBJ_ID, supp_original,supp_general ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_original,supp_general ,supp_neg, supp_pos)) %>% 
  anova_test(within = name, dv = value, wid = SUBJ_ID, effect.size = "pes", detailed = T) 
t.test(df_commoncold$supp_neg, df_commoncold$supp_pos, paired = T)

df_commoncold %>% 
  select(SUBJ_ID ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_neg, supp_pos)) %>% 
  cohens_d(value ~ name, paired = T)

## thesis ----
df_thesis %>% select(supp_neg, supp_pos) %>% rapply(., f = sd, na.rm = T)
df_thesis %>% select(supp_neg, supp_pos) %>% rapply(., f = mean, na.rm = T)
t.test(df_thesis$supp_neg, df_thesis$supp_pos, paired = T)
df_thesis %>% 
  select(id ,supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_neg, supp_pos)) %>% 
  cohens_d(value ~ name, paired = T)

df_thesis %>% select(neg_supp2, pos_supp1) %>% rapply(., f = mean, na.rm = T)
df_thesis %>% select(neg_supp2, pos_supp1) %>% rapply(., f = sd, na.rm = T)
t.test(df_thesis$neg_supp2, df_thesis$pos_supp1, paired = T)
df_thesis %>% 
  select(id ,neg_supp2, pos_supp1) %>% 
  pivot_longer(cols = c(neg_supp2, pos_supp1)) %>% 
  cohens_d(value ~ name, paired = T)

df_thesis %>% select(neg_supp1, pos_supp2) %>% rapply(., f = mean, na.rm = T)
df_thesis %>% select(neg_supp1, pos_supp2) %>% rapply(., f = sd, na.rm = T)
t.test(df_thesis$neg_supp1, df_thesis$pos_supp2, paired = T)
df_thesis %>% 
  select(id ,neg_supp1, pos_supp2) %>% 
  pivot_longer(cols = c(neg_supp1, pos_supp2)) %>% 
  cohens_d(value ~ name, paired = T)


## Us new ----
df_us_new %>% select(supp_pos_comp_4, supp_neg_comp_4) %>% rapply(., f = sd, na.rm = T)
df_us_new %>% select(supp_pos_comp_4, supp_neg_comp_4) %>% rapply(., f = mean, na.rm = T)
t.test(df_us_new$supp_neg_comp_4, df_us_new$supp_pos_comp_4, paired = T)
df_us_new %>% 
  select(ID ,supp_neg_comp_4, supp_pos_comp_4) %>% 
  pivot_longer(cols = c(supp_neg_comp_4, supp_pos_comp_4)) %>% 
  cohens_d(value ~ name, paired = T)



# Combined####
df_temporal_t2 = 
  df_temporal %>% 
  select(id, supp_general_t2, supp_neg_t2, supp_pos_t2) %>% mutate(id = 1:n()) %>% 
  pivot_longer(cols = c(supp_general_t2, supp_neg_t2, supp_pos_t2)) %>% 
  mutate(name = recode(name, supp_general_t2 = "supp_gen" , supp_neg_t2 = "supp_neg", supp_pos_t2 = "supp_pos"), 
         source = "DS1") 

df_moral_long = 
  df_moral %>% 
  select(ID, supp_general ,supp_neg, supp_pos) %>% rename(`id` = "ID") %>% mutate(id = (max(df_temporal_t2$id)+1):(max(df_temporal_t2$id)+nrow(.))) %>% 
  pivot_longer(cols = c(supp_general, supp_neg, supp_pos)) %>% 
  mutate(name = recode(name,supp_general = "supp_gen"), source = "DS2")

df_dyad_long = 
  df_dyad %>% tibble() %>% mutate(id = (max(df_moral_long$id)+1):(max(df_moral_long$id)+nrow(.))) %>% 
  select(id,supp_general_a, supp_neg_a, supp_pos_a) %>% 
  pivot_longer(cols = c(supp_general_a, supp_neg_a, supp_pos_a)) %>% 
  mutate(name = recode(name,supp_general_a = "supp_gen", supp_neg_a = "supp_neg", supp_pos_a = "supp_pos"), 
         source = "DS3") 

df_MIDUS_combined_long = 
  df_MIDUS_combined %>% tibble() %>% mutate(id = (max(df_dyad_long$id)+1):(max(df_dyad_long$id)+nrow(.))) %>% 
  select(id,supp_general, supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_general, supp_neg, supp_pos)) %>% 
  mutate(name = recode(name,supp_general = "supp_gen", supp_neg = "supp_neg", supp_pos = "supp_pos"), 
         source = "MIDUS") 

df_commoncold_long = 
  df_commoncold %>% tibble() %>% mutate(id = (max(df_MIDUS_combined_long$id)+1):(max(df_MIDUS_combined_long$id)+nrow(.))) %>% 
  select(id,supp_general, supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_general, supp_neg, supp_pos)) %>% 
  mutate(name = recode(name,supp_general = "supp_gen", supp_neg = "supp_neg", supp_pos = "supp_pos"), 
         source = "CCP") 

df_thesis_long = 
  df_thesis %>% 
  select(id, supp_pos, supp_neg) %>% 
  mutate(id = (max(df_commoncold_long$id)+1):(max(df_commoncold_long$id)+nrow(.))) %>% 
  pivot_longer(cols = c(supp_pos, supp_neg)) %>% 
  mutate(name = recode(name, supp_neg = "supp_neg", supp_pos = "supp_pos"), 
         source = "Study 3: TW")

df_us_new_long = 
  df_us_new %>% 
  select(supp_pos_comp_4, supp_neg_comp_4) %>% 
  mutate(id = (max(df_thesis_long$id)+1):(max(df_thesis_long$id)+nrow(.))) %>% 
  pivot_longer(cols = c(supp_pos_comp_4, supp_neg_comp_4)) %>% 
  mutate(name = recode(name, supp_neg_comp_4 = "supp_neg", supp_pos_comp_4 = "supp_pos"), 
         source = "Study 3: US") 

df_all = 
  bind_rows(df_temporal_t2, df_moral_long,df_dyad_long, df_MIDUS_combined_long, df_commoncold_long, df_thesis_long, df_us_new_long) %>% 
  #drop_na() %>% 
  mutate(source = "All") 

df_all %>% anova_test(within = name, dv = value, wid = id, effect.size = "pes", detailed = T) 

df_all %>% group_by(name) %>% 
  summarise(mean = mean(value, na.rm = T), sd = sd(value, na.rm = T))

# Plots of Mean-level comparison plot -------
raincloud_figure_S1 = 
  bind_rows(df_temporal_t2, df_moral_long, df_dyad_long,
            df_MIDUS_combined_long,df_commoncold_long, 
            df_thesis_long, df_us_new_long,
            df_all)  %>% 
  mutate(across(source, factor, levels=c("DS1","DS2","DS3", "MIDUS", "CCP", "Study 3: TW", "Study 3: US", 
                                         "All"))) %>% 
  mutate(name = recode(name, supp_neg = "Negative", supp_pos = "Positive", supp_gen = "General"), 
         source = recode(source, DS1 = "Dataset 1", DS2 = "Dataset 2", DS3 = "Dataset 3", 
                         MIDUS = "MIDUS", CCP = "CCP", `Study 3: TW` = "TW", `Study 3: US` = "US",
                         All = "")) %>% 
  filter(name != "General") %>% 
  ggplot(aes(x = name, y = value, group = name)) + 
  #geom_point(aes(color = name), position = position_jitter(width=.22, height = .1), size=1, alpha=.5) + 
  #geom_half_violin(aes(fill=name), bw=.45, side="r", position = position_nudge(x=.3), alpha = .5) +
  geom_half_violin(aes(fill=name), bw=.45, alpha = .8, trim = T) +
  geom_half_boxplot(alpha = .4, width = .3 ,outlier.shape = NA) +
  colorspace::scale_color_discrete_qualitative(palette="Dark 3") + 
  colorspace::scale_fill_discrete_qualitative(palette="Dark 3") +
  stat_summary(fun.data ="mean_cl_boot", fill = "white", size = .5, linewidth = 1, position = position_nudge(x=.1)) +
  facet_wrap(~source, ncol = 8) +
  xlab(" ") + 
  ylab("Suppression frequency") +
  scale_y_continuous(breaks=seq(1,7,1)) +
  theme_minimal() +
  theme(legend.position="none", 
        panel.grid.major.y=element_line(), 
        axis.title.y = element_text(size = 15, family = "Georgia"),
        axis.text.x = element_text(size = 15, family = "Georgia"), #label 
        axis.text.y = element_text(size = 15, family = "Georgia"), #label 
        strip.text.x = element_text(size = 15, family = "Georgia") # facet title size 
  ) 

raincloud_figure_S1

raincloud_figure_S1 = 
  raincloud_figure_S1 + 
  ggtitle("") +
  theme(plot.title = element_text(size =  20)) 
raincloud_figure_S1 

ggsave(raincloud_figure_S1,
       filename="/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Figure/Raincloudplot (2023-05-22)-3.jpeg",
       dpi=500,
       height=25,width=45, units="cm")


## 2023-05-23 Modify the plot ----- 
df_plot = 
  bind_rows(df_temporal_t2, df_moral_long, df_dyad_long,
          df_MIDUS_combined_long,df_commoncold_long, 
          df_thesis_long, df_us_new_long,
          df_all)  %>% 
  mutate(across(source, factor, levels=c("DS1","DS2","DS3", "MIDUS", "CCP", "Study 3: TW", "Study 3: US", 
                                         "All"))) %>% 
  mutate(region = case_when(source %in% c("DS1", "DS2", "DS3") ~ "Study 1: TW", 
                            source %in% c("MIDUS", "CCP") ~ "Study 2: US", 
                            source %in% c("Study 3: TW", "Study 3: US") ~ "Study 3")) %>% 
  mutate(name = recode(name, supp_neg = "Negative", supp_pos = "Positive", supp_gen = "General"), 
         source = recode(source, DS1 = "Dataset 1\n N = 154", DS2 = "Dataset 2\n N = 137", DS3 = "Dataset 3\n N = 188", 
                         MIDUS = "MIDUS\n N = 254", CCP = "CCP\n N = 213", `Study 3: TW` = "TW\n N = 205", `Study 3: US` = "US\n N = 247",
                         All = "") %>% 
  mutate(test = expression("All Datasets\n"~italic("N")~"= 1398")))


plt = 
  df_plot %>% filter(name != "General") %>% mutate(name = factor(name, levels = c("Positive", "Negative"))) %>% 
  ggplot(aes(x = name, y = value, group = name)) + 
  geom_half_violin(aes(fill=name), bw=.45, alpha = .8, trim = T) +
  geom_boxplot(alpha = .4, width = .15 ,outlier.shape = NA, position = position_nudge(x=.12), fill = "LightGray") +
  stat_summary(fun.data ="mean_cl_boot", fill = "white", size = .5, linewidth = 1, position = position_nudge(x=-.12)) +
  facet_wrap(~source, ncol = 8) +
  xlab(" ") + 
  ylab("Suppression frequency") +
  scale_y_continuous(breaks=seq(1,7,1)) +
  theme_minimal() +
  theme(legend.position="none", 
        #panel.grid.major.y=element_line(), 
        panel.grid.minor = element_blank(),
        panel.grid.major.x  = element_blank(),
        axis.title.y = element_text(size = 15, family = "Georgia"),
        axis.text.x = element_text(size = 15, family = "Georgia"), #label 
        axis.text.y = element_text(size = 15, family = "Georgia"), #label 
        strip.text.x = element_text(size = 15, family = "Georgia") # facet title size 
  ) + 
  scale_fill_manual(values = c("Tomato", "CornflowerBlue"))
plt
ggsave(plt,
       filename="/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Figure/Plot 2(2023-05-23).jpeg",
       dpi=1200,
       height=18,width=45, units="cm")

Part_1 = 
  df_plot %>% filter(name != "General" & region == "Study 1: TW")  %>% 
  ggplot(aes(x = name, y = value, group = name)) + 
  geom_half_violin(aes(fill=name), bw=.45, alpha = .8, trim = T) +
  geom_half_boxplot(alpha = .4, width = .3 ,outlier.shape = NA) +
  colorspace::scale_color_discrete_qualitative(palette="Dark 3") + 
  colorspace::scale_fill_discrete_qualitative(palette="Dark 3") +
  stat_summary(fun.data ="mean_cl_boot", fill = "white", size = .5, linewidth = 1, position = position_nudge(x=.1)) +
  facet_wrap(~region+source, ncol = 8) +
  xlab(" ") + 
  ylab("Suppression frequency") +
  scale_y_continuous(breaks=seq(1,7,1)) +
  theme_minimal() +
  theme(legend.position="none", 
        panel.grid.major.y=element_line(), 
        axis.title.y = element_text(size = 15, family = "Georgia"),
        axis.text.x = element_text(size = 15, family = "Georgia"), #label 
        axis.text.y = element_text(size = 15, family = "Georgia"), #label 
        strip.text.x = element_text(size = 15, family = "Georgia") # facet title size 
  ) 

Part_2 = 
  df_plot %>% filter(name != "General" & region == "Study 2: US")  %>% 
  ggplot(aes(x = name, y = value, group = name)) + 
  geom_half_violin(aes(fill=name), bw=.45, alpha = .8, trim = T) +
  geom_half_boxplot(alpha = .4, width = .3 ,outlier.shape = NA) +
  colorspace::scale_color_discrete_qualitative(palette="Dark 3") + 
  colorspace::scale_fill_discrete_qualitative(palette="Dark 3") +
  stat_summary(fun.data ="mean_cl_boot", fill = "white", size = .5, linewidth = 1, position = position_nudge(x=.1)) +
  facet_wrap(~region+source, ncol = 8) +
  xlab(" ") + 
  ylab("Suppression frequency") +
  scale_y_continuous(breaks=seq(1,7,1)) +
  theme_minimal() +
  theme(legend.position="none", 
        panel.grid.major.y=element_line(), 
        axis.title.y = element_text(size = 15, family = "Georgia"),
        axis.text.x = element_text(size = 15, family = "Georgia"), #label 
        axis.text.y = element_text(size = 15, family = "Georgia"), #label 
        strip.text.x = element_text(size = 15, family = "Georgia") # facet title size 
  ) 

Part_3 = 
  Part_1 = 
  df_plot %>% filter(name != "General" & region == "Study 3")  %>% 
  ggplot(aes(x = name, y = value, group = name)) + 
  geom_half_violin(aes(fill=name), bw=.45, alpha = .8, trim = T) +
  geom_half_boxplot(alpha = .4, width = .3 ,outlier.shape = NA) +
  colorspace::scale_color_discrete_qualitative(palette="Dark 3") + 
  colorspace::scale_fill_discrete_qualitative(palette="Dark 3") +
  stat_summary(fun.data ="mean_cl_boot", fill = "white", size = .5, linewidth = 1, position = position_nudge(x=.1)) +
  facet_wrap(~region+source, ncol = 8) +
  xlab(" ") + 
  ylab("Suppression frequency") +
  scale_y_continuous(breaks=seq(1,7,1)) +
  theme_minimal() +
  theme(legend.position="none", 
        panel.grid.major.y=element_line(), 
        axis.title.y = element_text(size = 15, family = "Georgia"),
        axis.text.x = element_text(size = 15, family = "Georgia"), #label 
        axis.text.y = element_text(size = 15, family = "Georgia"), #label 
        strip.text.x = element_text(size = 15, family = "Georgia") # facet title size 
  ) 

ggarrange(Part_1, Part_2 + rremove("ylab") + theme(axis.text.y = element_blank()), Part_3 + rremove("ylab") + theme(axis.text.y = element_blank()), ncol = 3)

# Thesis ----
raincloud_figure_S2 = 
  df_thesis %>% 
  select(id, supp_pos, supp_neg) %>% 
  pivot_longer(cols = c(supp_pos, supp_neg)) %>% 
  mutate(name = recode(name, supp_neg = "Negative", supp_pos = "Positive"), 
         source = "Study 2") %>% 
  ggplot(aes(x = name, y = value)) + 
  geom_point(aes(color = name), position = position_jitter(width=.1), size=.5, alpha=.8) +
  colorspace::scale_color_discrete_qualitative(palette="Dark 3") + 
  colorspace::scale_fill_discrete_qualitative(palette="Dark 3") +
  stat_summary(fun=mean, # this indicates we want the mean statistic
               geom="point", # we want the mean to be represented by a geom 
               shape=21, # use shape 21 (a circle with fill) for the mean 
               size=2, col="black", fill="white") + # set size, color
  geom_boxplot(aes(fill=name), side="r", outlier.shape=NA, center = T, 
                    position = position_nudge(x=.15), 
                    errorbar.draw=FALSE, width=.2) +
  geom_half_violin(aes(fill=name), bw=.45, side="r", position = position_nudge(x=.3)) +
  scale_y_continuous(breaks=seq(1,7,1)) +
  facet_wrap(~source, ncol = 1) +
  xlab(" ") + 
  ylab(" ") +
  theme_minimal() +
  theme(legend.position="none",panel.grid.major.x=element_line()) +
    xlab(" ") + 
  ylab("Suppression Frequency") +
  scale_y_continuous(breaks=seq(1,7,1)) +
  theme_minimal() +
  theme(legend.position="none", 
        panel.grid.major.x=element_line(), 
        axis.title.y = element_text(size = 15),
        axis.text.x = element_text(size = 15), #label 
        axis.text.y = element_text(size = 15), #label 
        strip.text.x = element_text(size = 15) # facet title size 
        ) 


raincloud_figure_All = 
  bind_rows(df_temporal_t2, df_moral_long, df_dyad_long,df_MIDUS_combined_long,df_commoncold_long, df_thesis_long, df_all)  %>% 
  mutate(across(source, factor, levels=c("DS1","DS2","DS3", "MIDUS", "CCP","Study 3: TW","All"))) %>% 
  mutate(name = recode(name, supp_neg = "Negative", supp_pos = "Positive", supp_gen = "General"), 
         source = recode(source, DS1 = "Study 1: Dataset 1", DS2 = "Study 1: Dataset 2", DS3 = "Study 1: Dataset 3", 
                         MIDUS = "Study 2: MIDUS", CCP = "Study 2: CCP",
                         All = "All datasets combined")) %>% 
  filter(name != "General") %>% 
  ggplot(aes(x = name, y = value)) + 
  geom_point(aes(color = name), position = position_jitter(width=.22, height = .1), size=1, alpha=.5) +
  colorspace::scale_color_discrete_qualitative(palette="Dark 3") + 
  colorspace::scale_fill_discrete_qualitative(palette="Dark 3") +
  stat_summary(fun.data ="mean_cl_boot", colour = "grey22", size = .6, linewidth = 1.05) +
  facet_wrap(~source, ncol = 8) +
  xlab(" ") + 
  ylab("Suppression Frequency") +
  scale_y_continuous(breaks=seq(1,7,1)) +
  theme_minimal() +
  theme(legend.position="none", 
        panel.grid.major.x=element_line(), 
        axis.title.y = element_text(size = 15),
        axis.text.x = element_text(size = 15), #label 
        axis.text.y = element_text(size = 15), #label 
        strip.text.x = element_text(size = 15) # facet title size 
  ) 

raincloud_figure_All

ggsave(raincloud_figure_All,
       filename="/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Figure/Raincloudplot_All (2023-05-02).jpeg",
       dpi=500,
       height=20,width=40, units="cm")

## pirate plot ----
# yarrr::pirateplot(value~name+source,
#                   bind_rows(df_temporal_t2, df_moral_long,df_dyad_long),
#                   theme = 3, pal = "southpark", 
#                   point.pch = 21, point.bg = "white", point.col = "black", point.cex = .7)
# 
# combined_df = bind_rows(bind_rows(df_temporal_t2, df_moral_long,df_dyad_long), 
#                         bind_rows(df_temporal_t2, df_moral_long,df_dyad_long) %>% mutate(source = "All")) %>% 
#   mutate(valence = recode(name, supp_neg = "negative", supp_pos = "positive"))
# 
# combined_df %>% write.csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Figure/for cat plot.csv")
# 
# png(file = "/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Figure/pirateplot.png", 
#     width = 900,
#     height = 700)
# yarrr::pirateplot(value~valence+source,
#                   combined_df,
#                   theme = 2,  # Start with theme 2
#                   inf.f.o = .5, # Turn off inf fill
#                   inf.b.o = .5, # Turn off inf border, 
#                   inf.f.col = "gray",
#                   
#                   point.o = .2,   # Turn up points
#                   point.cex = 1.1,
#                   bar.f.o = .5, # Turn up 
#                   bean.f.o = .4, # Light bean filling
#                   bean.b.o = .2, # Light bean border
#                   avg.line.o = .7, # Turn off average line
#                   point.col = "black", # Black points  
#                   jitter.val = .08, 
#                   sortx = "sequential", 
#                   yaxt = "n", 
#                   cex.lab = 1.2, cex.names = 1.3) 
# #Add a custom axis
# axis(2, at = seq(from = 1, to = 7, by = 1),  las=1, cex.axis=1.2)
# 
# dev.off()
#            
# Gender difference####
## temporal @t2----
t.test(df_temporal$supp_original_t2~df_temporal$t2gender)
t.test(df_temporal$supp_general_t2~df_temporal$t2gender)
t.test(df_temporal$supp_neg_t2~df_temporal$t2gender)
t.test(df_temporal$supp_pos_t2~df_temporal$t2gender)
## temporal @t3----
t.test(df_temporal$supp_original_t3~df_temporal$t3gender)
t.test(df_temporal$supp_general_t3~df_temporal$t3gender)
t.test(df_temporal$supp_neg_t3~df_temporal$t3gender)
t.test(df_temporal$supp_pos_t3~df_temporal$t3gender)
## moral ----
t.test(df_moral$supp_original~df_moral$gender)
t.test(df_moral$supp_general~df_moral$gender)
t.test(df_moral$supp_neg~df_moral$gender)
t.test(df_moral$supp_pos~df_moral$gender)
## dyad ----
df_dyad2 = df_dyad %>% filter(!gender == 8)
t.test(df_dyad2$supp_original_a~df_dyad2$gender)
t.test(df_dyad2$supp_general_a~df_dyad2$gender)
t.test(df_dyad2$supp_neg_a~df_dyad2$gender)
t.test(df_dyad2$supp_pos_a~df_dyad2$gender)
## thesis -----
t.test(df_thesis$supp_neg~df_thesis$gender1)
t.test(df_thesis$supp_pos~df_thesis$gender1)
## MIDUS2----
t.test(df_MIDUS_2wave$supp_original~df_MIDUS_2wave$B1PRSEX)
t.test(df_MIDUS_2wave$supp_general~df_MIDUS_2wave$B1PRSEX)
t.test(df_MIDUS_2wave$supp_pos~df_MIDUS_2wave$B1PRSEX)
t.test(df_MIDUS_2wave$supp_neg~df_MIDUS_2wave$B1PRSEX)
## MIDUS refresher----
t.test(df_MIDUS_refresher$supp_original~df_MIDUS_refresher$RA1PRSEX)
t.test(df_MIDUS_refresher$supp_general~df_MIDUS_refresher$RA1PRSEX)
t.test(df_MIDUS_refresher$supp_neg~df_MIDUS_refresher$RA1PRSEX)
t.test(df_MIDUS_refresher$supp_pos~df_MIDUS_refresher$RA1PRSEX)

# Correlation with DV######
## temproal @t2 ----
temp = 
  df_temporal %>% 
  select(supp_original_t2,supp_general_t2, supp_neg_t2,supp_pos_t2,
         pana_pa_t2, pana_na_t2,swls_t2, pss_total_t2, cope_emotionalsupport_t2, cope_instrumentalsupport_t2) %>% 
  as.matrix() %>% rcorr()
rbind(temp$r[,"supp_original_t2"] %>% round(3),temp$P[,"supp_original_t2"] %>% round(3)) 
rbind(temp$r[,"supp_general_t2"] %>% round(3),temp$P[,"supp_general_t2"] %>% round(3)) 
rbind(temp$r[,"supp_neg_t2"] %>% round(3),temp$P[,"supp_neg_t2"] %>% round(3)) 
rbind(temp$r[,"supp_pos_t2"] %>% round(3),temp$P[,"supp_pos_t2"] %>% round(3)) 

## temproal t2 predicts t3 ----
temp = 
  df_temporal %>% 
  select(supp_original_t2,supp_general_t2, supp_neg_t2,supp_pos_t2,
         pana_pa_t3, pana_na_t3,swls_t3, pss_total_t3, cope_emotionalsupport_t3, cope_instrumentalsupport_t3) %>% 
  as.matrix() %>% rcorr()
rbind(temp$r[,"supp_original_t2"] %>% round(3),temp$P[,"supp_original_t2"] %>% round(3)) 
rbind(temp$r[,"supp_general_t2"] %>% round(3),temp$P[,"supp_general_t2"] %>% round(3)) 
rbind(temp$r[,"supp_neg_t2"] %>% round(3),temp$P[,"supp_neg_t2"] %>% round(3)) 
rbind(temp$r[,"supp_pos_t2"] %>% round(3),temp$P[,"supp_pos_t2"] %>% round(3)) 

##temporal @t3----
temp = 
  df_temporal %>% 
  select(supp_original_t3,supp_general_t3, supp_neg_t3, supp_pos_t3, 
         pana_pa_t3, pana_na_t3,
         swls_t3, pss_total_t3, cope_emotionalsupport_t3, cope_instrumentalsupport_t3,
         scs_interdependent_t3, scs_independent_t3) %>% 
  as.matrix() %>% rcorr()
rbind(temp$r[,"supp_original_t3"] %>% round(3),temp$P[,"supp_original_t3"] %>% round(3)) 
rbind(temp$r[,"supp_general_t3"] %>% round(3),temp$P[,"supp_general_t3"] %>% round(3)) 
rbind(temp$r[,"supp_neg_t3"] %>% round(3),temp$P[,"supp_neg_t3"] %>% round(3)) 
rbind(temp$r[,"supp_pos_t3"] %>% round(3),temp$P[,"supp_pos_t3"] %>% round(3)) 

## Moral----
df_moral_cols
temp = 
  df_moral %>% 
  select(supp_original,supp_general, supp_neg,supp_pos,swls,CESD,
         PWB_total,PWBauto, PWBenvir,PWBgrow,PWBrela,PWBmean,PWBaccept,) %>% 
  cor_mat() %>% cor_mark_significant()
#rbind(temp$r[,"supp_original"] %>% round(3),temp$P[,"supp_original"] %>% round(3)) 
# rbind(temp$r[,"supp_general"] %>% round(3),temp$P[,"supp_general"] %>% round(3)) 
# rbind(temp$r[,"supp_neg"] %>% round(3),temp$P[,"supp_neg"] %>% round(3)) 
# rbind(temp$r[,"supp_pos"] %>% round(3),temp$P[,"supp_pos"] %>% round(3)) 



## Dyad----
df_dyad_cols
temp = 
  df_dyad %>% 
  select(supp_original_a,supp_general_a, supp_neg_a,supp_pos_a,
         pana_pa_a, pana_na_a,
         swls_a,pom_a) %>% 
  as.matrix() %>% rcorr
rbind(temp$r[,"supp_original_a"] %>% round(3),temp$P[,"supp_original_a"] %>% round(3)) 
rbind(temp$r[,"supp_general_a"] %>% round(3),temp$P[,"supp_general_a"] %>% round(3)) 
rbind(temp$r[,"supp_neg_a"] %>% round(3),temp$P[,"supp_neg_a"] %>% round(3)) 
rbind(temp$r[,"supp_pos_a"] %>% round(3),temp$P[,"supp_pos_a"] %>% round(3)) 
## MIDUS 2 wave----
df_MIDUS_2wave_cols
temp = 
  df_MIDUS_2wave %>% 
  select(supp_original,supp_general, supp_neg,supp_pos,
         pana_pa_general, pana_pa_t1,pana_pa_t2,
         pana_na_general,pana_na_t1,pana_na_t2,
         dispa_all,
         trait_anx,state_anx_t1,state_anx_t2,
         dispa_contentment,dispa_joy,dispa_love,dispa_compassion,dispa_gratitude,  
         dispa_hope,dispa_desire,dispa_pride,dispa_amusement,dispa_awe,dispa_interest,
) %>% 
  as.matrix() %>% rcorr()
rbind(temp$r[,"supp_original"] %>% round(3),temp$P[,"supp_original"] %>% round(3)) 
rbind(temp$r[,"supp_general"] %>% round(3),temp$P[,"supp_general"] %>% round(3)) 
rbind(temp$r[,"supp_neg"] %>% round(3),temp$P[,"supp_neg"] %>% round(3)) 
rbind(temp$r[,"supp_pos"] %>% round(3),temp$P[,"supp_pos"] %>% round(3)) 

## MIDUS refresher ----
df_MIDUS_refresher_cols
temp = 
  df_MIDUS_refresher %>%
  select(supp_original,supp_general, supp_neg,supp_pos,
         pana_pa_general, pana_pa_t1,pana_pa_t2,
         pana_na_general,pana_na_t1,pana_na_t2,
         dispa_all,
         trait_anx,state_anx_t1,state_anx_t2,
         iri_all,iri_ec,iri_fantasy,iri_pd,iri_pt,
         dispa_contentment,dispa_joy,dispa_love,dispa_compassion,dispa_gratitude,  
         dispa_hope,dispa_desire,dispa_pride,dispa_amusement,dispa_awe,dispa_interest,
  ) %>% 
  as.matrix() %>% rcorr()
rbind(temp$r[,"supp_original"] %>% round(3),temp$P[,"supp_original"] %>% round(3)) 
rbind(temp$r[,"supp_general"] %>% round(3),temp$P[,"supp_general"] %>% round(3)) 
rbind(temp$r[,"supp_neg"] %>% round(3),temp$P[,"supp_neg"] %>% round(3)) 
rbind(temp$r[,"supp_pos"] %>% round(3),temp$P[,"supp_pos"] %>% round(3)) 

## MIDUS combined ----
temp = 
  df_MIDUS_combined %>%
  select(supp_original, supp_neg,supp_pos, all_of(DV_MIDUS), 
         -satis_rel, -satis_child, -satis_comp, -satis_comp2, -self_esteem_comp, 
         -friend_strain_comp, -fam_strain_comp, -state_anx_t2 
  ) %>% cor_mat %>% cor_gather()

temp %>% filter((var1 == "supp_pos" | var1 == "supp_neg") & 
                (var2 != "supp_pos" & var2 != "supp_neg")) %>% 
  arrange(var1) %>% 
  mutate(p = case_when(p < .001 ~ "***", 
                       p < .01 ~ "**", 
                       p < .05 ~ "*" ,
                       p < .10 ~ "†")) %>% 
  print(n = 50) %>% htmlTable::htmlTable(.)

temp %>% filter((var1 == "supp_original") & 
                  (var2 != "supp_pos" & var2 != "supp_neg")) %>% 
  arrange(var1) %>% 
  mutate(p = case_when(p < .001 ~ "***", 
                       p < .01 ~ "**", 
                       p < .05 ~ "*" ,
                       p < .10 ~ "†")) %>% 
  print(n = 50) %>% htmlTable::htmlTable(.)


## Common cold ---- 
temp = 
  df_commoncold %>%
  select(supp_original,supp_neg,supp_pos, all_of(DV_common_cold), 
  ) %>% cor_mat %>% cor_gather()
temp %>% filter((var1 == "supp_original") & 
                  (var2 != "supp_pos" & var2 != "supp_neg")) %>% 
  arrange(var1) %>% 
  mutate(p = case_when(p < .001 ~ "***", 
                       p < .01 ~ "**", 
                       p < .05 ~ "*" ,
                       p < .10 ~ "†")) %>% 
  print(n = 50) %>% htmlTable::htmlTable(.)

## thesis ----
temp = 
  df_thesis %>% 
  select(supp_neg,supp_pos,
         swls,cesd,
         matches("^pwb_")) %>% 
  cor_mat %>% cor_gather()

temp %>% filter((var1 == "supp_pos" | var1 == "supp_neg") & 
                  (var2 != "supp_pos" & var2 != "supp_neg")) %>% 
  arrange(var1) %>% 
  mutate(p = case_when(p < .001 ~ "***", 
                       p < .01 ~ "**", 
                       p < .05 ~ "*" ,
                       p < .10 ~ "†")) %>% 
  print(n = 50) %>% htmlTable::htmlTable(.)

rbind(temp$r[,"supp_neg"] %>% round(3),temp$P[,"supp_neg"] %>% round(3)) 
rbind(temp$r[,"supp_pos"] %>% round(3),temp$P[,"supp_pos"] %>% round(3)) 

## US new ---- 
temp = 
  df_us_new %>%
  select(supp_neg_comp_4,supp_pos_comp_4, matches("comp$"), -matches("^z_")) %>% 
  cor_mat %>% cor_gather()
temp %>% filter((var1 == "supp_pos_comp_4" | var1 == "supp_neg_comp_4") & 
                  (var2 != "supp_pos_comp_4" & var2 != "supp_neg_comp_4")) %>% 
  arrange(var1) %>% 
  mutate(p = case_when(p < .001 ~ "***", 
                       p < .01 ~ "**", 
                       p < .05 ~ "*" ,
                       p < .10 ~ "†")) %>% 
  print(n = 50) %>% htmlTable::htmlTable(.)

## Partial correlation#####
# Creat a function to get the beta-----

beta_multiple_reg = function(DV_list, supp_neg_var, supp_pos_var, df){
  r_and_p = c()
  #supp_neg = c(supp_neg); supp_pos = c(supp_pos)
  supp_neg_IV = df %>% pull(supp_neg_var) %>% scale(., scale = T) %>% as.numeric()
  supp_pos_IV = df %>% pull(supp_pos_var)  %>% scale(., scale = T) %>% as.numeric()
  for (DV in DV_list){
    print(DV)
    DV = df %>% pull(DV) %>% scale(., scale = T) %>% as.numeric()
    Valid_n = tibble(supp_neg_IV, supp_pos_IV, DV) %>% drop_na %>% nrow
    result_table = summaryh(lm(DV ~ supp_neg_IV+supp_pos_IV))
    print(result_table)
    for (i in 2:3){
      partial_r = result_table$results[i] %>% str_extract(., "b = [−]{0,1}0.[0-9]{1,3}") %>% str_extract(., "[−]{0,1}0.[0-9]{2}") 
      p_val = result_table$results[i] %>% str_extract(., "p [=|<] .[0-9]+") 
      if (p_val == "p < .001") {
        p_star = "***"
      } else {
        p_val = p_val %>% str_extract(., ".[0-9]+") %>% as.numeric()
        if (p_val == .001 | p_val < .01){
          p_star = "**"
        } else if (p_val < .05){
          p_star = "*"
        } else if (p_val <= .10){
          p_star = "†"
        } else {
          p_star = ""
        }
      }
      r_and_p = c(r_and_p, str_c(partial_r, p_star, sep = ""))
    }
    r_and_p = c(r_and_p, Valid_n)
  }
  out_table = tibble(DV = DV_list, 
                     supp_neg = r_and_p[seq(1, length(r_and_p), by = 3)], 
                     supp_pos = r_and_p[seq(2, length(r_and_p), by = 3)], 
                     Valid_cases = r_and_p[seq(3, length(r_and_p), by = 3)])
  return(out_table)
}

## temproal @t2 ----
DV_list = c("swls_t2", 
            "pss_total_t2")
beta_multiple_reg(DV_list, "supp_neg_t2", "supp_pos_t2", df_temporal)
beta_multiple_reg(DV_list, "supp_general_t2", "supp_pos_t2", df_temporal)
summaryh(lm(scale(swls_t2) ~ scale(supp_pos_t2)+scale(supp_general_t2),df_temporal))

for (DV in DV_list){
  formula = as.formula(str_c(DV, "~supp_original_t2"))
  out = summaryh(lm(formula,df_temporal))
  cat("\n------Predicting ", DV ,"----------\n")
  print(out)
}

## temproal @t3 ----
DV_list = c( "pana_pa_t3", "pana_na_t3","swls_t3", "pss_total_t3", 
             "cope_emotionalsupport_t3","cope_instrumentalsupport_t3", 
             "scs_interdependent_t3", "scs_independent_t3")
beta_multiple_reg(DV_list, "supp_neg_t3", "supp_pos_t3", df_temporal)

## moral ----
DV_moral = c("swls", "CESD",
             "PWB_total", "PWBrela","PWBauto", "PWBenvir","PWBgrow", "PWBmean","PWBaccept")
out = beta_multiple_reg(DV_list, "supp_neg", "supp_pos", df_moral)
print(out, n=40)
cor.test(df_moral$PWB_total, df_moral$PWBmean)

summaryh(lm(scale(PWBrela) ~ scale(supp_pos)+scale(supp_general),df_moral))
summaryh(lm(scale(PWBrela) ~ scale(supp_neg)+scale(supp_general),df_moral))
summaryh(lm(scale(PWBrela) ~ scale(supp_original),df_moral))

summaryh(lm(scale(PWBmean) ~ scale(supp_pos)+scale(supp_neg),df_moral))


## Dyad ----
DV_list = c( "swls_a", "pom_a")
out = beta_multiple_reg(DV_list, "supp_neg_a", "supp_pos_a", df_dyad)
print(out, n=40)
summaryh(lm(scale(swls_a) ~ scale(supp_original_a),df_dyad))
summaryh(lm(scale(swls_a) ~ scale(supp_pos_a),df_dyad))
summaryh(lm(scale(swls_a) ~ scale(supp_neg_a)+scale(supp_pos_a),df_dyad))
summaryh(lm(scale(swls_a) ~ scale(supp_original_a)+scale(supp_pos_a),df_dyad))
summaryh(lm(scale(swls_a) ~ scale(supp_original_a)+scale(supp_neg_a),df_dyad))
summaryh(lm(scale(swls_a) ~ scale(supp_original_a)+scale(supp_neg_a)+scale(supp_pos_a),df_dyad))
car::vif(lm(swls_a ~ supp_original_a+supp_neg_a,df_dyad))

## MIDUS wave 2 ----
DV_list = c( "trait_anx","state_anx_t1","state_anx_t2",
             "satis_overall", "satis_rel", "satis_child")
other_DV = (df_MIDUS_2wave_merge_cols[df_MIDUS_2wave_merge_cols %>% str_detect(".*_comp")]) %>% head(14)
DV_list = c(DV_list, other_DV, "pwb_all_comp2")
out = beta_multiple_reg(DV_list, "supp_neg", "supp_pos", df_MIDUS_2wave_merge) 
print(out, n=40)

## MIDUS refresher -----
DV_list = c( "trait_anx","state_anx_t1","state_anx_t2",
             "satis_overall", "satis_rel", "satis_child")
other_DV = (df_MIDUS_refresher_merge_cols[df_MIDUS_refresher_merge_cols %>% str_detect(".*_comp")]) %>% head(14)
DV_list = c(DV_list, other_DV, "pwb_all_comp2")
out = beta_multiple_reg(DV_list, "supp_neg", "supp_pos", df_MIDUS_refresher_merge) 
print(out, n=40)

## MIDUS Combined  ----
out = beta_multiple_reg(DV_MIDUS, "supp_neg", "supp_pos", df_MIDUS_combined) 
print(out, n=40)

## Common cold  ----
DVs = (df_commoncold_cols[df_commoncold_cols %>% str_detect(".*_comp")]) 
out = beta_multiple_reg(DVs, "supp_neg", "supp_pos",
                        df_commoncold)
print(out)
summaryh(lm(tas_desc_comp ~ supp_neg + supp_pos, df_commoncold))
df_commoncold %>% select(contains("TAS"))

## Thesis ----
DV_list = c( "swls", "cesd",
             "pwb_total_comp", "pwb_auto_comp","pwb_mastery_comp","pwb_growth_comp",
             "pwb_rel_comp","pwb_meaning_comp", "pwb_accept_comp")
out = beta_multiple_reg(DV_list, "supp_neg", "supp_pos", df_thesis) 
print(out, n=40)

out = beta_multiple_reg(DV_list, "neg_supp2", "pos_supp1", df_thesis) 
print(out, n=40)

out = beta_multiple_reg(DV_list, "neg_supp1", "pos_supp2", df_thesis) 
print(out, n=40)

summaryh(lm(scale(pwb_accept, scale = T)~scale(neg_supp1, scale = T)+scale(pos_supp2, scale=T),df_thesis))
summaryh(lm(scale(pwb_accept, scale=T)~scale(neg_supp2, scale = T)+scale(pos_supp1, scale = T),df_thesis))
colnames(df_thesis)

## US new ---- 
df_us_new_cols
DV_list = c("swls_comp", "depression_comp",
             "pwb_comp", "pwb_auto_comp","pwb_mastery_comp","pwb_growth_comp",
             "pwb_rel_comp","pwb_meaning_comp", "pwb_accept_comp")
out = beta_multiple_reg(DV_list, "supp_neg_comp_4", "supp_pos_comp_4", df_us_new %>% filter(!exclude == 1)) 
print(out, n=40)

out = beta_multiple_reg(DV_list, "supp_neg_comp_2", "supp_pos_comp_2", df_us_new) 
print(out, n=40)

out = beta_multiple_reg(DV_list, "supp_neg_comp_4", "supp_pos_comp_4", df_us_new %>% filter(race == 1)) 
print(out, n=40)


# Moderation: self-constural -----
beta_multiple_reg_mod = function(DV_list, supp_neg_var, supp_pos_var, mod_var, df){
  r_and_p = c()
  supp_neg_IV = df %>% pull(supp_neg_var) %>% scale(., scale = T) %>% as.numeric()
  supp_pos_IV = df %>% pull(supp_pos_var)  %>% scale(., scale = T) %>% as.numeric()
  MOD = df %>% pull(mod_var)  %>% scale(., scale = T) %>% as.numeric()
  
  for (DV in DV_list){
    print(DV)
    DV = df %>% pull(DV) %>% scale(., scale = T) %>% as.numeric()
    result_table = summaryh(lm(DV ~ supp_neg_IV*MOD+supp_pos_IV*MOD))
    print(result_table)
    for (i in 2:3){
      partial_r = result_table$results[i] %>% str_extract(., "b = [−]{0,1}0.[0-9]{1,3}") %>% str_extract(., "[−]{0,1}0.[0-9]{2}") 
      p_val = result_table$results[i] %>% str_extract(., "p [=|<] .[0-9]+") 
      if (p_val == "p < .001") {
        p_star = "***"
      } else {
        p_val = p_val %>% str_extract(., ".[0-9]+") %>% as.numeric()
        if (p_val == .001 | p_val < .01){
          p_star = "**"
        } else if (p_val < .05){
          p_star = "*"
        } else if (p_val <= .10){
          p_star = "†"
        } else {
          p_star = ""
        }
      }
      r_and_p = c(r_and_p, str_c(partial_r, p_star, sep = ""))
    }
  }
  out_table = tibble(DV = DV_list, supp_neg = r_and_p[seq(1, length(r_and_p), by = 2)], supp_pos = r_and_p[seq(2, length(r_and_p), by = 2)])
  return(out_table)
}


## MIDUS2  ---- 
DV_list = c( "pana_pa_general", "pana_pa_t1","pana_pa_t2",
             "pana_na_general","pana_na_t1","pana_na_t2",
             "dispa_all",
             "trait_anx_trait","trait_anx_t1","trait_anx_t2",
             "dispa_contentment", "dispa_joy",
             "dispa_love","dispa_compassion",
             "dispa_gratitude","dispa_hope","dispa_desire",
             "dispa_pride","dispa_amusement","dispa_awe","dispa_interest",
             "satis_overall", "satis_rel", "satis_children")
other_DV = (df_MIDUS_2wave_merge_cols[df_MIDUS_2wave_merge_cols %>% str_detect(".*_comp")]) %>% head(14)
DV_list = c(DV_list, other_DV, "pwb_all_comp2")
out = beta_multiple_reg_mod(DV_list, "z_supp_neg", "z_supp_pos", "z_scs_inter_comp", df_MIDUS_2wave_merge) 
print(out, n = 50)


### Refresher 

beta_multiple_reg_mod(DV_list, "z_supp_neg", "z_supp_pos", "z_scs_inter_comp", 
                  df_MIDUS_refresher_merge) 

beta_multiple_reg_mod(DV_list, "z_supp_neg", "z_supp_pos", "z_scs_inde_comp", 
                      df_MIDUS_refresher_merge) 



df_MIDUS_refresher_merge %>% select(z_scs_inter_comp)

# Interpersonal goals moderation ####
summaryh(lm(swls_a~scale(comgoal_compas_a)*scale(erq_suppression_a) + scale(comgoal_selfimage_a)*scale(erq_suppression_a), df_dyad))
summaryh(lm(swls_a~scale(comgoal_compas_a)*scale(supp_pos_a) + scale(comgoal_compas_a)*scale(supp_neg_a), df_dyad))
summaryh(lm(swls_a~scale(comgoal_compas_a)*scale(supp_pos_a) + scale(comgoal_selfimage_a)*scale(supp_pos_a) +
              scale(comgoal_compas_a)*scale(supp_neg_a) + scale(comgoal_selfimage_a)*scale(supp_neg_a),
            df_dyad))

summaryh(lm(pom_a~scale(comgoal_compas_a)*scale(erq_suppression_a) + scale(comgoal_selfimage_a)*scale(erq_suppression_a), df_dyad))
summaryh(lm(pom_a~scale(comgoal_compas_a)*scale(supp_pos_a) + scale(comgoal_compas_a)*scale(supp_neg_a), df_dyad))
summaryh(lm(pom_a~scale(comgoal_compas_a)*scale(supp_pos_a) + scale(comgoal_selfimage_a)*scale(supp_pos_a) +
              scale(comgoal_compas_a)*scale(supp_neg_a) + scale(comgoal_selfimage_a)*scale(supp_neg_a),
            df_dyad))

summaryh(lm(swls~z_compassionate*z_pos_supp + z_self_image*z_pos_supp, df_thesis))
summaryh(lm(swls~z_compassionate*z_neg_supp + z_self_image*z_neg_supp, df_thesis))
summaryh(lm(swls~z_compassionate*z_pos_supp + z_self_image*z_pos_supp +
              z_compassionate*z_neg_supp + z_self_image*z_neg_supp,
            df_thesis))

summaryh(lm(z_pwb_Relations~z_compassionate*z_pos_supp + z_self_image*z_pos_supp, df_thesis))
summaryh(lm(z_pwb_Relations~z_compassionate*z_neg_supp + z_self_image*z_neg_supp, df_thesis))
summaryh(lm(z_pwb_Relations~z_compassionate*z_pos_supp + z_self_image*z_pos_supp +
              z_compassionate*z_neg_supp + z_self_image*z_neg_supp,
            df_thesis))

summaryh(lm(pwb_total~z_compassionate*z_pos_supp + z_self_image*z_pos_supp, df_thesis))
summaryh(lm(pwb_total~z_compassionate*z_neg_supp + z_self_image*z_neg_supp, df_thesis))
summaryh(lm(pwb_total~z_compassionate*z_pos_supp + z_self_image*z_pos_supp +
              z_compassionate*z_neg_supp + z_self_image*z_neg_supp,
            df_thesis))


# Controlling for age and sex -----
## MIDUS Combined ---- 
df_MIDUS_combined = 
  df_MIDUS_combined %>% 
  mutate(z_supp_pos = scale(supp_pos, scale= T), 
         z_supp_neg = scale(supp_neg, scale = T),
         Sex = as.factor(Sex),
         z_Age = scale(Age, scale = T),
         across(DV_MIDUS, scale, scale = T, .names = "z_{col}"))
for (dv in DV_MIDUS){
  dv = str_c("z_", dv)
  reg_formula = str_c(dv, "~z_supp_pos+Sex +z_supp_neg+Sex+Age")
  mod = summaryh(lm(reg_formula, df_MIDUS_combined))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}

## Common Cold Combined ---- 

for (dv in DV_common_cold){
  dv = str_c("z_", dv)
  reg_formula = str_c(dv, "~z_supp_pos+Sex +z_supp_neg+z_Age")
  mod = summaryh(lm(reg_formula, df_commoncold))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}

df_commoncold %>% select(contains("age"))

## Thesis ---- 
df_thesis$gender1.1 = df_thesis$gender1 %>% cut(2, labels=c('Female', 'Male'))

DV_thesis = df_thesis %>% select(matches("^z.*comp$"), z_swls, z_cesd) %>% colnames()
for (dv in DV_thesis){
  reg_formula = str_c(dv, "~z_pos_supp+z_neg_supp+gender1.1+age")
  mod = summaryh(lm(reg_formula, df_thesis))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}

## US new ---- 
DV_US_new = df_us_new %>% select(matches("^z.*comp$")) %>% colnames()
df_us_new$gender_cat = df_us_new$gender %>% cut(3, labels=c('Female', 'Male', 'Other'))
for (dv in DV_US_new){
  reg_formula = str_c(dv, "~z_supp_pos_comp_4+z_supp_neg_comp_4+gender_cat+age")
  mod = summaryh(lm(reg_formula, df_us_new %>% filter(!gender_cat == "Other")))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}


# Sex moderation ####
summaryh(lm(t2swls_total~t2age + t2gender+scale(supp_pos_t2) + scale(supp_neg_t2), df_temporal))
summaryh(lm(t2pss_total~t2age + t2gender+scale(supp_pos_t2) + scale(supp_neg_t2), df_temporal))


df_moral_cols
summaryh(lm(swls~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))
summaryh(lm(PWB_total~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))
summaryh(lm(PWBrela~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))
summaryh(lm(PWBauto~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))
summaryh(lm(PWBenvir~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))
summaryh(lm(PWBgrow~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))
summaryh(lm(PWBmean~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))
summaryh(lm(PWBaccept~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))

summaryh(lm(PWB_total~gender*scale(supp_pos) + gender*scale(supp_neg), df_moral))
summaryh(lm(PWBrela~gender*scale(supp_pos) + gender*scale(supp_neg), df_moral))
summaryh(lm(PWBauto~gender*scale(supp_pos) + gender*scale(supp_neg), df_moral))
summaryh(lm(PWBenvir~gender*scale(supp_pos) + gender*scale(supp_neg), df_moral))
summaryh(lm(PWBgrow~gender*scale(supp_pos) + gender*scale(supp_neg), df_moral))
summaryh(lm(PWBmean~gender*scale(supp_pos) + gender*scale(supp_neg), df_moral))
summaryh(lm(PWBaccept~gender*scale(supp_pos) + gender*scale(supp_neg), df_moral))


summaryh(lm(PWBrela~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))
summaryh(lm(CESD~age+gender+scale(supp_pos) + scale(supp_neg), df_moral))

df_dyad_cols
summaryh(lm(swls_a~age+gender+scale(supp_pos_a) + scale(supp_neg_a), df_dyad))
summaryh(lm(pom_a~age+gender+scale(supp_pos_a) + scale(supp_neg_a), df_dyad))
df_dyad_2 = 
  df_dyad %>% 
  mutate(z_pom_a = scale(pom_a) %>% as.numeric(), 
         z_supp_pos_a = scale(supp_pos_a) %>% as.numeric(), 
         z_supp_neg_a = scale(supp_neg_a) %>% as.numeric()) %>% 
  filter(gender !=8)
simple_slopes(lm(z_pom_a~gender*z_supp_neg_a+gender*z_supp_pos_a, df_dyad_2))
summaryh(lm(z_pom_a~gender*z_supp_pos_a + gender*z_supp_neg_a, df_dyad_2))
sjPlot::plot_model(lm(z_pom_a~z_supp_neg_a*gender+z_supp_pos_a*gender , df_dyad_2), 
                   type = "int")


## MIDUS Combined ---- 
for (dv in DV_MIDUS){
  dv = str_c("z_", dv)
  reg_formula = str_c(dv, "~z_supp_pos*Sex +z_supp_neg*Sex")
  mod = summaryh(lm(reg_formula, df_MIDUS_combined))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}
summaryh(lm(z_satis_overall ~z_supp_pos*Sex +z_supp_neg*Sex, df_MIDUS_combined))
simple_slopes(lm(z_satis_overall ~z_supp_pos*Sex +z_supp_neg*Sex, df_MIDUS_combined))

for (dv in DV_MIDUS){
  dv = str_c("z_", dv)
  reg_formula = str_c(dv, "~z_supp_pos+z_supp_neg+source")
  mod = summaryh(lm(reg_formula, df_MIDUS_combined))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}

## Common Cold ---- 

for (dv in DV_common_cold){
  dv = str_c("z_", dv)
  reg_formula = str_c(dv, "~z_supp_pos*Sex +z_supp_neg*Sex")
  mod = summaryh(lm(reg_formula, df_commoncold))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}

simple_slopes(lm(z_isel_belong_comp ~z_supp_pos*Sex +z_supp_neg*Sex, df_commoncold))
simple_slopes(lm(z_isel_belong_comp ~z_supp_neg*Sex+z_supp_pos*Sex , df_commoncold))
simple_slopes(lm(z_isel_appraisal_comp ~+z_supp_neg*Sex+z_supp_pos*Sex , df_commoncold))
simple_slopes(lm(z_tas_desc_comp ~+z_supp_neg*Sex+z_supp_pos*Sex , df_commoncold))


## Thesis ----
df_thesis$gender1.1 = df_thesis$gender1 %>% cut(2, labels=c('Female', 'Male'))

for (dv in DV_thesis){
  reg_formula = str_c(dv, "~z_pos_supp*gender1.1 +z_neg_supp*gender1.1")
  mod = summaryh(lm(reg_formula, df_thesis))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}

simple_slopes(lm(z_pwb_relations ~z_pos_supp*gender1.1 + z_neg_supp*gender1.1, df_thesis))
simple_slopes(lm(z_pwb_accept ~z_neg_supp*gender1.1+z_pos_supp*gender1.1, df_thesis))
simple_slopes(lm(z_pwb_total ~z_neg_supp*gender1.1+z_pos_supp*gender1.1, df_thesis))


## US new ---- 
for (dv in DV_US_new){
  reg_formula = str_c(dv, "~z_supp_pos_comp_4*gender_cat+z_supp_neg_comp_4*gender_cat")
  mod = summaryh(lm(reg_formula, df_us_new %>% filter(!gender_cat == "Other")))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}

simple_slopes(lm(z_pwb_accept_comp ~z_supp_neg_comp_4*gender_cat+z_supp_pos_comp_4*gender_cat, df_us_new %>% filter(!gender_cat == "Other")))


# Reliability Alpha  ######

## Temporal @t2----
df_temporal_cols
alpha = df_temporal %>% select(t2erq2, t2erq6, supp_pos_t2, supp_neg_t2) %>% psych::alpha()
alpha$total["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_pos_t2",]["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_neg_t2",]["raw_alpha"] %>% round(3)

## Temporal @t3 ----
alpha = df_temporal %>% select(t3erq2, t3erq6, supp_pos_t3, supp_neg_t3) %>% psych::alpha()
alpha$total["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_pos_t3",]["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_neg_t3",]["raw_alpha"] %>% round(3)

## Moral ----
alpha = df_moral %>% select(erq2, erq6, supp_pos, supp_neg) %>% psych::alpha()
alpha$total["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_pos",]["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_neg",]["raw_alpha"] %>% round(3)

## Dyad ----
alpha = df_dyad %>% select(erq2, erq6, supp_pos_a, supp_neg_a) %>% psych::alpha()
alpha$total["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_pos_a",]["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_neg_a",]["raw_alpha"] %>% round(3)

## MIDUS wave 2 ----
alpha = df_MIDUS_2wave %>% select(B5SES02, B5SES06, supp_pos, supp_neg) %>% psych::alpha()
alpha$total["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_pos",]["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_neg",]["raw_alpha"] %>% round(3)


for (pwb_facet in c("auto", "mastery", "growth", "rel", "purpose", "accept")){
  pwb_pattern = str_c("pwb_",pwb_facet, "[1-7]$") 
  pwb_items_original = df_MIDUS_2wave_merge_cols[str_detect(df_MIDUS_2wave_merge_cols, pwb_pattern)]
  pwb_pattern_rev = str_c("pwb_",pwb_facet, "[1-7]_r")
  pwb_items_rev = df_MIDUS_2wave_merge_cols[str_detect(df_MIDUS_2wave_merge_cols, pwb_pattern_rev)]
  pwb_items_final = c(pwb_items_original[!(pwb_items_original) %in% (pwb_items_rev %>% str_remove_all("_r$"))], pwb_items_rev)
  alpha = df_MIDUS_2wave_merge %>% 
    select(pwb_items_final) %>% 
    mutate(across(everything(), as.numeric)) %>% psych::alpha() 
  cat(pwb_pattern, alpha$total$raw_alpha %>% round(2), "\n")
  print(df_MIDUS_2wave_merge %>% 
          select(pwb_items_final) %>% 
          transmute(pwb_mean_comp = rowMeans(across(everything(), na.rm = T))) %>% 
          summarise(mean = mean(pwb_mean_comp, na.rm = T) %>% round(2), 
                    sd = sd(pwb_mean_comp, na.rm = T) %>% round(2), 
                    n = sum(!is.na(pwb_mean_comp))))
}

 df_MIDUS_2wave_merge %>% 
  select(matches("pwb_accept[1-7]"), 
         -pwb_accept1, -pwb_accept2, -pwb_accept4, -pwb_accept7) %>% 
  transmute(comp = rowMeans(across(everything(), na.rm = T))) %>% 
  summarise(mean(comp, na.rm = T) %>% round(3), sd(comp, na.rm = T)) 

alpha = df_MIDUS_2wave_merge %>% 
  select(matches("fam_support[1-4]")) %>% 
  mutate(across(everything(), as.numeric)) %>% psych::alpha() 

df_MIDUS_2wave_merge %>% select(contains("B5SST"), -B5SST)

## MIDUS refresher ----
alpha = df_MIDUS_refresher %>% select(RA5SES02, RA5SES06, supp_pos, supp_neg) %>% psych::alpha()
alpha$total["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_pos",]["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_neg",]["raw_alpha"] %>% round(3)

for (pwb_facet in c("auto", "mastery", "growth", "rel", "purpose", "accept")){
  pwb_pattern = str_c("pwb_",pwb_facet, "[1-7]$") 
  pwb_items_original = df_MIDUS_refresher_merge_cols[str_detect(df_MIDUS_refresher_merge_cols, pwb_pattern)]
  pwb_pattern_rev = str_c("pwb_",pwb_facet, "[1-7]_r")
  pwb_items_rev = df_MIDUS_refresher_merge_cols[str_detect(df_MIDUS_refresher_merge_cols, pwb_pattern_rev)]
  pwb_items_final = c(pwb_items_original[!(pwb_items_original) %in% (pwb_items_rev %>% str_remove_all("_r$"))], pwb_items_rev)
    alpha = df_MIDUS_refresher_merge %>% 
    select(pwb_items_final) %>% 
    mutate(across(everything(), as.numeric)) %>% psych::alpha() 
  cat(pwb_pattern, alpha$total$raw_alpha %>% round(2), "\n")
  print(df_MIDUS_refresher_merge %>% 
    select(pwb_items_final) %>% 
    transmute(pwb_mean_comp = rowMeans(across(everything(), na.rm = T))) %>% 
    summarise(mean = mean(pwb_mean_comp, na.rm = T) %>% round(2), 
              sd = sd(pwb_mean_comp, na.rm = T) %>% round(2), 
              n = sum(!is.na(pwb_mean_comp))))
}

alpha = df_MIDUS_refresher_merge %>% 
  select(matches("friend_support[1-4]")) %>% 
  mutate(across(everything(), as.numeric)) %>% psych::alpha() 

df_MIDUS_refresher_merge %>% 
  select(matches("friend_support[1-4]")) %>% 
  transmute(mean_comp = rowMeans(across(everything(), na.rm = T))) %>% 
  mutate(mean_comp = 5 - mean_comp) %>% 
  summarise(mean = mean(mean_comp, na.rm = T) %>% round(2), 
            sd = sd(mean_comp, na.rm = T) %>% round(2), 
            n = sum(!is.na(mean_comp)))

## MIDUS commbined ----
alpha = df_MIDUS_combined %>% select(supp_gen_1, supp_gen_2, supp_pos, supp_neg) %>% psych::alpha()
alpha$total["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_pos",]["raw_alpha"] %>% round(3) 
alpha$alpha.drop["supp_neg",]["raw_alpha"] %>% round(3)

## Common cold ---- 

df_commoncold %>% select(ERQ2, ERQ6, supp_pos, supp_neg) %>% psych::alpha()

##Thesis ----
df_thesis %>% select(pos_supp1, pos_supp2, neg_supp1, neg_supp2) %>% psych::alpha()

df_thesis %>% select(swls1:swls5) %>% psych::alpha()
df_thesis %>% select(cesd1:cesd4,cesd5r, cesd6:cesd7, cesd8r, cesd9, cesd10) %>% psych::alpha()

df_thesis %>% select(pos_supp1, pos_supp2) %>% psych::alpha()
df_thesis %>% select(neg_supp1, neg_supp2) %>% psych::alpha()
df_thesis %>% select(neg_supp1, neg_supp2) %>% cor

pwb_items_list = df_thesis_cols[str_detect(df_thesis_cols,"pwb")]
pwb_alpha = c()
for (item_num in c(1:18)){
  pwb_item = paste("pwb", item_num, sep="")
  pwb_item_r = paste(pwb_item, "r", sep="")
  if (pwb_item_r %in% pwb_items_list){
    pwb_alpha = c(pwb_alpha, pwb_item_r)
  }else{
    pwb_alpha = c(pwb_alpha, pwb_item)
  }
}
#PWB_total
df_thesis %>% select(pwb_alpha) %>% psych::alpha()
#autonomy
df_thesis %>% select(pwb15r, pwb17, pwb18) %>% psych::alpha()
#mastery
df_thesis %>% select(pwb4r, pwb8, pwb9) %>% psych::alpha()
#growth
df_thesis %>% select(pwb11, pwb12, pwb14r) %>% psych::alpha()
#relations
df_thesis %>% select(pwb6r, pwb13, pwb16r) %>% psych::alpha()
#acceptance
df_thesis %>% select(pwb1, pwb2, pwb5r) %>% psych::alpha()
#meaning 
df_thesis %>% select(pwb3, pwb7r, pwb10r) %>% psych::alpha()


## US new ---- 
#PWB_total
df_us_new %>% select(pwb_alpha) %>% psych::alpha()
#autonomy
df_us_new %>% select(pwb15r, pwb17, pwb18) %>% psych::alpha()
#mastery
df_us_new %>% select(pwb4r, pwb8, pwb9) %>% psych::alpha()
#growth
df_us_new %>% select(pwb11, pwb12, pwb14r) %>% psych::alpha()
#relations
df_us_new %>% select(pwb6r, pwb13, pwb16r) %>% psych::alpha()
#acceptance
df_us_new %>% select(pwb1, pwb2, pwb5r) %>% psych::alpha()
#meaning 
df_us_new %>% filter(!exclude == 1) %>% select(pwb3, pwb7r, pwb10r) %>% psych::alpha()
## pwb7 = “I live life one day at a time and don't really think about the future.”


df_us_new %>% select(SWLS_1:SWLS_5) %>% psych::alpha()
df_us_new %>% select(CESD_1:CESD_4,cesd5_r, CESD_6:CESD_7, cesd8_r, CESD_9, CESD_10) %>% psych::alpha()

df_us_new %>% select(suppression_1:suppression_4) %>% psych::alpha()
df_us_new %>% select(suppression_5:suppression_8) %>% psych::alpha()

df_us_new %>% select(contains("cesd")) 
# Reliability Omega ----- 

## Temporal ----
mod_spec_supp = "supp =~ POS*supp_pos_t2 + NEG*supp_neg_t2 + t2erq2 + t2erq6
 DIFF := NEG - POS"
fit_mod_supp = cfa(mod_spec_supp, std.lv = T, missing = "direct", estimator = "MLR", df_temporal)
summary(fit_mod_supp, fit.measures = T)
reliability(fit_mod_supp)
standardizedSolution(fit_mod_supp) %>% filter(lhs == "supp" | lhs == "DIFF")

## Moral ---- 
mod_spec_supp = "supp =~ POS*supp_pos + NEG*supp_neg + erq2 + erq6
 DIFF := NEG - POS 
"
fit_mod_supp = cfa(mod_spec_supp, std.lv = T, missing = "direct", estimator = "MLR", df_moral)
summary(fit_mod_supp, fit.measures = T)
reliability(fit_mod_supp)
standardizedSolution(fit_mod_supp) %>% filter(lhs == "supp" | lhs == "DIFF")

## Dyad ----
mod_spec_supp = 
"supp =~ POS*supp_pos_a + NEG*supp_neg_a + erq2 + erq6
 DIFF := NEG - POS 
"
fit_mod_supp = cfa(mod_spec_supp, std.lv = T, missing = "direct", estimator = "MLR", df_dyad)
summary(fit_mod_supp, fit.measures = T)
reliability(fit_mod_supp)
standardizedSolution(fit_mod_supp) %>% filter(lhs == "supp" | lhs == "DIFF")

## MIDUS combined ----
mod_spec_supp = "supp =~ POS*supp_pos + NEG*supp_neg+ supp_gen_2 +supp_gen_1
 DIFF := NEG - POS "
fit_mod_supp = cfa(mod_spec_supp, std.lv = T, missing = "direct", estimator = "MLR", df_MIDUS_combined)
summary(fit_mod_supp, fit.measures = T)
reliability(fit_mod_supp)
standardizedSolution(fit_mod_supp) %>% filter(lhs == "supp" | lhs == "DIFF")

## Common cold ---- 

mod_spec_supp = "supp =~ POS*supp_pos + NEG*supp_neg + ERQ2 + ERQ6
DIFF := NEG - POS
"
mod_spec_pos = "supp =~ supp_pos + ERQ2 + ERQ6"
mod_spec_neg = "supp =~ supp_neg + ERQ2 + ERQ6"

fit_mod_supp = cfa(mod_spec_supp, df_commoncold, std.lv = T, missing = "direct", estimator = "MLR")
summary(fit_mod_supp, fit.measures = T)
reliability(fit_mod_supp)
standardizedSolution(fit_mod_supp) %>% filter(lhs == "supp" | lhs == "DIFF")
fit_mod_pos = cfa(mod_spec_pos, df_commoncold, std.lv = T, missing = "direct", estimator = "MLR")
summary(fit_mod_pos, fit.measures = T)
reliability(fit_mod_pos)
fit_mod_neg = cfa(mod_spec_neg, df_commoncold, std.lv = T, missing = "direct", estimator = "MLR")
summary(fit_mod_neg, fit.measures = T)
reliability(fit_mod_neg)

## 7.12 All ----
bind_rows(
  df_temporal %>% select(t2erq2, t2erq6, supp_pos_t2, supp_neg_t2) %>% 
    rename(erq2 = `t2erq2`, erq6 = `t2erq6`, supp_pos = `supp_pos_t2`, supp_neg = `supp_neg_t2`), 
  df_moral %>% select(erq2, erq6, supp_pos, supp_neg), 
  df_dyad %>% select(erq2, erq6, supp_pos_a, supp_neg_a) %>% 
    rename(supp_pos = `supp_pos_a`, supp_neg = `supp_neg_a`)
) %>% psych::alpha()


## Criterion variabls ----- 
df_temporal_cols
df_temporal %>% select(t2swls1:t2swls5) %>% psych::alpha()


pwb_items_list = df_moral_cols[str_detect(df_moral_cols,"pwb")]
df_moral_cols
pwb_alpha = c()
for (item_num in c(1:54)){
  pwb_item = paste("pwb", item_num, sep="")
  pwb_item_r = paste(pwb_item, "r", sep="")
  if (pwb_item_r %in% pwb_items_list){
    pwb_alpha = c(pwb_alpha, pwb_item_r)
  }else{
    pwb_alpha = c(pwb_alpha, pwb_item)
  }
}
#PWB_total
df_moral %>% select(pwb_alpha) %>% psych::alpha()
#PWB_pro
df_moral %>% select(pwb1, pwb7r, pwb13r, pwb19, pwb25r, pwb31r, pwb37, pwb43r, pwb49r) %>% psych::alpha()
#PWB_automoy
df_moral %>% select(pwb1, pwb7r, pwb13r, pwb19, pwb25r, pwb31r, pwb37, pwb43r, pwb49r) %>% psych::alpha()


cesd_items_list = df_moral_cols[str_detect(df_moral_cols,"cesd")]
cesd_alpha = c()
for (item_num in c(1:20)){
  cesd_item = paste("cesd", item_num, sep="")
  cesd_item_r = paste(cesd_item, "r", sep="")
  if (cesd_item_r %in% cesd_items_list){
    cesd_alpha = c(cesd_alpha, cesd_item_r)
  }else{
    cesd_alpha = c(cesd_alpha, cesd_item)
  }
}
df_moral %>% select(cesd_alpha) %>% psych::alpha()

df_dyad_cols
df_dyad %>% select(swls1:swls5) %>% psych::alpha()
pom_items_list = df_dyad_cols[str_detect(df_dyad_cols,"pom")]
pom_alpha = c()
for (item_num in c(1:7)){
  pom_item = paste("pom", item_num, sep="")
  pom_item_r = paste(pom_item, "r", sep="")
  if (pom_item_r %in% pom_items_list){
    pom_alpha = c(pom_alpha, pom_item_r)
  }else{
    pom_alpha = c(pom_alpha, pom_item)
  }
}
df_dyad %>% select(pom_alpha) %>% psych::alpha()


# Meta####

## Sample size for MIDUS vars 

df_MIDUS_combined %>% select(supp_pos, supp_neg, state_anx_t1, Age, Sex) %>% drop_na() %>% pull(Sex) %>% as.numeric() %>% (function(x) x-1) %>% mean %>% (function(x) 1-x)
df_MIDUS_combined %>% select(supp_pos, supp_neg, state_anx_t1, Age, Sex) %>% drop_na() %>% pull(Age) %>% mean

df_MIDUS_combined %>% select(contains("anx"))

df_MIDUS_combined %>% select(contains("comp")) 
lm(z_fam_support_comp~z_supp_pos+z_supp_neg, df_MIDUS_combined) %>% summaryh
lm(z_loneliness_comp~z_supp_pos+z_supp_neg, df_commoncold) %>% summaryh
lm(z_depression_comp~scale(supp_neg_comp_4), df_us_new) %>% summaryh



DV_common_cold
DV_MIDUS

metadf_pos_supp = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Meta/Pos Supp.csv")
metadf_neg_supp = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Meta/Neg Supp.csv")
meta_PosSupp <- metacor(r, n, 
                      data = metadf_pos_supp,
                      studlab = metadf_pos_supp$Study_ID,sm = "COR",
                      method.tau = "ML", fixed = F,
                      title = "Positive Suppression and WB")
forest(meta_PosSupp,xlim = c(-.5,.1))
summary(meta_PosSupp)

meta_NegSupp <- metacor(r, n, 
                      data = metadf_neg_supp,
                      studlab = metadf_neg_supp$Study_ID,sm = "COR",
                      method.tau = "ML", fixed = F, 
                      title = "Positive Suppression and WB")
forest(meta_NegSupp,xlim = c(-.5,.3))
summary(meta_NegSupp)

metadf_pos_supp_beta = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Meta/Pos Supp (beta).csv")
meta_PosSupp_beta <- metacor(r, n, 
                        data = metadf_pos_supp_beta,
                        studlab = metadf_pos_supp_beta$Study_ID,sm = "COR",
                        method.tau = "ML", fixed = F, 
                        title = "Positive Suppression and WB")
forest(meta_PosSupp_beta,xlim = c(-.5,.1))
summary(meta_PosSupp_beta)
metareg(formula = ~Gender+Age, x = meta_PosSupp_beta)


metadf_neg_supp_beta = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Meta/Neg Supp (beta).csv")
meta_NegSupp_beta <- metacor(r, n, 
                             data = metadf_neg_supp_beta,
                             studlab = metadf_neg_supp_beta$Study_ID,sm = "COR",
                             method.tau = "ML", fixed = F, 
                             title = "Positive Suppression and WB", subset = )
forest(meta_NegSupp_beta,xlim = c(-.5,.1))
summary(meta_NegSupp_beta)

metareg(formula = ~Gender+Age, x = meta_NegSupp_beta)

## Multi-level Meta (r) ----
metadf_pos_supp_beta_multilevel = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Meta/2. Pos Supp (beta) (Multilevel).csv")

meta_PosSupp_beta_multilevel <- metacor(r, n, 
                             data = metadf_pos_supp_beta_multilevel,
                             studlab = metadf_pos_supp_beta_multilevel$Study_ID,sm = "COR",
                             method.tau = "ML", fixed = F, cluster = Study_ID, 
                             title = "Positive Suppression and WB")
meta_PosSupp_beta_multilevel
meta_PosSupp_beta_multilevel %>% forest()
metareg(formula = ~Gender+Age, x = meta_PosSupp_beta_multilevel)


metadf_neg_supp_beta_multilevel = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Meta/2. Neg Supp (beta) (Multilevel).csv")
meta_NegSupp_beta_multilevel <- metacor(r, n, 
                             data = metadf_neg_supp_beta_multilevel,
                             studlab = metadf_neg_supp_beta_multilevel$Study_ID,sm = "COR",
                             method.tau = "ML", fixed = F, cluster = Study_ID, 
                             title = "Suppression of negative emotion and WB")
meta_NegSupp_beta_multilevel

### Using metafor package to conduct multilevel metareg ----
### Pos -----
metadf_pos_supp_beta_multilevel = 
  metadf_pos_supp_beta_multilevel %>% 
  mutate(z = 0.5*log((1+r)/(1-r)), 
         se_z = (1/(sqrt(n-3))),
         var_z = se_z^2, 
         es_id = row_number()
  ) 

#### 4 lvels: Effect sizes nested within datasets nested within country----
meta_PosSupp_beta_multilevel_v3 = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_pos_supp_beta_multilevel,
         random = ~ 1 | Country/Study_ID/es_id, 
         test = "t", method = "REML")
summary(meta_PosSupp_beta_multilevel_v3)

####  3 level: Effect sizes nested within datasets ----
meta_PosSupp_beta_multilevel_v2 = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_pos_supp_beta_multilevel,
         random = ~ 1 | Study_ID/es_id,  
         test = "t", method = "REML")
summary(meta_PosSupp_beta_multilevel_v2)
esc::convert_z2r(-0.2650) 
esc::convert_z2r(-0.3131) %>% round(2);esc::convert_z2r(-0.2169) %>% round(2)

anova(meta_PosSupp_beta_multilevel_v3, meta_PosSupp_beta_multilevel_v2)

source("~/Desktop/Academy/NTU/Suppression and valence/Meta/dmetar.R")
i2 = var.comp(meta_PosSupp_beta_multilevel_v2) 
i2
####  2 level: Effect sizes nested within datasets ----
meta_PosSupp_beta_multilevel_v2_rmlv3 = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_pos_supp_beta_multilevel,
         random = ~ 1 | Study_ID/es_id, 
         test = "t", method = "REML", sigma2 =  c(0, NA)) # Restricting lv3 == 0

anova(meta_PosSupp_beta_multilevel_v2,meta_PosSupp_beta_multilevel_v2_rmlv3)

#### Meta-regression  ----
meta_PosSupp_beta_multilevel_v2_metareg = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_pos_supp_beta_multilevel,
         random = ~ 1 | Study_ID/es_id, 
         test = "t", method = "REML", mod = ~Age+Gender+Country)
summary(meta_PosSupp_beta_multilevel_v2_metareg)
meta_PosSupp_beta_multilevel_v2_metareg = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_pos_supp_beta_multilevel,
         random = ~ 1 | Study_ID/es_id, 
         test = "t", method = "REML", mod = ~Country)
summary(meta_PosSupp_beta_multilevel_v2_metareg)

### Neg -----
metadf_neg_supp_beta_multilevel = 
  metadf_neg_supp_beta_multilevel %>% 
  mutate(z = 0.5*log((1+r)/(1-r)), 
         se_z = (1/(sqrt(n-3))),
         var_z = se_z^2, 
         es_id = row_number()
  ) 

#### 4 lvels: Effect sizes nested within datasets nested within country----
meta_NegSupp_beta_multilevel_v3 = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_neg_supp_beta_multilevel,
         random = ~ 1 | Country/Study_ID/es_id, 
         test = "t", method = "REML")
summary(meta_NegSupp_beta_multilevel_v3)

####  3 level: Effect sizes nested within datasets ----
meta_NegSupp_beta_multilevel_v2 = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_neg_supp_beta_multilevel,
         random = ~ 1 | Study_ID/es_id,  
         test = "t", method = "REML")
summary(meta_NegSupp_beta_multilevel_v2)

anova(meta_NegSupp_beta_multilevel_v3, meta_NegSupp_beta_multilevel_v2)

esc::convert_z2r(-0.0664) %>% round(2)
esc::convert_z2r(-0.1032) %>% round(2);esc::convert_z2r(-0.0296) %>% round(2)

i2 = var.comp(meta_NegSupp_beta_multilevel_v2) 
i2
####  3 level: Effect sizes nested within datasets ----
meta_NegSupp_beta_multilevel_v2_rmlv3 = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_neg_supp_beta_multilevel,
         random = ~ 1 | Study_ID/es_id, 
         test = "t", method = "REML", sigma2 =  c(0, NA)) # Restricting lv3 == 0

anova(meta_NegSupp_beta_multilevel_v2,meta_NegSupp_beta_multilevel_v2_rmlv3)
summary(meta_NegSupp_beta_multilevel_v2_rmlv3)
meta_NegSupp_beta_multilevel
#### Meta-regression  ----
metadf_neg_supp_beta_multilevel = 
  metadf_neg_supp_beta_multilevel %>% 
  mutate(Country_TW = case_when(Country == "TW" ~ "1", 
                                Country == "US" ~ "0"))
meta_NegSupp_beta_multilevel_v2_rmlv3_metareg = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_neg_supp_beta_multilevel,
         random = ~ 1 | Study_ID/es_id, 
         test = "t", method = "REML", sigma2 =  c(0, NA), 
         mod = ~Age+Gender)
summary(meta_NegSupp_beta_multilevel_v2_rmlv3_metareg)

meta_NegSupp_beta_multilevel_v2_rmlv3_metareg = 
  rma.mv(yi = z, 
         V = var_z, 
         slab = Study_ID,
         data = metadf_neg_supp_beta_multilevel,
         random = ~ 1 | Study_ID/es_id, 
         test = "t", method = "REML", sigma2 =  c(0, NA), 
         mod = ~Country)
summary(meta_NegSupp_beta_multilevel_v2_rmlv3_metareg)

anova(meta_NegSupp_beta_multilevel_v2_rmlv3_metareg, 
      X=rbind(c(1,-1,0,0)))

rma.mv(yi = z, 
       V = var_z, 
       slab = Study_ID,
       data = metadf_neg_supp_beta_multilevel,
       random = ~ 1 | Study_ID/es_id, 
       test = "t", method = "REML", sigma2 =  c(0, NA), 
       mod = ~Country+Age+Gender-1)


meta_NegSupp_beta_multilevel <- metacor(z, n, 
                             data = metadf_neg_supp_beta_multilevel,
                             studlab = metadf_neg_supp_beta_multilevel$Study_ID,sm = "ZCOR",
                             method.tau = "REML", fixed = F,
                             #subgroup.name = "Country"
                             )
summary(meta_NegSupp_beta_multilevel)
metareg(formula = ~Gender+Age+Country, x = meta_NegSupp_beta_multilevel)
update.meta(meta_NegSupp_beta_multilevel, subset = "Country", tau.common = FALSE)


# Power ######
pwr.r.test(n = 205, r = .25)
pwr.r.test(sig.level = .05, r = .25, power = .80)
pwr.r.test(sig.level = .05, r = .22, power = .80)
pwr.r.test(sig.level = .05, r = .20, power = .80)
pwr.r.test(n = 247, r = .25)


# ENDING of Primary analyses ----
# SAVING R Data ----
#save.image("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/2023-05-12.RData")



#2022.10.21 
intaction_reg = function(DV_list, supp_neg_var, supp_pos_var,mod , df){
  r_and_p = c()
  for (DV in DV_list){
    print(DV)
    formual_reg = as.formula(str_c(DV,"~", supp_neg_var,"*", mod ,"+", supp_pos_var, "*", mod))
    result_table = summaryh(lm(formula = formual_reg, data = df))
    print(result_table)
}}
DV_list = c("swls", "cesd","pwb_total", "pwb_autonomy","pwb_mastery","pwb_growth","pwb_relations","pwb_meaning", "pwb_accept")
intaction_reg(DV_list, "z_neg_supp", "z_pos_supp","z_ses" ,df_thesis)


# 2022-11-21 Quant I Plots ####

# Mean-level comparison ----
df_MIDUS_2wave_long = 
  df_MIDUS_2wave %>% 
  select(supp_pos, supp_neg, supp_general) %>% mutate(id = 1:n()) %>% 
  pivot_longer(cols = c(supp_pos, supp_neg, supp_general), names_to = "valence") %>% 
  mutate(valence = recode(valence, supp_pos = "positive" , supp_neg = "negative", supp_general = "general"), 
         source = "MIDUS2") 

df_MIDUS_2wave_long %>% anova_test(dv = value, within = valence, wid = id, effect.size = "pes", detailed = T) 

df_MIDUS_refresher_long = 
  df_MIDUS_refresher %>% 
  select(supp_pos, supp_neg, supp_general) %>% mutate(id = 1:n()) %>% 
  pivot_longer(cols = c(supp_pos, supp_neg, supp_general), names_to = "valence") %>% 
  mutate(valence = recode(valence, supp_pos = "positive" , supp_neg = "negative", supp_general = "general"), 
         source = "MIDUS_refresher") 

df_MIDUS_refresher_long %>% anova_test(dv = value, within = valence, wid = id, effect.size = "pes", detailed = T) 

df_all = 
  bind_rows(df_MIDUS_2wave_long, df_MIDUS_refresher_long) %>%
  mutate(source = "All", 
         id = rep(1:(n()/3),each =3))

df_all %>% anova_test(dv = value, within = valence, wid = id, effect.size = "pes", detailed = T) 

df_all %>% group_by(valence) %>% 
  summarise(mean = mean(value, na.rm = T), sd = sd(value, na.rm = T))

df_all %>% filter(! valence == "general") %>% t_test(value~valence, paired = T)
df_all %>% filter(! valence == "general") %>% cohens_d(value~valence, paired = T)


raincloud_figure = 
  bind_rows(df_MIDUS_2wave_long, df_MIDUS_refresher_long, df_all)  %>% 
  mutate(across(source, factor, levels=c("All","MIDUS2","MIDUS_refresher"))) %>% #change the order of the facet 
  ggplot(aes(x = valence, y = value)) + 
  geom_point(aes(color = valence), position = position_jitter(width=.1, height = .3), size=1, alpha=.8) +
  colorspace::scale_color_discrete_qualitative(palette="Dark 3") + 
  colorspace::scale_fill_discrete_qualitative(palette="Dark 3") +
  stat_summary(fun=mean, # this indicates we want the mean statistic
               geom="point", # we want the mean to be represented by a geom 
               shape=21, # use shape 21 (a circle with fill) for the mean 
               size= 3, col="black", fill="white") + # set size, color
  geom_boxplot(aes(fill=valence), outlier.shape=NA, center = T, 
                    position = position_nudge(x=.15), 
                    errorbar.draw=FALSE, width=.2) +
  geom_half_violin(aes(fill=valence), bw=.45, side="r", position = position_nudge(x=.3), alpha = .5) +
  coord_flip() +
  facet_wrap(~source, nrow = 3) + 
  scale_y_continuous(breaks=seq(1,7,1)) + 
  theme_minimal() + 
  ggtitle("Mean scores of suppression across datasets") + ylab(" ") + xlab(" ") +
  theme(plot.title = element_text(hjust = .5), legend.position="none",panel.grid.major.x=element_line(), text = element_text(size = 18)) 

raincloud_figure
ggsave(raincloud_figure,
       filename="/Users/yuchenwei/Desktop/Academy/01 PhD/Northwestern/2022 Fall/Quant 1/Final Descriptive Data /Raincloudplot_all_included_PlusCombined2.jpeg",
       dpi=400,
       height=20,width=30, units="cm")

# Correlation ------
temp = bind_rows(
  df_MIDUS_2wave %>% select(supp_pos, supp_neg) %>% mutate(source = "MIDUS2"),
  df_MIDUS_refresher %>% select(supp_pos, supp_neg) %>% mutate(source = "MIDUS2_refresher")
)

temp2 = bind_rows(
  temp %>% mutate(source = "All"),
  temp
)

plt = temp %>% ggplot(aes(x=supp_neg, y=supp_pos)) + 
  geom_point(aes(color = source), position = position_jitter(width=.1, height = .3), size=1.5, alpha=.8) +
  scale_x_continuous(breaks=seq(1,7,1)) + scale_y_continuous(breaks=seq(1,7,1)) + 
  geom_smooth(method=lm, mapping = aes(color = source)) + 
  set_theme(base = theme_minimal(), title.align = "center") +
  ylab("Suppression of positive emotions") + xlab("Suppression of negative emotions") +
  ggtitle("Scatter plot of suppression of \nnegative and positive emotions across two datasets")

ggsave(plt + font_size(axis_title.x = 18,axis_title.y = 18, title = 10 , labels.x = 10, labels.y = 10) ,
       filename="/Users/yuchenwei/Desktop/Academy/01 PhD/Northwestern/2022 Fall/Quant 1/Final Descriptive Data /Scatter plot.jpeg",
       dpi=600,
       height=17.5,width=17.5, units="cm")

# Values by age ---- 
df_MIDUS_2wave %>% select(B1PAGE_M2) %>% hist()
df_MIDUS_refresher %>% select(RA1PRAGE) %>% hist()
df_MIDUS_refresher_cols

df_MIDUS_2wave = df_MIDUS_2wave %>% mutate(age_bin = cut(B1PAGE_M2, breaks=c(20, 30, 40, 50, 60, 70, 80), include.lowest=TRUE))
df_MIDUS_refresher = df_MIDUS_refresher %>% mutate(age_bin = cut(RA1PRAGE, breaks=c(20, 30, 40, 50, 60, 70, 80)))


bar_MIDUS2 = 
  df_MIDUS_2wave %>% 
  select(age_bin, supp_pos, supp_neg) %>% mutate(id = 1:n()) %>% 
  pivot_longer(cols = c(supp_pos, supp_neg), names_to = "valence") %>% 
  mutate(valence = recode(valence, supp_pos = "positive" , supp_neg = "negative"), 
         source = "MIDUS_refresher") %>% 
  group_by(age_bin,valence) %>% 
  summarise(mean = mean(value, na.rm = T), sd = sd(value, na.rm = T), n = sum(!is.na(value))) %>% 
  mutate(age_bin = case_when(is.na(age_bin) ~ "(20,30]", TRUE ~ as.character(age_bin))) %>% 
  #bind_rows(tibble(age_bin = c("(20,30]", "(20,30]"), valence = c("negative", "positive"), mean = NA, sd = NA, n = NA)) %>% 
  ggplot(aes(x= age_bin, y=mean, fill = valence)) +
  geom_bar(position=position_dodge(), stat="identity", colour='black', show.legend = T) +
  geom_errorbar(aes(ymin=mean-(1.96*sd/(sqrt(n))), ymax=mean+(1.96*sd/(sqrt(n)))), width=.1,position=position_dodge(.9)) +
  scale_y_continuous(breaks=seq(0, 7, 1), limits=c(0, 7)) + 
  theme_minimal() +
  ggtitle("MIDUS2") + theme(plot.title = element_text(hjust = .5)) + ylab("Value") + xlab(" ")


bar_MIDUS_refresher = 
  df_MIDUS_refresher %>% 
  select(age_bin, supp_pos, supp_neg) %>% mutate(id = 1:n()) %>% 
  pivot_longer(cols = c(supp_pos, supp_neg), names_to = "valence") %>% 
  mutate(valence = recode(valence, supp_pos = "positive" , supp_neg = "negative"), 
         source = "MIDUS_refresher") %>% 
  group_by(age_bin,valence) %>% 
  summarise(mean = mean(value, na.rm = T), sd = sd(value, na.rm = T), n = sum(!is.na(value))) %>% 
  ggplot(aes(x= age_bin, y=mean, fill = valence)) +
  geom_bar(position=position_dodge(), stat="identity", colour='black', show.legend = T) +
  geom_errorbar(aes(ymin=mean-(1.96*sd/(sqrt(n))), ymax=mean+(1.96*sd/(sqrt(n)))), width=.1,position=position_dodge(.9)) +
  scale_y_continuous(breaks=seq(0, 7, 1), limits=c(0, 7)) + 
  theme_minimal() +
  ggtitle("MIDUS_refresher") + theme(plot.title = element_text(hjust = .5)) + ylab("Value") + xlab(" ")


bar_plt = ggarrange(bar_MIDUS2, bar_MIDUS_refresher, nrow = 2, common.legend = T, legend = "right")
ggsave(bar_plt,
       filename="/Users/yuchenwei/Desktop/Academy/01 PhD/Northwestern/2022 Fall/Quant 1/Final Descriptive Data /Bar plot with age.jpeg",
       dpi=600,
       height=17.5,width=17.5, units="cm")

# Age X supp 
F.MOD.REG = function(DV, X, MOD, df){
  formula = as.formula(str_c(DV, "~", X,"*",MOD, "+", "supp_neg+","supp_pos"))
  mod = lm(formula, df)
  out = summaryh(mod)
  out
}

df_MIDUS_2wave$B5PAGE

DV_list = c( "pana_pa_general", "pana_pa_t1","pana_pa_t2",
             "pana_na_general","pana_na_t1","pana_na_t2",
             "dispa_all",
             "trait_anx_trait","trait_anx_t1","trait_anx_t2",
             "dispa_contentment", "dispa_joy",
             "dispa_love","dispa_compassion",
             "dispa_gratitude","dispa_hope","dispa_desire",
             "dispa_pride","dispa_amusement","dispa_awe","dispa_interest")

for (dv in DV_list){
  cat("------DV is ", dv, "---------\n")
  print(F.MOD.REG(dv, "supp_neg", "B5PAGE",df_MIDUS_2wave))
  cat("\n ")
}

for (dv in DV_list){
  cat("------DV is ", dv, "---------\n")
  print(F.MOD.REG(dv, "supp_pos", "B5PAGE",df_MIDUS_2wave))
  cat("\n ")
}
#sig int for pana_pa_general, pana_pa_t1, pana_na_t2, dispa_all, trait_anx_trait, 

DV_list = c( "pana_pa_general", "pana_pa_t1","pana_pa_t2",
             "pana_na_general","pana_na_t1","pana_na_t2",
             "dispa_all",
             "trait_anx","state_anx_t1","state_anx_t2",
             "iri_all","iri_ec","iri_fantasy","iri_pd","iri_pt",
             "dispa_contentment", "dispa_joy",
             "dispa_love","dispa_compassion",
             "dispa_gratitude","dispa_hope","dispa_desire",
             "dispa_pride","dispa_amusement","dispa_awe","dispa_interest")
for (dv in DV_list){
  cat("------DV is ", dv, "---------\n")
  print(F.MOD.REG(dv, "supp_neg", "RA5PAGE",df_MIDUS_refresher))
  cat("\n ")
}

for (dv in DV_list){
  cat("------DV is ", dv, "---------\n")
  print(F.MOD.REG(dv, "supp_pos", "RA5PAGE",df_MIDUS_refresher))
  cat("\n ")
}

#no sig int

###save data 
#2022.12.08
save.image("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Workspace.RData")


# 2023-04-17 Affective Science Revision ####
## Including an Ameircan sample (EMWA) ----

df_emwa = haven::read_spss("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/EMWA data/EMWA_20230417.sav")

df_emwa_subset = 
  df_emwa %>% 
  select(id, age, AgeCoded_DWS, ethn_coded, 
         erq_1:erq_10, ERQ_S, ERQ_R, 
         swls_1:swls_5,SWLS_mean, 
         ces_d_1:ces_d_10, r_ces_d_5, r_ces_d_8,depression,
         bai_1:bai_21) %>% 
  mutate(anxiety = rowMeans(across(bai_1:bai_21)), 
         supp_pos = erq_4, supp_neg = erq_9, 
         supp_gen = (erq_2 + erq_6)/2)

## Sample description 
(df_emwa_subset$age) %>% na.omit %>% range
(df_emwa_subset$age) %>% na.omit %>% hist

df_emwa_subset %>% 
  group_by(AgeCoded_DWS) %>% 
  summarise(Mean_age = mean(age, na.rm = T), 
            SD_age = sd(age, na.rm = T),
            cases = sum(!is.na(age)))

## Suppression mean-level comp ----

df_emwa_subset %>% 
  select(id, ERQ_S, supp_gen, supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(ERQ_S, supp_gen, supp_neg, supp_pos), names_to = "valence") %>% 
  group_by(valence) %>% 
  summarise(Mean = mean(value, na.rm = T), 
            SD = sd(value, na.rm = T),
            cases = sum(!is.na(value)))

df_emwa_subset %>% 
  select(id, ERQ_S, supp_gen, supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(ERQ_S, supp_gen, supp_neg, supp_pos), names_to = "valence") %>% 
  anova_test(dv = value, wid = id, within = valence, effect.size = "pes") 

df_emwa_subset %>% 
  select(id, ERQ_S, supp_gen, supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_neg, supp_pos), names_to = "valence") %>% 
  cohens_d(value ~ valence, paired = T)

df_emwa_subset %>% 
  select(id, ERQ_S, supp_gen, supp_neg, supp_pos) %>% 
  pivot_longer(cols = c(supp_neg, supp_pos), names_to = "valence") %>% 
  pairwise_t_test(value~valence, paired=TRUE, p.adjust.method = "holm", data = .) %>% data.frame() %>% mutate_if(is.numeric, round, digits = 3)

## Controlling for neurotisicm ---- 

df_thesis = 
  df_thesis %>% 
  mutate(across(tipi_Neuroticism, scale, scale = T, .names = "z_{col}"))

df_thesis %>% select(z_tipi_Neuroticism, z_pos_supp, z_neg_supp) %>% 
  cor_mat() %>% cor_mark_significant()


for (dv in DV_thesis){
  reg_formula = str_c(dv, "~z_pos_supp+z_neg_supp+z_tipi_Neuroticism")
  mod = summaryh(lm(reg_formula, df_thesis))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}

df_moral = df_moral %>% 
  mutate(across(bfiN, scale, scale = T, .names = "z_{col}")) %>% 
  mutate(across(DV_moral, scale, scale = T, .names = "z_{col}")) 

df_moral %>% select(z_bfiN, z_pos_supp, z_neg_supp) %>% 
  cor_mat() %>% cor_mark_significant()

for (dv in DV_moral){
  reg_formula = str_c(str_c("z_",dv), "~z_pos_supp+z_neg_supp+z_bfiN")
  mod = summaryh(lm(reg_formula, df_moral))
  cat("\n-----DV is:", dv, "--------\n")
  print(mod)
}

# 2023-06-01 EEQ -----
df_thesis %>% select(eeq_positive, eeq_negative) %>% rapply(., f = sd, na.rm = T) %>% round(2)
df_thesis %>% select(eeq_positive, eeq_negative) %>% rapply(., f = mean, na.rm = T) %>% round(2)
t.test(df_thesis$eeq_positive, df_thesis$eeq_negative, paired = T)
df_thesis %>% 
  select(id ,eeq_positive, eeq_negative) %>% 
  pivot_longer(cols = c(eeq_positive, eeq_negative)) %>% 
  cohens_d(value ~ name, paired = T)

cor.test(df_thesis$eeq_positive, df_thesis$eeq_negative)

df_thesis %>% 
  select(eeq_positive, eeq_negative, supp_pos, supp_neg) %>% 
  cor_mat() %>% cor_mark_significant()

out = beta_multiple_reg(DV_thesis, supp_pos_var = "z_eeq_positive", supp_neg_var = "z_eeq_negative", df_thesis) 
out %>% rename("Exprss_Pos" = `supp_pos`, "Express_Neg" = `supp_neg`)

# 2023-06-08 Longitundinal ERQ (https://link.springer.com/article/10.1007/s42761-023-00187-0?utm_source=toc&utm_medium=email&utm_campaign=toc_42761_4_2&utm_content=etoc_springer_20230608#Sec32) ---- 
## Data source: https://osf.io/ufy74/
## See the items number here: https://osf.io/tm386
df_cts_t1 = read.csv("/Users/yuchenwei/Desktop/Academy/NTU/Supp and WB/US_covid_trajectory/CTS_T1.csv") %>% as_tibble()

df_cts_t1 %>% select(str_c("EERQ", c(1,5,10,17,19,22))) %>% psych::alpha()
df_cts_t1 %>% select(str_c("EERQ", c(4,9,13,20))) %>% psych::alpha()

df_cts_t1 %>% select(str_c("EERQ", c(4,9,13,20))) %>% summarise(across(everything(), mean))

df_cts_t1 = 
  df_cts_t1 %>% 
  mutate(supp_pos = EERQ9, supp_neg = EERQ4, 
         CESD4_r = 3 - CESD4, CESD8_r = 3 - CESD8, CESD12_r = 3 - CESD12, CESD16_r = 3 - CESD16)

cesd_items = df_cts_t1 %>% select(contains("CESD")) %>% colnames()
cesd_items = cesd_items[c(c(1:3), c(5:7), c(9:11), c(13:15), c(17:24))] 
df_cts_t1 = 
  df_cts_t1 %>% mutate(cesd_t1 = rowMeans(across(all_of(cesd_items))))  

summaryh(lm(cesd_t1 ~ supp_pos+ supp_neg, df_cts_t1))


# 2023-06-22 Raw Data for OSF ------
df_temporal %>% 
  select(id, supp_general_t2, supp_neg_t2,supp_pos_t2 ,swls_t2, t1gender, t1age) %>% 
  filter_at(vars(-t1gender, -t1age), all_vars(!is.na(.))) %>% 
  mutate(id = row_number(), 
         t1gender = case_when(t1gender == 1 ~"M", t1gender == 0 ~ "F")) %>% 
  rename(`supp_general` = "supp_general_t2", `supp_neg` = "supp_neg_t2", `supp_pos` = "supp_pos_t2", 
         `swls` = "swls_t2", `gender` = "t1gender", `age` = "t1age") %>% 
  select(-id) %>% 
  write_csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Affective Science/Revision/Raw data/S1-DS1.csv")

df_moral %>% 
  select(ID, supp_general, supp_neg, supp_pos,
         "swls", "CESD", "PWB_total", "PWBrela","PWBauto", "PWBenvir","PWBgrow", "PWBmean","PWBaccept", age, gender) %>% 
  mutate(ID = row_number(), 
         gender = case_when(gender == 1 ~"M", gender == 0 ~ "F")) %>% 
  select(-ID) %>%
  write_csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Affective Science/Revision/Raw data/S1-DS2.csv")

temp = 
  df_dyad %>% 
  select("swls_a", "pom_a", supp_general_a, supp_neg_a, supp_pos_a, age, gender) 
colnames(temp) = temp %>% colnames() %>% str_remove("_a")
temp %>% 
  mutate(id = row_number(), 
         gender = case_when(gender == 1 ~"M", gender == 0 ~ "F")) %>% 
  select(id, everything()) %>% select(-id) %>%
  write_csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Affective Science/Revision/Raw data/S1-DS3.csv")
#S2 
#MIDUS 
temp = 
  df_MIDUS_combined %>%
  select(supp_general, supp_neg,supp_pos, all_of(DV_MIDUS), 
         -satis_rel, -satis_child, -satis_comp, -satis_comp2, -self_esteem_comp, 
         -friend_strain_comp, -fam_strain_comp, -state_anx_t2, Age, Sex)

colnames(temp) = temp %>% colnames() %>% str_remove("2$") %>% str_remove("_t1")

temp %>% 
  mutate(Sex = case_when(Sex == 1 ~"M", Sex == 2 ~ "F"), 
         id = row_number()) %>% 
  select(id, everything()) %>% select(-id) %>%
  write_csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Affective Science/Revision/Raw data/S2-MIDUS.csv")
#Common cold
df_commoncold %>%
  select(supp_general, supp_neg,supp_pos, all_of(DV_common_cold), AGE, Sex 
  ) %>% 
  mutate(Sex = case_when(Sex == 1 ~"M", Sex == 2 ~ "F"),
         id = row_number()) %>% 
  select(id, everything()) %>% select(-id) %>%
  write_csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Affective Science/Revision/Raw data/S2-CCP.csv")
  
#S3 
#TW 
df_thesis %>% 
  select(supp_neg,supp_pos,
         swls,cesd,
         matches("^pwb_"), age, gender1) %>% 
  mutate(gender1 = case_when(gender1 == 1 ~"M", gender1 == 0 ~ "F"),
         id = row_number()) %>% 
  select(id, everything()) %>% 
  rename(`gender` = "gender1") %>% select(-id) %>%
  write_csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Affective Science/Revision/Raw data/S3-TW.csv")
#US
DV_list = c("swls_comp", "depression_comp",
            "pwb_comp", "pwb_auto_comp","pwb_mastery_comp","pwb_growth_comp",
            "pwb_rel_comp","pwb_meaning_comp", "pwb_accept_comp")
df_us_new %>%  
  select("supp_neg_comp_4", "supp_pos_comp_4", "supp_neg_comp_2", "supp_pos_comp_2", all_of(DV_list), age, gender, exclude) %>% 
  mutate(gender = case_when(gender == 1 ~"M", gender == 2 ~ "F"),
         id = row_number()) %>% 
  select(id, everything()) %>% select(-id) %>%
  write_csv("/Users/yuchenwei/Desktop/Academy/NTU/Suppression and valence/Affective Science/Revision/Raw data/S3-US.csv")

# 2023-07-11 SES and beliefs? -----
summaryh(lm(z_pos_supp ~ z_posexp_att * z_ses, df_thesis))
summaryh(lm(z_neg_supp ~ z_negexp_att * z_ses, df_thesis))

df_thesis_cols
  

##### TEST #####
df_MIDUS_refresher_all %>% 
  transmute(
    MRID = MRID, 
    satis_comp = RA1SSATIS, 
    satis_overall = RA1SR1, satis_rel = RA1SM2, satis_child = RA1SL2, 
    satis_money = RA1SH1, satis_work = RA1SG1, satis_health = RA1SA1, 
    
    self_esteem_comp = RA1SESTEE, self_esteem1 = RA1SF4M, self_esteem2 = RA1SF4N, self_esteem3 = RA1SF4O,
    self_esteem4 = RA1SF4P, self_esteem5 = RA1SF4Q, self_esteem6 = RA1SF4R, self_esteem7 = RA1SF4S, 
    
    pwb_auto_comp1 = RA1SPWBA1,pwb_auto_comp2 = RA1SPWBA2, 
    pwb_auto1 = RA1SF1A, pwb_auto2 = RA1SF1G, pwb_auto3 = RA1SF1M, 
    pwb_auto4 = RA1SF1S, pwb_auto5 = RA1SF1Y, pwb_auto6 = RA1SF1EE, pwb_auto7 = RA1SF1KK, 
    
    pwb_mastery_comp1 = RA1SPWBE1, pwb_mastery_comp2 = RA1SPWBE2, 
    pwb_mastery1 = RA1SF1B, pwb_mastery2 = RA1SF1H, pwb_mastery3 = RA1SF1N, 
    pwb_mastery4 = RA1SF1T, pwb_mastery5 = RA1SF1Z, pwb_mastery6 = RA1SF1FF, pwb_mastery7 = RA1SF1LL, 
    
    
    pwb_growth_comp1 = RA1SPWBG1, pwb_growth_comp2 = RA1SPWBG2, 
    pwb_growth1 = RA1SF1C, pwb_growth2 = RA1SF1I, pwb_growth3 = RA1SF1O, 
    pwb_growth4 = RA1SF1U, pwb_growth5 = RA1SF1AA, pwb_growth6 = RA1SF1GG, pwb_growth7 = RA1SF1MM, 
    
    
    pwb_rel_comp1 = RA1SPWBR1, pwb_rel_comp2 = RA1SPWBR2, 
    pwb_rel1 = RA1SF1D, pwb_rel2 = RA1SF1J, pwb_rel3 = RA1SF1P, 
    pwb_rel4 = RA1SF1V, pwb_rel5 = RA1SF1BB, pwb_rel6 = RA1SF1HH, pwb_rel7 = RA1SF1NN, 
    
    
    pwb_purpose_comp1 = RA1SPWBU1, pwb_purpose_comp2 = RA1SPWBU2,
    pwb_purpose1 = RA1SF1E, pwb_purpose2 = RA1SF1K, pwb_purpose3 = RA1SF1Q, 
    pwb_purpose4 = RA1SF1W, pwb_purpose5 = RA1SF1CC, pwb_purpose6 = RA1SF1OO, pwb_purpose7 = RA1SF1QQ, 
    
    
    pwb_accept_comp1 = RA1SPWBS1, pwb_accept_comp2 = RA1SPWBS2,
    pwb_accept1 = RA1SF1F, pwb_accept2 = RA1SF1L, pwb_accept3 = RA1SF1R, 
    pwb_accept4 = RA1SF1X, pwb_accept5 = RA1SF1DD, pwb_accept6 = RA1SF1JJ, pwb_accept7 = RA1SF1PP, 
    
    
    social_int_comp = RA1SSWBSI, social_int1 = RA1SI16B, social_int2 = RA1SI16F, social_int3 = RA1SI16K,
    
    fam_support_comp = RA1SKINPO, fam_support1 = RA1SK4A, fam_support2 = RA1SK4B, fam_support3 = RA1SK4C, fam_support4 = RA1SK4D,
    fam_strain_comp = RA1SKINNE, fam_strain1 = RA1SK4E, fam_strain2 = RA1SK4F, fam_strain3 = RA1SK4G, fam_strain4 = RA1SK4H,
    
    friend_support_comp = RA1SFDSPO, friend_support1 = RA1SK8A, friend_support2 = RA1SK8B, friend_support3 = RA1SK8C, friend_support4 = RA1SK8D,
    friend_strain_comp = RA1SFDSNE, friend_strain1 = RA1SK8E, friend_strain2 = RA1SK8F, friend_strain3 = RA1SK8G, friend_strain4 = RA1SK8H, 
    
    scs_inter_comp = RA1SINTER, scs_inter1 = RA1SF4V, scs_inter2 = RA1SF4W, scs_inter3 = RA1SF4Y, 
    scs_inde_comp = RA1SINDEP, scs_inde1 = RA1SF4T, scs_inde2 = RA1SF4U, scs_inder3 = RA1SF4X, 
  ) %>% select(pwb_auto1) %>% head() %>% 
  mutate(across(everything(), function(x) str_extract(x, "[0-9]+") ))







