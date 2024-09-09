# Load libraries ------
library(tidyverse)

# Load data ------
load("./raw_data/midus/MIDUS 2 R/DS0001/28683-0001-Data.rda")
df_MIDUS_2wave = da28683.0001 #Midlife in the United States (MIDUS 2): Neuroscience Project, 2004-2009.
# load("./raw_data/midus/midus-2-r-all/DS0001/04652-0001-Data.rda") #MIDUS2: Project 1: 
# df_MIDUS_2wave_all = da04652.0001
# load("./raw_data/midus/Refresher R/DS0001/37094-0001-Data.rda")
# df_MIDUS_refresher = da37094.0001 #MIDUS refresher: Neuroscience Project, 2012-2016
# load("./raw_data/midus/MIDUS-refresher-1-R/DS0001/36532-0001-Data.rda")
# df_MIDUS_refresher_all = da36532.0001 
load("./raw_data/midus/midus-3-r/DS0001/38862-0001-Data.rda")
df_MIDUS_3wave = da38862.0001 #MIDUS 3 Neuroscience Project, 2017-22

# Clean data ------
## MIDUS 2 and refresher ----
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
    
    mutate(dispa_all = rowMeans(select(., starts_with("dispa_")), na.rm = T))

df_MIDUS_3wave = 
  df_MIDUS_3wave %>% 
  mutate(
    #ERQ
    supp_original = C5SES,
    supp_pos = C5SES04, supp_neg = C5SES09, 
    supp_general = rowMeans(select(., C5SES02, C5SES06)),
    #dispositional PA scale
    dispa_contentment = C5SDPC,dispa_joy = C5SDPJ, dispa_love = C5SDPL, dispa_compassion = C5SDPO, dispa_gratitude = C5SDPG,
    dispa_hope = C5SDPH, dispa_desire = C5SDPD, dispa_pride = C5SDPP, dispa_amusement = C5SDPA,
    dispa_awe = C5SDPW, dispa_interest = C5SDPI,
    dispa_all = C5SDPT, 
    
    #PANAS
    pana_pa_general = C5SPGP,pana_na_general = C5SPGN, #general form
    pana_pa_t1 = C5SP1P,pana_na_t1 = C5SP1N, #"now" form @t1
    pana_pa_t2 = C5SP2P,pana_na_t2 = C5SP2N, #"now" form @t2
    
    #trait anxiety
    trait_anx = C5SST, #trait form
    state_anx_t1 = C5SS1, #"now" form @t1
    state_anx_t2 = C5SS2)   #"now" form @t2
  
# TODO: Merge MIDUS 2 and refresher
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


# Archive -----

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

