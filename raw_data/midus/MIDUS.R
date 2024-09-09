library(hausekeep)
library(tidyverse)

load("/Users/yuchenwei/Desktop/Academy/NTU/MIDUS/MIDUS 2 R/DS0001/28683-0001-Data.rda")

#Refresher data
load("/Users/yuchenwei/Desktop/Academy/NTU/MIDUS/Refresher R/DS0001/37094-0001-Data.rda")
summary(da28683.0001)
da28683.0001$B5SES04
da28683.0001$B5SES09
cor.test(da28683.0001$B5SES04, da28683.0001$B5SES09)

#Taken from: Midlife in the United States (MIDUS 2): Neuroscience Project, 2004-2009.
hist(da28683.0001$B5SES04, na.rm = T) #pos 
hist(da28683.0001$B5SES09, na.rm = T) #neg

mean(da28683.0001$B5SES04, na.rm = T)
mean(da28683.0001$B5SES09, na.rm = T)

da28683.0001$pos_supp = da28683.0001$B5SES04
da28683.0001$neg_supp = da28683.0001$B5SES09

#########Disposition pa########
#General PA 
summaryh(lm(B5SDPC~pos_supp+neg_supp,da28683.0001)) #sig (-) pos supp
#Joy
summaryh(lm(B5SDPJ~pos_supp+neg_supp,da28683.0001)) #sig (-) pos supp
#Love/Attachment
summaryh(lm(B5SDPL~pos_supp+neg_supp,da28683.0001)) #sig (-) pos supp
#Compassion
summaryh(lm(B5SDPO~pos_supp+neg_supp,da28683.0001)) #sig (-) pos supp
#gratitude
summaryh(lm(B5SDPG~pos_supp+neg_supp,da28683.0001)) #marginal sig (-) pos supp

######PANAS########
#general PA 
summaryh(lm(B5SPGP~pos_supp+neg_supp,da28683.0001)) #sig (-) pos supp
#general NA
summaryh(lm(B5SPGN~pos_supp+neg_supp,da28683.0001)) # neither is sig 
#now PA1
summaryh(lm(B5SP1P~pos_supp+neg_supp,da28683.0001)) #sig (-) pos supp
#now NA1
summaryh(lm(B5SP1N~pos_supp+neg_supp,da28683.0001)) #neither is sig 
#time2 PA
summaryh(lm(B5SP2P~pos_supp+neg_supp,da28683.0001)) #neither is sig 
#time2 NA
summaryh(lm(B5SP2N~pos_supp+neg_supp,da28683.0001)) #sig (+) pos supp
###change 
#PA
summaryh(lm(I(B5SP2P-B5SP1P)~pos_supp+neg_supp,da28683.0001)) #sig (+) pos supp
summaryh(lm(B5SP2P~pos_supp+neg_supp+B5SP1P,da28683.0001)) #sig (+) pos supp
  #residule change does not hold 
#NA
summaryh(lm(I(B5SP2N-B5SP1N)~pos_supp+neg_supp,da28683.0001)) #no effect 
summaryh(lm(B5SP2N~pos_supp+neg_supp+B5SP1N,da28683.0001)) #sig (+) pos supp

#Trait ANX
summaryh(lm(B5SST~pos_supp+neg_supp,da28683.0001)) #marginal sig (+) pos supp
#time 1 anx
summaryh(lm(B5SS1~pos_supp+neg_supp,da28683.0001)) #sig (+) pos supp
#time 2 anx 
summaryh(lm(B5SS2~pos_supp+neg_supp,da28683.0001)) #marginal sig (+) pos supp
#change
summaryh(lm(I(B5SS2-B5SS1)~pos_supp+neg_supp,da28683.0001)) #sig (+) pos supp
summaryh(lm(B5SS2~pos_supp+neg_supp+B5SS1,da28683.0001)) #no eff





#refresher
mean(da37094.0001$RA5SES04, na.rm = T)
hist(da37094.0001$RA5SES04, na.rm = T)

mean(da37094.0001$RA5SES09, na.rm = T)
hist(da37094.0001$RA5SES09, na.rm = T)

cor.test(da37094.0001$RA5SES04,da37094.0001$RA5SES09) 

da37094.0001$pos_supp = da37094.0001$RA5SES04
da37094.0001$neg_supp = da37094.0001$RA5SES09

#Trait affect
summaryh(lm(RA5SPGP~pos_supp+neg_supp,da37094.0001)) #sig (-) pos supp
summaryh(lm(RA5SPGN~pos_supp+neg_supp,da37094.0001)) # sig (+) pos supp

#STATE Affect
#time1 
#PA
summaryh(lm(RA5SP1P~pos_supp+neg_supp,da37094.0001))
#NA
summaryh(lm(RA5SP1N~pos_supp+neg_supp,da37094.0001)) 
#Time 2 controlled for t1 
summaryh(lm(I(RA5SP2P-RA5SP1P)~pos_supp*neg_supp,da37094.0001))
summaryh(lm(I(RA5SP2N-RA5SP1N)~pos_supp*neg_supp,da37094.0001))

#Trait Anx
summaryh(lm(RA5SST~pos_supp+neg_supp,da37094.0001)) #sig (-) pos supp
#State Anx T1
summaryh(lm(RA5SS1~pos_supp+neg_supp,da37094.0001)) #sig (-) pos supp
#temporal
summaryh(lm(I(RA5SS2 - RA5SS1)~pos_supp+neg_supp,da37094.0001)) #sig (+) neg supp

#Disposition Positive Emotion  
summaryh(lm(RA5SDPL~pos_supp+neg_supp,da37094.0001)) #love: sig (-) pos supp
summaryh(lm(RA5SDPO~pos_supp+neg_supp,da37094.0001)) #compassion: sig (-) pos supp
summaryh(lm(RA5SDPG~pos_supp+neg_supp,da37094.0001)) #gratitude: sig (-) pos supp

# Calculate Alphas

MIDUS_R = da37094.0001

## suppression 
MIDUS_R %>% select(RA5SES02, RA5SES04, RA5SES06, RA5SES09) %>% psych::alpha()

## PANA 
### General 
MIDUS_R %>% select(contains("RA5SPGP")) %>% select(-1) %>% psych::alpha() #PA
MIDUS_R %>% select(contains("RA5SPGN")) %>% select(-1) %>% psych::alpha() #NA 

### Now (T1)
MIDUS_R %>% select(contains("RA5SP1P")) %>% select(-1) %>% psych::alpha() #PA
MIDUS_R %>% select(contains("RA5SP1N")) %>% select(-1) %>% psych::alpha() #PA

## Dispositional PA  
MIDUS_R %>% select(contains("RA5SDPC")) %>% select(-1) %>% psych::alpha() #Contentment 
MIDUS_R %>% select(contains("RA5SDPA")) %>% select(-1) %>% psych::alpha() #Amusement
MIDUS_R %>% select(contains("RA5SDPJ")) %>% select(-1) %>% psych::alpha() #Joy 
MIDUS_R %>% select(contains("RA5SDPH")) %>% select(-1) %>% psych::alpha() #Hope 
MIDUS_R %>% select(contains("RA5SDPL")) %>% select(-1) %>% psych::alpha() #Love
MIDUS_R %>% select(contains("RA5SDPD")) %>% select(-1) %>% psych::alpha() #Desire 
MIDUS_R %>% select(contains("RA5SDPO")) %>% select(-1) %>% psych::alpha() #Compassion 
MIDUS_R %>% select(contains("RA5SDPP")) %>% select(-1) %>% psych::alpha() #Pride 
MIDUS_R %>% select(contains("RA5SDPG")) %>% select(-1) %>% psych::alpha() #Gratitude 
MIDUS_R %>% select(contains("RA5SDPW")) %>% select(-1) %>% psych::alpha() #Awe
MIDUS_R %>% select(contains("RA5SDPI")) %>% select(-1) %>% psych::alpha() #Interest 

#Anxiety 
## Trait
MIDUS_R %>% select(contains("RA5SST")) %>% 
  select(-1) %>% 
  psych::alpha(., check.keys = T) 
## State (T1)
MIDUS_R %>% select(contains("RA5SS1")) %>% 
  select(-1) %>% 
  psych::alpha(., keys = str_c("RA5SS1", c("01", "02", "05", "08", 10, 11, 15, 16, 18, 20))) 


#1, 2, 5, 8, 10, 11, 15, 16, 18 and 20 


