##Application study: BMI treatment regimes and cardiovascular benefits over the course of heart disease
##Author: Ming Ding

library(gmodels)
##install.packages('dplyr')
library(dplyr)


setwd("./")

library(dplyr)
library(survival)

##read in data_for_use

CVD<- read.csv(file = './**.csv',header = T)

CVD_part <- CVD %>% 
    dplyr::select(ID_C, INCHF17, DEAD17, INC17, C7_FUTIMEHF, FUTIMED, FUINC17) 

htn1<- read.csv(file = './**.csv',header = T)

htn1 <- htn1 %>% 
  
  mutate (
    hyplipid1 = case_when (
      LDL02>=160 | TRGSIU01>=2.0 ~ 1,
      is.na(LDL02)==T &  is.na(TRGSIU01)==T  ~ NA,
      TRUE~0),
    
trig01= TRGSIU01,

    diab1=case_when (
      DIABTS02==1 ~ 1,
      DIABTS02==0 ~ 0,
      DIABTS02==T ~ NA,  
    ),

statin1=case_when (
      STATINCODE01 ==1 ~ 1,
      STATINCODE01 ==0 ~ 0,
      STATINCODE01 ==NA ~ NA , 
    ),

    fam_chd = case_when (
      MOMHISTORYCHD ==1 | DADHISTORYCHD ==1 ~ 1,
      TRUE~0),

    obesity_v1 = case_when (
      BMI01 >0 & BMI01 <25 ~ 0,
      BMI01 >=25 & BMI01 <30 ~ 1,
      BMI01>=30 ~ 2)

  )

htn1_part <- htn1 %>% 
  dplyr::select(ID_C, HYPERT05,GENDER,RACEGRP,V1AGE01, CIGT01, hyplipid1, diab1, statin1, trig01,
CURSMK01,FORSMK01,EVRSMK01, ELEVEL02, fam_chd, obesity_v1)

htn1_part=rename(htn1_part, c("age_base" = "V1AGE01"))
htn1_part=rename(htn1_part, c("edu" = "ELEVEL02"))

htn1_part <- htn1_part %>% 
  mutate (
    HYPERT15=case_when (
      HYPERT05==1 | hyplipid1==1 | diab1==1 ~ 1,
      is.na(HYPERT05)==T & is.na(hyplipid1)==T & is.na(diab1)==T ~ NA,
      TRUE ~ 0
    ),
smk1=case_when (
      EVRSMK01==0 ~ 0,
      FORSMK01==1~ 1,
      CURSMK01==1~ 2
    )
  )

table(htn1_part$HYPERT15)
table(htn1_part$smk1)

##htn2

htn2<- read.csv(file = './**.csv',header = T)

htn2 <- htn2 %>% 
  
  mutate (
    hyplipid2 = case_when (
      LDLSIU22>=4.1 | TRGSIU21>=2.0 ~ 1,
      is.na(LDLSIU22)==T &  is.na(TRGSIU21)==T  ~ NA,
      TRUE~0),
    
trig02= TRGSIU21,

    diab2=case_when (
      DIABTS22==1 ~ 1,
      DIABTS22==0 ~ 0,
      DIABTS22==T ~ NA,  
    ),

statin2=case_when (
      STATINCODE21 ==1 ~ 1,
      STATINCODE21 ==0 ~ 0,
      STATINCODE21 ==NA ~ NA , 
    ),

smk2=case_when (
      EVRSMK21==0 ~ 0,
      FORSMK21==1~ 1,
      CURSMK21==1~ 2
    ),

    obesity_v2 = case_when (
      BMI21 >0 & BMI21 <25 ~ 0,
      BMI21 >=25 & BMI21 <30 ~ 1,
      BMI21>=30 ~ 2)

  )

table(htn2$smk2)

table(htn2$hyplipid2)
table(htn2$diab2)
summary(htn2$STATINCODE21)

##hypertension

prop.table(table(htn2$HYPERT25,exclude=NULL))  ##Incident HF (from discharge codes)

htn2=rename(htn2, c("HYPERT25_psedo" = "HYPERT25"))

htn2_part <- htn2 %>% 
  dplyr::select(ID_C, V2DAYS, HYPERT25_psedo, smk2, hyplipid2, diab2, statin2, obesity_v2, trig02)


htn2_part <- htn2_part %>% 
  mutate (
    HYPERT25=case_when (
      HYPERT25_psedo==1 | hyplipid2==1 | diab2==1 ~ 1,
      is.na(HYPERT25_psedo)==T & is.na(hyplipid2)==T & is.na(diab2)==T ~ NA,
      TRUE ~ 0
    )
  )

table(htn2_part$HYPERT25)

##htn3

htn3<- read.csv(file = './**.csv',header = T)


htn3 <- htn3 %>% 
  
  mutate (
    hyplipid3 = case_when (
      LDLSIU32>=4.1 | TRGSIU31>=2.0 ~ 1,
      is.na(LDLSIU32)==T &  is.na(TRGSIU31)==T  ~ NA,
      TRUE~0),
    
trig03= TRGSIU31,

    diab3=case_when (
      DIABTS33==1 ~ 1,
      DIABTS33==0 ~ 0,
      DIABTS33==T ~ NA,  
    ),

statin3=case_when (
      STATINCODE31 ==1 ~ 1,
      STATINCODE31 ==0 ~ 0,
      STATINCODE31 ==NA ~ NA , 
    ),

smk3=case_when (
      EVRSMK31==0 ~ 0,
      FORSMK31==1~ 1,
      CURSMK31==1~ 2
    ),
    obesity_v3 = case_when (
      BMI32 >0 & BMI32 <25 ~ 0,
      BMI32 >=25 & BMI32 <30 ~ 1,
      BMI32>=30 ~ 2)
  )

table(htn3$smk3)
table(htn3$hyplipid3)
table(htn3$diab3)

##hypertension

prop.table(table(htn3$HYPERT35,exclude=NULL))  ##Incident HF (from discharge codes)

htn3=rename(htn3, c("HYPERT35_psedo" = "HYPERT35"))

htn3_part <- htn3 %>% 
  dplyr::select(ID_C, V3DAYS, HYPERT35_psedo, smk3, hyplipid3, diab3, statin3, obesity_v3, trig03)


htn3_part <- htn3_part %>% 
  mutate (
    HYPERT35=case_when (
      HYPERT35_psedo==1 | hyplipid3==1 | diab3==1 ~ 1,
      is.na(HYPERT35_psedo)==T & is.na(hyplipid3)==T & is.na(diab3)==T ~ NA,
      TRUE ~ 0
    )
  )

table(htn3_part$HYPERT35)

##htn4

htn4<- read.csv(file = './**.csv',header = T)


htn4 <- htn4 %>% 
  
  mutate (
    
    hyplipid4 = case_when (
      LDLSIU41>=4.1 | TRGSIU41>=2.0 ~ 1,
      is.na(LDLSIU41)==T &  is.na(TRGSIU41)==T  ~ NA,
      TRUE~0),
    
trig04= TRGSIU41,

    diab4=case_when (
      DIABTS41==1 ~ 1,
      DIABTS41==0 ~ 0,
      DIABTS41==T ~ NA,  
    ),

statin4=case_when (
      STATINCODE41 ==1 ~ 1,
      STATINCODE41 ==0 ~ 0,
      STATINCODE41 ==NA ~ NA , 
    ),
smk4=case_when (
      EVRSMK41==0 ~ 0,
      FORSMK41==1~ 1,
      CURSMK41==1~ 2
    ),
    obesity_v4 = case_when (
      BMI41 >0 & BMI41 <25 ~ 0,
      BMI41 >=25 & BMI41 <30 ~ 1,
      BMI41>=30 ~ 2)
  )


##hypertension

prop.table(table(htn4$HYPERT45,exclude=NULL))  ##Incident HF (from discharge codes)

htn4=rename(htn4, c("HYPERT45_psedo" = "HYPERT45"))

htn4_part <- htn4 %>% 
  dplyr::select(ID_C, V4DAYS, HYPERT45_psedo, smk4, hyplipid4, diab4, statin4, obesity_v4, trig04)


htn4_part <- htn4_part %>% 
  mutate (
    HYPERT45=case_when (
      HYPERT45_psedo==1 | hyplipid4==1 | diab4==1 ~ 1,
      is.na(HYPERT45_psedo)==T & is.na(hyplipid4)==T & is.na(diab4)==T ~ NA,
      TRUE ~ 0
    )
  )

table(htn4_part$HYPERT45)

##htn5

htn5<- read.csv(file = './***.csv',header = T)
colnames(htn5)


htn5 <- htn5 %>% 
  
  mutate (
    hyplipid5 = case_when (
      LDLSIU51>=4.1 | TRGSIU51>=2.0 ~ 1,
      is.na(LDLSIU51)==T &  is.na(TRGSIU51)==T  ~ NA,
      TRUE~0),
    
trig05= TRGSIU51,

    diab5=case_when (
      DIABTS53==1 ~ 1,
      DIABTS53==0 ~ 0,
      DIABTS53==T ~ NA,  
    ),

statin5=case_when (
      STATINCODE51 ==1 ~ 1,
      STATINCODE51 ==0 ~ 0,
      TRUE ~ NA , 
    ),

smk5=case_when (
      EVRSMK52==0 ~ 0,
      FORSMK52==1~ 1,
      CURSMK52==1~ 2
    ),
    obesity_v5 = case_when (
      BMI51 >0 & BMI51 <25 ~ 0,
      BMI51 >=25 & BMI51 <30 ~ 1,
      BMI51>=30 ~ 2)
  )

table(htn5$smk5)
table(htn5$hyplipid5)
table(htn5$diab5)
summary(htn5$statin5)

##hypertension
prop.table(table(htn5$HYPERT55,exclude=NULL))  ##Incident HF (from discharge codes)

htn5=rename(htn5, c("HYPERT55_psedo" = "HYPERT55"))

htn5_part <- htn5 %>% 
  dplyr::select(ID_C, V5DATE51_DAYS, HYPERT55_psedo, smk5, hyplipid5, diab5, statin5, obesity_v5, trig05)

htn5_part <- htn5_part %>% 
  mutate (
    HYPERT55=case_when (
      HYPERT55_psedo==1 | hyplipid5==1 | diab5==1 ~ 1,
      is.na(HYPERT55_psedo)==T & is.na(hyplipid5)==T & is.na(diab5)==T ~ NA,
      TRUE ~ 0
    )
  )

table(htn5_part$HYPERT55)

##htn6

htn6<- read.csv(file = './**8.csv',header = T)

htn6 <- htn6 %>% 
  
  mutate (
    
    hyplipid6 = case_when (
      LDLSIU61>=4.1 | TRGSIU61>=2.0 ~ 1,
      is.na(LDLSIU61)==T &  is.na(TRGSIU61)==T  ~ NA,
      TRUE~0),
    
trig06= TRGSIU61,

    diab6=case_when (
      DIABTS63==1 ~ 1,
      DIABTS63==0 ~ 0,
      DIABTS63==T ~ NA,  
    ),

statin6=case_when (
      STATINCODE61 ==1 ~ 1,
      STATINCODE61 ==0 ~ 0,
      TRUE ~ NA , 
    ),

smk6=case_when (
      EVRSMK62==0 ~ 0,
      FORSMK62==1~ 1,
      CURSMK62==1~ 2
    ),
    obesity_v6 = case_when (
      BMI61 >0 & BMI61 <25 ~ 0,
      BMI61 >=25 & BMI61 <30 ~ 1,
      BMI61>=30 ~ 2)
  )
 
table(htn6$smk6)
table(htn6$hyplipid6)
table(htn6$diab6)
summary(htn6$statin6)

##hypertension

table(htn6$CIGT62)

prop.table(table(htn6$HYPERT65,exclude=NULL))  

htn6=rename(htn6, c("HYPERT65_psedo" = "HYPERT65"))

htn6_part <- htn6 %>% 
  dplyr::select(ID_C, V6DATE61_DAYS, HYPERT65_psedo, smk6, hyplipid6, diab6, statin6, obesity_v6, trig06)


htn6_part <- htn6_part %>% 
  mutate (
    HYPERT65=case_when (
      HYPERT65_psedo==1 | hyplipid6==1 | diab6==1 ~ 1,
      is.na(HYPERT65_psedo)==T & is.na(hyplipid6)==T & is.na(diab6)==T ~ NA,
      TRUE ~ 0
    )
  )

table(htn6_part$HYPERT65)

###check duplicates

nrow(CVD_part)
nrow(htn1_part)
nrow(htn2_part)
nrow(htn3_part)
nrow(htn4_part)
nrow(htn5_part)
nrow(htn6_part)

CVD_part=CVD_part[!duplicated(CVD_part[c("ID_C")]),]
htn1_part=htn1_part[!duplicated(htn1_part[c("ID_C")]),]
htn2_part=htn2_part[!duplicated(htn2_part[c("ID_C")]),]
htn3_part=htn3_part[!duplicated(htn3_part[c("ID_C")]),]
htn4_part=htn4_part[!duplicated(htn4_part[c("ID_C")]),]
htn5_part=htn5_part[!duplicated(htn5_part[c("ID_C")]),]
htn6_part=htn6_part[!duplicated(htn6_part[c("ID_C")]),]

nrow(CVD_part)
nrow(htn1_part)
nrow(htn2_part)
nrow(htn3_part)
nrow(htn4_part)
nrow(htn5_part)
nrow(htn6_part)

##merge data 

CVD_part=CVD_part[order(CVD_part$ID_C),]
htn1_part=htn1_part[order(htn1_part$ID_C),]
htn2_part=htn2_part[order(htn2_part$ID_C),]
htn3_part=htn3_part[order(htn3_part$ID_C),]
htn4_part=htn4_part[order(htn4_part$ID_C),]
htn5_part=htn5_part[order(htn5_part$ID_C),]
htn6_part=htn6_part[order(htn6_part$ID_C),]

df_list <- list(CVD_part, htn1_part, htn2_part, htn3_part, htn4_part, htn5_part, htn6_part)      

##install.packages("tidyverse")
library(tidyverse)

merged_data_all=df_list %>% reduce(full_join, by='ID_C')

merged_data_all=rename(merged_data_all, c("CHDA" = "INC17"))
merged_data_all=rename(merged_data_all, c("CHF" = "INCHF17"))
merged_data_all=rename(merged_data_all, c("DTH" = "DEAD17"))
merged_data_all=rename(merged_data_all, c("CHDATT" = "FUINC17"))
merged_data_all=rename(merged_data_all, c("CHFTT" = "C7_FUTIMEHF"))
merged_data_all=rename(merged_data_all, c("DTHTT" = "FUTIMED"))
merged_data_all=rename(merged_data_all, c("gender" = "GENDER"))
merged_data_all=rename(merged_data_all, c("race" = "RACEGRP"))

##define HTN, once have it, always have it 

merged_data_all$HYPERT25[merged_data_all$HYPERT15==1] <- 1  
merged_data_all$HYPERT35[merged_data_all$HYPERT15==1] <- 1  
merged_data_all$HYPERT45[merged_data_all$HYPERT15==1] <- 1  
merged_data_all$HYPERT55[merged_data_all$HYPERT15==1] <- 1  
merged_data_all$HYPERT65[merged_data_all$HYPERT15==1] <- 1  

merged_data_all$HYPERT35[merged_data_all$HYPERT25==1] <- 1  
merged_data_all$HYPERT45[merged_data_all$HYPERT25==1] <- 1  
merged_data_all$HYPERT55[merged_data_all$HYPERT25==1] <- 1  
merged_data_all$HYPERT65[merged_data_all$HYPERT25==1] <- 1  

merged_data_all$HYPERT45[merged_data_all$HYPERT35==1] <- 1  
merged_data_all$HYPERT55[merged_data_all$HYPERT35==1] <- 1  
merged_data_all$HYPERT65[merged_data_all$HYPERT35==1] <- 1  

merged_data_all$HYPERT55[merged_data_all$HYPERT45==1] <- 1  
merged_data_all$HYPERT65[merged_data_all$HYPERT45==1] <- 1  

merged_data_all$HYPERT65[merged_data_all$HYPERT55==1] <- 1  

summary(merged_data_all$HYPERT15)
summary(merged_data_all$HYPERT25)
summary(merged_data_all$HYPERT35)
summary(merged_data_all$HYPERT45)
summary(merged_data_all$HYPERT55)
summary(merged_data_all$HYPERT65)



nrow(htn1_part)
nrow(htn2_part)
nrow(htn3_part)
nrow(htn4_part)
nrow(htn5_part)
nrow(htn6_part)

merged_data_all$HTN <- 0 
merged_data_all$HTN[merged_data_all$HYPERT15==1 | merged_data_all$HYPERT25==1 | merged_data_all$HYPERT35==1 | merged_data_all$HYPERT45==1 | 
merged_data_all$HYPERT55==1 | merged_data_all$HYPERT65==1] <- 1  

merged_data_all$HTN_wob <- 0 
merged_data_all$HTN_wob[(merged_data_all$HYPERT15==0 | is.na(merged_data_all$HYPERT15)==T) & (merged_data_all$HYPERT25==1 | merged_data_all$HYPERT35==1 | 
merged_data_all$HYPERT45==1 | merged_data_all$HYPERT55==1 | merged_data_all$HYPERT65==1)] <- 1  

merged_data_all$HTN_b <- 0 
merged_data_all$HTN_b[merged_data_all$HYPERT15==1] <- 1  

table(merged_data_all$HYPERT15)

##using  cycle start to assign HTN date

for (i in 1:nrow(merged_data_all)) {
  
  ##cycle 1 htn=1
  if (is.na(merged_data_all$HYPERT15[i])==F & merged_data_all$HYPERT15[i]==1) {
    
    ##cycle 2 htn=1
    merged_data_all$HTNTT[i]=0} else if ( (merged_data_all$HYPERT15[i]==0 | is.na(merged_data_all$HYPERT15[i])==T) 
                                   & (is.na(merged_data_all$HYPERT25[i])==F & (merged_data_all$HYPERT25[i])==1)) {
      
      ##cycle 3 htn=1
      merged_data_all$HTNTT[i]=0} else if ((merged_data_all$HYPERT15[i]==0 | is.na(merged_data_all$HYPERT15[i])==T) & 
                                    (merged_data_all$HYPERT25[i]==0 | is.na(merged_data_all$HYPERT25[i])==T) & 
                                    (is.na(merged_data_all$HYPERT35[i])==F & (merged_data_all$HYPERT35[i])==1)){
        
       if (is.na(merged_data_all$V2DAYS[i])==F) {merged_data_all$HTNTT[i]=merged_data_all$V2DAYS[i]}   ##assign date to cycle start date
        else {merged_data_all$HTNTT[i]=merged_data_all$V3DAYS[i]}  ##if missing, assign to cycle end date

                ##cycle 4 htn=1
           } else if ((merged_data_all$HYPERT15[i]==0 | is.na(merged_data_all$HYPERT15[i])==T) & 
                      (merged_data_all$HYPERT25[i]==0 | is.na(merged_data_all$HYPERT25[i])==T) & 
                      (merged_data_all$HYPERT35[i]==0 | is.na(merged_data_all$HYPERT35[i])==T) & 
                      (is.na(merged_data_all$HYPERT45[i])==F & (merged_data_all$HYPERT45[i])==1)){
          
             if (is.na(merged_data_all$V3DAYS[i])==F)  { merged_data_all$HTNTT[i]=merged_data_all$V3DAYS[i] }
             else  { merged_data_all$HTNTT[i]=merged_data_all$V4DAYS[i] }
          
             ##cycle 5 htn=1
          } else if ((merged_data_all$HYPERT15[i]==0 | is.na(merged_data_all$HYPERT15[i])==T) & 
                     (merged_data_all$HYPERT25[i]==0 | is.na(merged_data_all$HYPERT25[i])==T) & 
                     (merged_data_all$HYPERT35[i]==0 | is.na(merged_data_all$HYPERT35[i])==T) & 
                     (merged_data_all$HYPERT45[i]==0 | is.na(merged_data_all$HYPERT45[i])==T) & 
                     (is.na(merged_data_all$HYPERT55[i])==F & (merged_data_all$HYPERT55[i])==1)){
            
            if (is.na(merged_data_all$V4DAYS[i])==F)  {   merged_data_all$HTNTT[i]=merged_data_all$V4DAYS[i] }
            else {merged_data_all$HTNTT[i]=merged_data_all$V5DATE51_DAYS[i] }
            
            ##cycle 6 htn=1
            } else if ((merged_data_all$HYPERT15[i]==0 | is.na(merged_data_all$HYPERT15[i])==T) & 
                       (merged_data_all$HYPERT25[i]==0 | is.na(merged_data_all$HYPERT25[i])==T) & 
                       (merged_data_all$HYPERT35[i]==0 | is.na(merged_data_all$HYPERT35[i])==T) & 
                       (merged_data_all$HYPERT45[i]==0 | is.na(merged_data_all$HYPERT45[i])==T) & 
                       (merged_data_all$HYPERT55[i]==0 | is.na(merged_data_all$HYPERT55[i])==T)  & 
                       (is.na(merged_data_all$HYPERT65[i])==F & (merged_data_all$HYPERT65[i])==1)){
              
              if (is.na(merged_data_all$V5DATE51_DAYS[i])==F)  {  merged_data_all$HTNTT[i]=merged_data_all$V5DATE51_DAYS[i]}
              else {  merged_data_all$HTNTT[i]=merged_data_all$V6DATE61_DAYS[i]}
            }     
  
  else {merged_data_all$HTNTT[i]=NA   
  }
  
}




for (i in 1:nrow(merged_data_all)) {
  if (is.na(merged_data_all$HTNTT[i])==T & sum(merged_data_all$V2DAYS[i], merged_data_all$V3DAYS[i], merged_data_all$V4DAYS[i], 
                                        merged_data_all$V5DATE51_DAYS[i], merged_data_all$V6DATE61_DAYS[i],na.rm=T)>0) {
merged_data_all$HTNTT[i]=
  max(merged_data_all$V2DAYS[i], merged_data_all$V3DAYS[i], merged_data_all$V4DAYS[i], 
      merged_data_all$V5DATE51_DAYS[i], merged_data_all$V6DATE61_DAYS[i],na.rm=T)
  }
  else if (is.na(merged_data_all$HTNTT[i])==T & sum(merged_data_all$V2DAYS[i], merged_data_all$V3DAYS[i], merged_data_all$V4DAYS[i], 
                                                   merged_data_all$V5DATE51_DAYS[i], merged_data_all$V6DATE61_DAYS[i],na.rm=T)<=0) {
    merged_data_all$HTNTT[i]=NA
  }
}


##check missing of incidence rate

prop.table(table(merged_data_all$HTN,exclude=NULL))  
prop.table(table(merged_data_all$CHDA,exclude=NULL))  
prop.table(table(merged_data_all$CHF,exclude=NULL))   
prop.table(table(merged_data_all$DTH,exclude=NULL))   

##given the missing rate is low, assign missing values 

merged_data_all$CHDA[is.na(merged_data_all$CHDA)==T] <- 0
merged_data_all$CHF[is.na(merged_data_all$CHF)==T] <- 0
merged_data_all$DTH[is.na(merged_data_all$DTH)==T] <- 0

##check if there is missing of time 

summary(merged_data_all[which(merged_data_all$CHDA==1),]$CHDATT)  

summary(merged_data_all[which(merged_data_all$CHF==1),]$CHFTT)  

summary(merged_data_all[which(merged_data_all$HTN==1),]$HTNTT)   

summary(merged_data_all[which(merged_data_all$HTN_b==1),]$HTNTT)   

summary(merged_data_all[which(merged_data_all$HTN_wob==1),]$HTNTT)   


nrow (merged_data_all)
table (merged_data_all$HTN)
table (merged_data_all$HTN_wob)
table (merged_data_all$HTN_b)
table (merged_data_all$CHDA)
table (merged_data_all$CHF)
table (merged_data_all$DTH)


merged_data_all <- merged_data_all %>% 
  mutate (
    htn_chd=case_when(
      HTN==1 & CHDA==1 & (HTNTT-CHDATT==0) ~ 0,    
      HTN==1 & CHDA==1 & (HTNTT-CHDATT<0) ~ -1,
      HTN==1 & CHDA==1 & (HTNTT-CHDATT>0) ~ 1
),
    htn_chf=case_when(
      HTN==1 & CHF==1 & (HTNTT-CHFTT)==0 ~ 0,
      HTN==1 & CHF==1 & (HTNTT-CHFTT)<0 ~ -1,
      HTN==1 & CHF==1 & (HTNTT-CHFTT)>0 ~ 1
    ),
    htn_death=case_when(
      HTN==1 & DTH==1 & (HTNTT-DTHTT)==0 ~ 0,
      HTN==1 & DTH==1 & (HTNTT-DTHTT)<0 ~ -1,
      HTN==1 & DTH==1 & (HTNTT-DTHTT)>0 ~ 1
    ),
    
    chd_chf=case_when(
      CHDA==1 & CHF==1 & (CHDATT-CHFTT)==0 ~ 0,
      CHDA==1 & CHF==1 & (CHDATT-CHFTT)<0 ~ -1,
      CHDA==1 & CHF==1 & (CHDATT-CHFTT)>0 ~ 1
    ),
    
    chd_death=case_when(
      CHDA==1 & DTH==1 & (CHDATT-DTHTT)==0 ~0,
      CHDA==1 & DTH==1 & (CHDATT-DTHTT)<0 ~-1,
      CHDA==1 & DTH==1 & (CHDATT-DTHTT)>0 ~1
    ),
    
    chf_death=case_when(
      CHF==1 & DTH==1 & (CHFTT-DTHTT)==0 ~ 0,
      CHF==1 & DTH==1 & (CHFTT-DTHTT)<0 ~ -1,
      CHF==1 & DTH==1 & (CHFTT-DTHTT)>0 ~ 1
    )
  )


merged_data_all <- merged_data_all %>% 
  mutate (
    
    V2DAYS=V2DAYS/365,
    V3DAYS=V3DAYS/365,
    V4DAYS=V4DAYS/365,
    V5DATE51_DAYS=V5DATE51_DAYS/365,
    V6DATE61_DAYS=V6DATE61_DAYS/365,
    HTNTT=HTNTT/365,
    CHDATT=CHDATT/365,
    CHFTT=CHFTT/365,
    DTHTT=DTHTT/365,
      

    S0=case_when((HTNTT>0) | is.na(HTNTT)==T ~ 1),  
    
    S0_start=case_when(S0==1 ~ 0),  
  
  S0_max=pmax(CHFTT,CHDATT,HTNTT,na.rm = T), 
  
  S0_y4=case_when(S0==1 & DTH==1  &  (
    (HTN==0 & CHDA==0 & CHF==0) 
    ) ~ 1,   
                  TRUE~0),
  S0_y3=case_when(S0_y4==0 & S0==1 & CHF==1 &  
                   ((HTN==0 & CHDA==0) |   
                      (HTN==0 & CHDA==1 & CHFTT<CHDATT) |  
                      (HTN==1 & CHDA==0 & CHFTT<HTNTT) |  
                      (HTN==1 & CHDA==1 &                             
                         ((CHFTT<HTNTT & HTNTT<=CHDATT)|
                            (CHFTT<CHDATT & CHDATT<=HTNTT))))   
                  ~1,           
                   TRUE~0),

    S0_y2=case_when((S0_y3==0 | S0_y4==0) & S0==1 & CHDA==1 &    
      (HTN==0 |    
         (HTN==1 & CHDATT<HTNTT))  
~1,           
  TRUE~0),

S0_y1=case_when(
  (S0_y2==0 | S0_y3==0 | S0_y4==0) & S0==1 & HTN==1 ~1,           
TRUE~0),


S0_y=case_when(S0_y4==1~4,
               S0_y3==1~3,
               S0_y2==1~2,
               S0_y1==1~1,
               TRUE~0),

S0_end=case_when(
  S0_y==1 ~ HTNTT,
  S0_y==2 ~ CHDATT,
  S0_y==3 ~ CHFTT,
  S0_y==4 ~ DTHTT,
  TRUE~pmax(V6DATE61_DAYS,V5DATE51_DAYS,V4DAYS,V3DAYS,V2DAYS, na.rm = T)
)
)

table(merged_data_all$S0_y)
table(merged_data_all$HTN, merged_data_all$S0)
table(merged_data_all$S0)

summary(merged_data_all[which(is.na(merged_data_all$S0)==T),]$HTNTT)
summary(merged_data_all[which(merged_data_all$S0==1),]$HTNTT)
summary(merged_data_all[which(merged_data_all$S0==1),]$HTN) ##not at baseline
summary(merged_data_all[which(is.na(merged_data_all$S0)==T),]$HTN)  ##HTN at baseline or HTN=0 with missing HTNTT


merged_data_all <- merged_data_all %>% 
  mutate (

S1=case_when(HTNTT==0 |  
            S0_y==1   
             ~ 1),  

S1_start=case_when(
  S1==1 & HTNTT==0 ~ 0,
  S1==1 & S0_y==1 ~ HTNTT),  

S1_history=case_when(
  S1==1 &   HTNTT==0 ~ "bhtn",
  S1==1 &  S0_y==1 ~ "bwell"),  
  
S1_max=pmax(CHFTT,CHDATT,na.rm = T), 


S1_y4=case_when(S1==1 & DTH==1 & (
    (CHDA==0 & CHF==0) 
  )~ 1,  
                TRUE~0),

S1_y3=case_when(S1_y4==0 & S1==1 & CHF==1 &  
                  (CHDA==0 | (CHDA==1 & CHFTT<CHDATT))
                ~1, 
                TRUE~0),

S1_y2=case_when((S1_y4==0 | S1_y3==0) & S1==1 & CHDA==1    
                ~1,           
                TRUE~0),

S1_y=case_when(S1_y4==1~4,
               S1_y3==1~3,
               S1_y2==1~2,
               TRUE~0),

S1_end=case_when(
  S1_y==2 ~ CHDATT,
  S1_y==3 ~ CHFTT,
  S1_y==4 ~ DTHTT,
  TRUE~pmax(V6DATE61_DAYS,V5DATE51_DAYS,V4DAYS,V3DAYS,V2DAYS, na.rm = T)
)
)


merged_data_all <- merged_data_all %>% 
  mutate (

    S2=case_when(S0_y==2 | S1_y==2 ~ 1),  

S2_start=case_when(
  S2==1 ~ CHDATT),  

S2_history=case_when(
  S2==1 &  S0_y==2   ~ "bwell-chd",
  S2==1 &  HTNTT==0 & S1_y==2  ~ "bhtn-chd",  
  S2==1 &  S0_y==1 & S1_y==2  ~ "bwell-htn-chd"), 

S2_y4=case_when(S2==1 & DTH==1 & (
  CHF==0)~ 1,  
                TRUE~0),

S2_y3=case_when(S2_y4==0 & S2==1 & CHF==1 ~1, 
                TRUE~0),

S2_y=case_when(S2_y4==1~4,
               S2_y3==1~3,
               TRUE~0),

S2_end=case_when(
  S2_y==3 ~ CHFTT,
  S2_y==4 ~ DTHTT,
  TRUE~pmax(V6DATE61_DAYS,V5DATE51_DAYS,V4DAYS,V3DAYS,V2DAYS, na.rm = T)
)
)




merged_data_all <- merged_data_all %>% 
  mutate (

S3=case_when(S0_y==3 | S1_y==3 | S2_y==3 ~ 1),  

S3_start=case_when(
  S3==1 ~ CHFTT),  

S3_history=case_when(
  S3==1 & S0_y==3 ~ "bwell-chf",
  S3==1 & HTNTT==0 & S1_y==3 ~ "bhtn-chf",
  S3==1 & S0_y==1  & S1_y==3 ~ "bwell-htn-chf",
  S3==1 & HTNTT==0 & S1_y==2 & S2_y==3 ~ "bhtn-chd-chf",
  S3==1 & S0_y==1 & S1_y==2 & S2_y==3 ~ "bwell-htn-chd-chf",
  S3==1 & S0_y==2 & S2_y==3 ~ "bwell-chd-chf"
),

S3_y4=case_when(S3==1 & DTH==1  ~ 1,  
                TRUE~0),

S3_y=case_when(S3_y4==1~4,
               TRUE~0),

S3_end=case_when(
  S3_y==4 ~ DTHTT,
  TRUE~pmax(V6DATE61_DAYS,V5DATE51_DAYS,V4DAYS,V3DAYS,V2DAYS, na.rm = T)
)
  ) 

merged_data_all$tte_0=merged_data_all$S0_end
merged_data_all$tte_1=merged_data_all$S1_end-merged_data_all$S1_start
merged_data_all$tte_2=merged_data_all$S2_end-merged_data_all$S2_start
merged_data_all$tte_3=merged_data_all$S3_end-merged_data_all$S3_start

merged_data_all[which(merged_data_all$S2==1 & is.na(merged_data_all$tte_2)==F & merged_data_all$tte_2<0),]$S2_end<-32  ##32 is the end of follow up
merged_data_all[which(merged_data_all$S3==1 & is.na(merged_data_all$tte_3)==F & merged_data_all$tte_3<0),]$S3_end<-32  ##32 is the end of follow up




for (i in 1:nrow(merged_data_all)) {
if (is.na(merged_data_all$statin2[i])==T) {merged_data_all$statin2[i]=merged_data_all$statin1[i]}

if (is.na(merged_data_all$statin3[i])==T) {merged_data_all$statin3[i]=merged_data_all$statin2[i]}

if (is.na(merged_data_all$statin4[i])==T) {merged_data_all$statin4[i]=merged_data_all$statin3[i]}

if (is.na(merged_data_all$statin5[i])==T) {merged_data_all$statin5[i]=merged_data_all$statin4[i]}

if (is.na(merged_data_all$statin6[i])==T) {merged_data_all$statin6[i]=merged_data_all$statin5[i]}
} 


for (i in 1:nrow(merged_data_all)) {
if (is.na(merged_data_all$trig02[i])==T) {merged_data_all$trig02[i]=merged_data_all$trig01[i]}

if (is.na(merged_data_all$trig03[i])==T) {merged_data_all$trig03[i]=merged_data_all$trig02[i]}

if (is.na(merged_data_all$trig04[i])==T) {merged_data_all$trig04[i]=merged_data_all$trig03[i]}

if (is.na(merged_data_all$trig05[i])==T) {merged_data_all$trig05[i]=merged_data_all$trig04[i]}

if (is.na(merged_data_all$trig06[i])==T) {merged_data_all$trig06[i]=merged_data_all$trig05[i]}
} 




merged_data_all <- merged_data_all %>% 
  
mutate (
    V2DAYS_assign = case_when (is.na(V2DAYS)==T ~ median(V2DAYS, na.rm=T),
TRUE~ V2DAYS),
    V3DAYS_assign = case_when (is.na(V3DAYS)==T ~ median(V3DAYS, na.rm=T),
TRUE~ V3DAYS),
    V4DAYS_assign = case_when (is.na(V4DAYS)==T ~ median(V4DAYS, na.rm=T),
TRUE~ V4DAYS),
    V5DATE51_DAYS_assign = case_when (is.na(V5DATE51_DAYS)==T ~ median(V5DATE51_DAYS, na.rm=T),
TRUE~ V5DATE51_DAYS),
    V6DATE61_DAYS_assign = case_when (is.na(V6DATE61_DAYS)==T ~ median(V6DATE61_DAYS, na.rm=T),
TRUE~ V6DATE61_DAYS)
)

