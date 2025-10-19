
library(riskRegression, verbose = FALSE, quietly = TRUE)
library(survival)
library(Hmisc)
library(rms)
library(splines)
library(ggplot2)
#install.packages("splitstackshape")
library(splitstackshape) ##expandrows function
#install.packages("gee")
library(gee) # version 4.13-25


var_loop=3    ##bootstrap loops 100

source("./1.readin_data.r")

############### Step 1. define the intervention population
###Extract baseline data, including baseline disease states and covariates

data_for_use_base=select(merged_data_all, ID_C, age_base, S0, S1, S2, S3, edu, fam_chd, smk1, gender, race)

summary(data_for_use_base)

##exclude missing values

data_for_use_base=data_for_use_base[which(is.na(data_for_use_base$edu)==F & is.na(data_for_use_base$fam_chd)==F & is.na(data_for_use_base$smk1)==F
& is.na(data_for_use_base$gender)==F & is.na(data_for_use_base$race)==F),]

nrow(data_for_use_base)

data_for_use_base$state_0="NA"
data_for_use_base[which(data_for_use_base$S0==1),]$state_0="healthy"
data_for_use_base[which((is.na(data_for_use_base$S0)==T) & data_for_use_base$S1=="1"),]$state_0="risk"

table(data_for_use_base$state_0)


###change the population to long format

tm=110-44  

data_for_use_long <- expandRows(data_for_use_base, count=tm, count.is.col=F)
nrow(data_for_use_long)

for (m in 0:(nrow(data_for_use_base)-1)){
  for (i in (tm*m+1):(tm*m+tm)){
    if (i==1+tm*m) {
      data_for_use_long$agecon[i]=as.numeric(data_for_use_long$age_base[i])
    } else if (i>1+tm*m & i<=tm+tm*m)  {data_for_use_long$agecon[i]=as.numeric(data_for_use_long$age_base[i])+i-tm*m-1
    } 
  }
}

#############Step 2. Define exposure regimes

data_for_use_S0_rg1= data_for_use_long
data_for_use_S1_rg1 = data_for_use_long
data_for_use_S2_rg1 = data_for_use_long
data_for_use_S3_rg1 = data_for_use_long

data_for_use_S0_rg2= data_for_use_long
data_for_use_S1_rg2 = data_for_use_long
data_for_use_S2_rg2 = data_for_use_long
data_for_use_S3_rg2 = data_for_use_long

data_for_use_S0_rg3= data_for_use_long
data_for_use_S1_rg3 = data_for_use_long
data_for_use_S2_rg3 = data_for_use_long
data_for_use_S3_rg3 = data_for_use_long

data_for_use_S0_rg4= data_for_use_long
data_for_use_S1_rg4 = data_for_use_long
data_for_use_S2_rg4 = data_for_use_long
data_for_use_S3_rg4 = data_for_use_long

data_for_use_S0_rg1$obesitycon=0
data_for_use_S1_rg1$obesitycon=0
data_for_use_S2_rg1$obesitycon=0
data_for_use_S3_rg1$obesitycon=0

data_for_use_S0_rg2$obesitycon=0
data_for_use_S1_rg2$obesitycon=0
data_for_use_S2_rg2$obesitycon=0
data_for_use_S3_rg2$obesitycon=1

data_for_use_S0_rg3$obesitycon=0
data_for_use_S1_rg3$obesitycon=0
data_for_use_S2_rg3$obesitycon=1
data_for_use_S3_rg3$obesitycon=1

##dynamic regime

data_for_use_S0_rg4$obesitycon=0
data_for_use_S1_rg4$obesitycon=0   
data_for_use_S2_rg4$obesitycon=0
data_for_use_S3_rg4$obesitycon=0

for (i in 1:nrow(data_for_use_base)) {   ##each individual in data_for_use data
    
for (t in 1:tm) {    ##we assume that each individual has tm years to live

##update S0 status

if (data_for_use_S0_rg4$agecon[t+(i-1)*tm]>65){

for (t_u in 0:(tm-t)) {

data_for_use_S0_rg4$obesitycon[t+t_u+(i-1)*tm]=1 ##update the intervention

}
}

##update S1 status

if (data_for_use_S1_rg4$agecon[t+(i-1)*tm]>65){

for (t_u in 0:(tm-t)) {

data_for_use_S1_rg4$obesitycon[t+t_u+(i-1)*tm]=1 ##update the intervention

}
}

##update S2 status

if (data_for_use_S2_rg4$agecon[t+(i-1)*tm]>65){

for (t_u in 0:(tm-t)) {

data_for_use_S2_rg4$obesitycon[t+t_u+(i-1)*tm]=1 ##update the intervention

}
}

##update S3 status

if (data_for_use_S3_rg4$agecon[t+(i-1)*tm]>65){

for (t_u in 0:(tm-t)) {

data_for_use_S3_rg4$obesitycon[t+t_u+(i-1)*tm]=1 ##update the intervention

}
}


}
}



##############Step 3. Estimate age-specific TR and estimate MALY, SSLY, and disease path 

########start bootstrap

TR_var_rg1 <- list()  
SOP_var_rg1 <- list()  
SSLY_rg1<- list() 
LE_rg1<- list() 
LE_total_rg1<- list() 
MALY_rg1<- list() 
MALY_total_rg1<- list() 
path_total_rg1<- list() 
path_year_rg1<- list() 


TR_var_rg2 <- list()  
SOP_var_rg2 <- list()  
SSLY_rg2<- list() 
LE_rg2<- list() 
LE_total_rg2<- list() 
MALY_rg2<- list() 
MALY_total_rg2<- list() 
path_total_rg2<- list() 
path_year_rg2<- list() 


TR_var_rg3 <- list()  
SOP_var_rg3 <- list()  
SSLY_rg3<- list() 
LE_rg3<- list() 
LE_total_rg3<- list() 
MALY_rg3<- list() 
MALY_total_rg3<- list() 
path_total_rg3<- list() 
path_year_rg3<- list() 

TR_var_rg4 <- list()  
SOP_var_rg4 <- list()  
SSLY_rg4<- list() 
LE_rg4<- list() 
LE_total_rg4<- list() 
MALY_rg4<- list() 
MALY_total_rg4<- list() 
path_total_rg4<- list() 
path_year_rg4<- list() 


I=diag(nrow=9)


for (simu in 1:var_loop){

set.seed(simu)

merged_data_all_boot<-merged_data_all[sample(1:nrow(merged_data_all), size=nrow(merged_data_all), replace=TRUE),]

data0=merged_data_all_boot[which(merged_data_all_boot$S0==1),]
data1=merged_data_all_boot[which(merged_data_all_boot$S1==1),]
data2=merged_data_all_boot[which(merged_data_all_boot$S2==1),]
data3=merged_data_all_boot[which(merged_data_all_boot$S3==1),]

data0$tte=data0$S0_end-data0$S0_start
data1$tte=data1$S1_end-data1$S1_start
data2$tte=data2$S2_end-data2$S2_start
data3$tte=data3$S3_end-data3$S3_start


################################
##change data from wide to long#
################################

data0<-data0[which(data0$tte>0),]    ###exclude missing tte or tte=0

summary(data0$tte)

data0$S0_ylong<-0
data0[which(data0$S0_y>0),]$S0_ylong<-1

addmargins(table(data0$S0_y))
table(data0$S0_ylong)

library(survival)

data0_long <- survSplit(Surv(tte, S0_ylong)~.,
                        data = data0,
                        cut = c(0:31), ##cut follow up year into intervals
                        episode="interval",
                        start="tstart",
                        end = "tstop")


data0_long$S0_mylong<-0
data0_long[which(data0_long$S0_y==1 & data0_long$S0_ylong==1),]$S0_mylong<-1
data0_long[which(data0_long$S0_y==2 & data0_long$S0_ylong==1),]$S0_mylong<-2
data0_long[which(data0_long$S0_y==3 & data0_long$S0_ylong==1),]$S0_mylong<-3
data0_long[which(data0_long$S0_y==4 & data0_long$S0_ylong==1),]$S0_mylong<-4

table(data0$S0_y)
table(data0_long$S0_ylong)
table(data0_long$S0_y)
table(data0_long$S0_mylong)

prop.table(table(data0_long$S0_mylong,exclude=NULL))  ##Incident  Source: MI or FATCHD

##define age 

data0_long$agecon=data0_long$age_base+data0_long$interval-1

##define time-varying obesity status

data0_long <- data0_long %>% 
  
  mutate (
    obesitycon = case_when (
   tstart<V2DAYS_assign ~ obesity_v1,
   V2DAYS_assign<=tstart & tstart<V3DAYS_assign ~ obesity_v2,
   V3DAYS_assign<=tstart & tstart<V4DAYS_assign ~ obesity_v3,
   V4DAYS_assign<=tstart & tstart<V5DATE51_DAYS_assign~ obesity_v4,
   V5DATE51_DAYS_assign<=tstart & tstart<V6DATE61_DAYS_assign~ obesity_v5,
   V6DATE61_DAYS_assign<=tstart ~ obesity_v6)

       )


table(data0_long$smk1)
table(data0_long$smk2)
table(data0_long$smk3)
table(data0_long$smk4)
table(data0_long$smk5)
table(data0_long$smk6)
table(data0_long$smk1)


##data1 long format

data1<-data1[which(data1$tte>0),]    

summary(data1$tte)

data1$S1_ylong<-0
data1[which(data1$S1_y>0),]$S1_ylong<-1

addmargins(table(data1$S1_y))
table(data1$S1_ylong)

library(survival)

data1_long <- survSplit(Surv(tte, S1_ylong)~.,
                        data = data1,
                        cut = c(0:31), ##cut follow up year into intervals
                        episode="interval",
                        start="tstart",
                        end = "tstop")



data1_long$S1_mylong<-0
data1_long[which(data1_long$S1_y==2 & data1_long$S1_ylong==1),]$S1_mylong<-2
data1_long[which(data1_long$S1_y==3 & data1_long$S1_ylong==1),]$S1_mylong<-3
data1_long[which(data1_long$S1_y==4 & data1_long$S1_ylong==1),]$S1_mylong<-4


table(data1_long$S1_mylong)
table(data1$S1_y)

prop.table(table(data0_long$S0_mylong,exclude=NULL))  ##Incident  Source: MI or FATCHD

##define age 

data1_long$agecon=data1_long$age_base+data1_long$interval-1


data1_long <- data1_long %>% 
  
  mutate (
    obesitycon = case_when (
   tstart<V2DAYS_assign ~ obesity_v1,
   V2DAYS_assign<=tstart & tstart<V3DAYS_assign ~ obesity_v2,
   V3DAYS_assign<=tstart & tstart<V4DAYS_assign ~ obesity_v3,
   V4DAYS_assign<=tstart & tstart<V5DATE51_DAYS_assign~ obesity_v4,
   V5DATE51_DAYS_assign<=tstart & tstart<V6DATE61_DAYS_assign~ obesity_v5,
   V6DATE61_DAYS_assign<=tstart ~ obesity_v6)
       )


##data2 long format

data2<-data2[which(data2$tte>0),]    

summary(data2$tte)

data2$S2_ylong<-0
data2[which(data2$S2_y>0),]$S2_ylong<-1

addmargins(table(data2$S2_y))
table(data2$S2_ylong)

library(survival)

data2_long <- survSplit(Surv(tte, S2_ylong)~.,
                        data = data2,
                        cut = c(0:31), ##cut follow up year into intervals
                        episode="interval",
                        start="tstart",
                        end = "tstop")


data2_long$S2_mylong<-0

data2_long[which(data2_long$S2_y==3 & data2_long$S2_ylong==1),]$S2_mylong<-3
data2_long[which(data2_long$S2_y==4 & data2_long$S2_ylong==1),]$S2_mylong<-4

table(data2_long$S2_mylong)
table(data2$S2_y)

prop.table(table(data2_long$S2_mylong,exclude=NULL))  ##Incident  Source: MI or FATCHD

##define age 

data2_long$agecon=data2_long$age_base+data2_long$interval-1


data2_long <- data2_long %>% 
  
  mutate (
    obesitycon = case_when (
   tstart<V2DAYS_assign ~ obesity_v1,
   V2DAYS_assign<=tstart & tstart<V3DAYS_assign ~ obesity_v2,
   V3DAYS_assign<=tstart & tstart<V4DAYS_assign ~ obesity_v3,
   V4DAYS_assign<=tstart & tstart<V5DATE51_DAYS_assign~ obesity_v4,
   V5DATE51_DAYS_assign<=tstart & tstart<V6DATE61_DAYS_assign~ obesity_v5,
   V6DATE61_DAYS_assign<=tstart ~ obesity_v6)
       )



##data3 long format

data3<-data3[which(data3$tte>0),]    ###exclude missing tte or tte=0

summary(data3$tte)

data3$S3_ylong<-0
data3[which(data3$S3_y>0),]$S3_ylong<-1

addmargins(table(data3$S3_y))
table(data3$S3_ylong)

library(survival)

data3_long <- survSplit(Surv(tte, S3_ylong)~.,
                        data = data3,
                        cut = c(0:31), ##cut follow up year into intervals
                        episode="interval",
                        start="tstart",
                        end = "tstop")

##check if the number of events matches

table(data3_long$S3_ylong)

data3_long$S3_mylong<-0

data3_long[which(data3_long$S3_y==4 & data3_long$S3_ylong==1),]$S3_mylong<-4

table(data3_long$S3_mylong)
table(data3$S3_y)

prop.table(table(data3_long$S3_mylong,exclude=NULL))  ##Incident  Source: MI or FATCHD

##define age 

data3_long$agecon=data3_long$age_base+data3_long$interval-1


data3_long <- data3_long %>% 
  
  mutate (
    obesitycon = case_when (
   tstart<V2DAYS_assign ~ obesity_v1,
   V2DAYS_assign<=tstart & tstart<V3DAYS_assign ~ obesity_v2,
   V3DAYS_assign<=tstart & tstart<V4DAYS_assign ~ obesity_v3,
   V4DAYS_assign<=tstart & tstart<V5DATE51_DAYS_assign~ obesity_v4,
   V5DATE51_DAYS_assign<=tstart & tstart<V6DATE61_DAYS_assign~ obesity_v5,
   V6DATE61_DAYS_assign<=tstart ~ obesity_v6)
       )


##########Fit CSC models

data0_long$tte_cmr=data0_long$tstop-data0_long$tstart
summary(data0_long$tte_cmr)

##before running bootstrap, test the markov assumption in the original population

cfit0 <- CSC(formula = list(
Hist(tte_cmr,S0_mylong) ~ rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race),
Hist(tte_cmr,S0_mylong) ~ rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race),
Hist(tte_cmr,S0_mylong) ~ rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race),
Hist(tte_cmr,S0_mylong) ~ rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race)),
             data = data0_long)


##Dataset1: Estimate transition rates from state 1 to states 2-4 

data1_long$tte_cmr=data1_long$tstop-data1_long$tstart
summary(data1_long$tte_cmr)

cfit1 <- CSC(formula = list(
Hist(tte_cmr,S1_mylong) ~ rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race),
Hist(tte_cmr,S1_mylong) ~ rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race),
Hist(tte_cmr,S1_mylong) ~ rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race)),
             data = data1_long)

summary(data1_long$tte_cmr)


##Dataset2: Estimate transition rates from state 2 to states 3-4 

data2_long<-data2_long%>% 
  mutate (

    ##create a value indicating previous disease status
    
    sub2=case_when (
      S2_history=="bhtn-chd" | S2_history=="bwell-htn-chd" ~ "htn-chd",
      S2_history=="bwell-chd" ~ "well-chd"),
  )


data2_long$tte_cmr=data2_long$tstop-data2_long$tstart
summary(data2_long$tte_cmr)


cfit2 <- CSC(formula = list(
Hist(tte_cmr, S2_mylong) ~ as.factor(sub2)+rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race),
Hist(tte_cmr, S2_mylong) ~ as.factor(sub2)+rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race)),
             data = data2_long)


##Dataset3: Estimate transition rates from state 3 to state 4 

data3_long<-data3_long %>% 
  mutate (

    ##create a value indicating previous disease status
    
    sub3=case_when (
      S3_history=="bhtn-chd-chf"  | S3_history=="bwell-htn-chd-chf" ~ "htn-chd-chf",
      S3_history=="bhtn-chf" | S3_history=="bwell-htn-chf" ~ "htn-chf",
      S3_history=="bwell-chd-chf" ~ "chd-chf",
      S3_history=="bwell-chf" ~ "chf"),
    
    S3_mylong_new=case_when(
      S3_mylong==4 ~ 1,
      TRUE~0
    )
  )

table(data3_long$S3_mylong_new,data3_long$S3_mylong)
table(data3_long$S3_mylong)

data3_long$tte_cmr=data3_long$tstop-data3_long$tstart
summary(data3_long$tte_cmr)

cfit3 <- coxph(
Surv(tte_cmr,S3_mylong_new) ~as.factor(sub3)+rcs(agecon,3)+as.factor(smk1)+as.factor(edu)+as.factor(fam_chd)+as.factor(obesitycon)+as.factor(gender) +as.factor(race),
    data = data3_long, x = TRUE)


############Step 3b. Regime 1----Estimate transition rates (TR) 

pfit01_rg1 <- predict(cfit0, newdata = data_for_use_S0_rg1, cause = 1, times =0.5, se = F, keep.newdata = FALSE)
pfit02_rg1 <- predict(cfit0, newdata = data_for_use_S0_rg1, cause = 2, times =0.5, se = F, keep.newdata = FALSE)
pfit03_rg1 <- predict(cfit0, newdata = data_for_use_S0_rg1, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit04_rg1 <- predict(cfit0, newdata = data_for_use_S0_rg1, cause = 4, times =0.5, se = F, keep.newdata = FALSE)

predict0_rg1<-data.frame(pfit01_rg1$absRisk,  
pfit02_rg1$absRisk, 
pfit03_rg1$absRisk, 
pfit04_rg1$absRisk)

colnames(predict0_rg1)=c("r01", "r02", "r03", "r04")


##prediction in dataset1

pfit12_rg1 <- predict(cfit1, newdata = data_for_use_S1_rg1, cause = 2, times =0.5, se = F, keep.newdata = FALSE)
pfit13_rg1 <- predict(cfit1, newdata = data_for_use_S1_rg1, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit14_rg1 <- predict(cfit1, newdata = data_for_use_S1_rg1, cause = 4, times =0.5, se = F, keep.newdata = FALSE)


predict1_rg1<-data.frame(
                pfit12_rg1$absRisk,  
                pfit13_rg1$absRisk,  
                pfit14_rg1$absRisk)

colnames(predict1_rg1)=c("r12","r13","r14")


##predict in dataset 2

new_data2_1_rg1<-data_for_use_S2_rg1
new_data2_1_rg1$sub2="htn-chd"

new_data2_2_rg1<-data_for_use_S2_rg1
new_data2_2_rg1$sub2="well-chd"

new_data2_rg1=rbind(new_data2_1_rg1,new_data2_2_rg1)


pfit23_rg1 <- predict(cfit2, newdata = new_data2_rg1, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit24_rg1 <- predict(cfit2, newdata = new_data2_rg1, cause = 4, times =0.5, se = F, keep.newdata = FALSE)

predict2_rg1<-data.frame(new_data2_rg1$sub2,
                pfit23_rg1$absRisk, 
                pfit24_rg1$absRisk)

colnames(predict2_rg1)=c("sub2","r23", "r24")

is.numeric(predict2_rg1$r23)

predict2_0_rg1= predict2_rg1[which(predict2_rg1$sub2=="well-chd"),]

predict2_1_rg1= predict2_rg1[which(predict2_rg1$sub2=="htn-chd"),]


##predict in dataset 3

new_data3_1_rg1<-data_for_use_S3_rg1
new_data3_1_rg1$sub3="chd-chf"

new_data3_2_rg1<-data_for_use_S3_rg1
new_data3_2_rg1$sub3="chf"

new_data3_3_rg1<-data_for_use_S3_rg1
new_data3_3_rg1$sub3="htn-chd-chf"

new_data3_4_rg1<-data_for_use_S3_rg1
new_data3_4_rg1$sub3="htn-chf"

new_data3_rg1=rbind(new_data3_1_rg1, new_data3_2_rg1, new_data3_3_rg1, new_data3_4_rg1)


##in case the data from this dataset is empty, use this ifelse

if (nrow(as.matrix(table(new_data3_rg1$sub3)))==4){

pfit34_rg1 <- predictCox(cfit3, newdata= new_data3_rg1, times=0.5, se = F)

} else {

  pfit34_rg1$survival=matrix(NA, nrow=nrow(new_data3_rg1), ncol=1)

}


predict3_rg1<-data.frame(new_data3_rg1$sub3,
                pfit34_rg1$survival)

colnames(predict3_rg1)=c("sub3","r34_survival")


predict3_rg1$r34=1-predict3_rg1$r34_survival


predict3_0_rg1=predict3_rg1[which(predict3_rg1$sub3=="chf"),]

predict3_01_rg1=predict3_rg1[which(predict3_rg1$sub3=="htn-chf"),]

predict3_02_rg1=predict3_rg1[which(predict3_rg1$sub3=="chd-chf"),]

predict3_012_rg1=predict3_rg1[which(predict3_rg1$sub3=="htn-chd-chf"),]



############Step 3b. Regime 2----Estimate transition rates (TR) 

pfit01_rg2 <- predict(cfit0, newdata = data_for_use_S0_rg2, cause = 1, times =0.5, se = F, keep.newdata = FALSE)
pfit02_rg2 <- predict(cfit0, newdata = data_for_use_S0_rg2, cause = 2, times =0.5, se = F, keep.newdata = FALSE)
pfit03_rg2 <- predict(cfit0, newdata = data_for_use_S0_rg2, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit04_rg2 <- predict(cfit0, newdata = data_for_use_S0_rg2, cause = 4, times =0.5, se = F, keep.newdata = FALSE)

predict0_rg2<-data.frame(pfit01_rg2$absRisk,  
pfit02_rg2$absRisk, 
pfit03_rg2$absRisk, 
pfit04_rg2$absRisk)

colnames(predict0_rg2)=c("r01", "r02", "r03", "r04")


##prediction in dataset1

pfit12_rg2 <- predict(cfit1, newdata = data_for_use_S1_rg2, cause = 2, times =0.5, se = F, keep.newdata = FALSE)
pfit13_rg2 <- predict(cfit1, newdata = data_for_use_S1_rg2, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit14_rg2 <- predict(cfit1, newdata = data_for_use_S1_rg2, cause = 4, times =0.5, se = F, keep.newdata = FALSE)


predict1_rg2<-data.frame(
                pfit12_rg2$absRisk,  
                pfit13_rg2$absRisk,  
                pfit14_rg2$absRisk)

colnames(predict1_rg2)=c("r12","r13","r14")


##predict in dataset 2

new_data2_1_rg2<-data_for_use_S2_rg2
new_data2_1_rg2$sub2="htn-chd"

new_data2_2_rg2<-data_for_use_S2_rg2
new_data2_2_rg2$sub2="well-chd"

new_data2_rg2=rbind(new_data2_1_rg2,new_data2_2_rg2)


pfit23_rg2 <- predict(cfit2, newdata = new_data2_rg2, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit24_rg2 <- predict(cfit2, newdata = new_data2_rg2, cause = 4, times =0.5, se = F, keep.newdata = FALSE)

predict2_rg2<-data.frame(new_data2_rg2$sub2,
                pfit23_rg2$absRisk, 
                pfit24_rg2$absRisk)

colnames(predict2_rg2)=c("sub2","r23", "r24")

is.numeric(predict2_rg2$r23)

predict2_0_rg2= predict2_rg2[which(predict2_rg2$sub2=="well-chd"),]

predict2_1_rg2= predict2_rg2[which(predict2_rg2$sub2=="htn-chd"),]


##predict in dataset 3

new_data3_1_rg2<-data_for_use_S3_rg2
new_data3_1_rg2$sub3="chd-chf"

new_data3_2_rg2<-data_for_use_S3_rg2
new_data3_2_rg2$sub3="chf"

new_data3_3_rg2<-data_for_use_S3_rg2
new_data3_3_rg2$sub3="htn-chd-chf"

new_data3_4_rg2<-data_for_use_S3_rg2
new_data3_4_rg2$sub3="htn-chf"

new_data3_rg2=rbind(new_data3_1_rg2, new_data3_2_rg2, new_data3_3_rg2, new_data3_4_rg2)


##in case the data from this dataset is empty, use this ifelse

if (nrow(as.matrix(table(new_data3_rg2$sub3)))==4){

pfit34_rg2 <- predictCox(cfit3, newdata= new_data3_rg2, times=0.5, se = F)

} else {

  pfit34_rg2$survival=matrix(NA, nrow=nrow(new_data3_rg2), ncol=1)

}


predict3_rg2<-data.frame(new_data3_rg2$sub3,
                pfit34_rg2$survival)

colnames(predict3_rg2)=c("sub3","r34_survival")


predict3_rg2$r34=1-predict3_rg2$r34_survival


predict3_0_rg2=predict3_rg2[which(predict3_rg2$sub3=="chf"),]

predict3_01_rg2=predict3_rg2[which(predict3_rg2$sub3=="htn-chf"),]

predict3_02_rg2=predict3_rg2[which(predict3_rg2$sub3=="chd-chf"),]

predict3_012_rg2=predict3_rg2[which(predict3_rg2$sub3=="htn-chd-chf"),]



############Step 3b. Regime 3----Estimate transition rates (TR) 

pfit01_rg3 <- predict(cfit0, newdata = data_for_use_S0_rg3, cause = 1, times =0.5, se = F, keep.newdata = FALSE)
pfit02_rg3 <- predict(cfit0, newdata = data_for_use_S0_rg3, cause = 2, times =0.5, se = F, keep.newdata = FALSE)
pfit03_rg3 <- predict(cfit0, newdata = data_for_use_S0_rg3, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit04_rg3 <- predict(cfit0, newdata = data_for_use_S0_rg3, cause = 4, times =0.5, se = F, keep.newdata = FALSE)

predict0_rg3<-data.frame(pfit01_rg3$absRisk,  
pfit02_rg3$absRisk, 
pfit03_rg3$absRisk, 
pfit04_rg3$absRisk)

colnames(predict0_rg3)=c("r01", "r02", "r03", "r04")


##prediction in dataset1

pfit12_rg3 <- predict(cfit1, newdata = data_for_use_S1_rg3, cause = 2, times =0.5, se = F, keep.newdata = FALSE)
pfit13_rg3 <- predict(cfit1, newdata = data_for_use_S1_rg3, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit14_rg3 <- predict(cfit1, newdata = data_for_use_S1_rg3, cause = 4, times =0.5, se = F, keep.newdata = FALSE)


predict1_rg3<-data.frame(
                pfit12_rg3$absRisk,  
                pfit13_rg3$absRisk,  
                pfit14_rg3$absRisk)

colnames(predict1_rg3)=c("r12","r13","r14")


##predict in dataset 2

new_data2_1_rg3<-data_for_use_S2_rg3
new_data2_1_rg3$sub2="htn-chd"

new_data2_2_rg3<-data_for_use_S2_rg3
new_data2_2_rg3$sub2="well-chd"

new_data2_rg3=rbind(new_data2_1_rg3,new_data2_2_rg3)


pfit23_rg3 <- predict(cfit2, newdata = new_data2_rg3, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit24_rg3 <- predict(cfit2, newdata = new_data2_rg3, cause = 4, times =0.5, se = F, keep.newdata = FALSE)

predict2_rg3<-data.frame(new_data2_rg3$sub2,
                pfit23_rg3$absRisk, 
                pfit24_rg3$absRisk)

colnames(predict2_rg3)=c("sub2","r23", "r24")

is.numeric(predict2_rg3$r23)

predict2_0_rg3= predict2_rg3[which(predict2_rg3$sub2=="well-chd"),]

predict2_1_rg3= predict2_rg3[which(predict2_rg3$sub2=="htn-chd"),]


##predict in dataset 3

new_data3_1_rg3<-data_for_use_S3_rg3
new_data3_1_rg3$sub3="chd-chf"

new_data3_2_rg3<-data_for_use_S3_rg3
new_data3_2_rg3$sub3="chf"

new_data3_3_rg3<-data_for_use_S3_rg3
new_data3_3_rg3$sub3="htn-chd-chf"

new_data3_4_rg3<-data_for_use_S3_rg3
new_data3_4_rg3$sub3="htn-chf"

new_data3_rg3=rbind(new_data3_1_rg3, new_data3_2_rg3, new_data3_3_rg3, new_data3_4_rg3)


##in case the data from this dataset is empty, use this ifelse

if (nrow(as.matrix(table(new_data3_rg3$sub3)))==4){

pfit34_rg3 <- predictCox(cfit3, newdata= new_data3_rg3, times=0.5, se = F)

} else {

  pfit34_rg3$survival=matrix(NA, nrow=nrow(new_data3_rg3), ncol=1)

}


predict3_rg3<-data.frame(new_data3_rg3$sub3,
                pfit34_rg3$survival)

colnames(predict3_rg3)=c("sub3","r34_survival")


predict3_rg3$r34=1-predict3_rg3$r34_survival


predict3_0_rg3=predict3_rg3[which(predict3_rg3$sub3=="chf"),]

predict3_01_rg3=predict3_rg3[which(predict3_rg3$sub3=="htn-chf"),]

predict3_02_rg3=predict3_rg3[which(predict3_rg3$sub3=="chd-chf"),]

predict3_012_rg3=predict3_rg3[which(predict3_rg3$sub3=="htn-chd-chf"),]



############Step 3b. Regime 4----Estimate transition rates (TR) 

pfit01_rg4 <- predict(cfit0, newdata = data_for_use_S0_rg4, cause = 1, times =0.5, se = F, keep.newdata = FALSE)
pfit02_rg4 <- predict(cfit0, newdata = data_for_use_S0_rg4, cause = 2, times =0.5, se = F, keep.newdata = FALSE)
pfit03_rg4 <- predict(cfit0, newdata = data_for_use_S0_rg4, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit04_rg4 <- predict(cfit0, newdata = data_for_use_S0_rg4, cause = 4, times =0.5, se = F, keep.newdata = FALSE)

predict0_rg4<-data.frame(pfit01_rg4$absRisk,  
pfit02_rg4$absRisk, 
pfit03_rg4$absRisk, 
pfit04_rg4$absRisk)

colnames(predict0_rg4)=c("r01", "r02", "r03", "r04")


##prediction in dataset1

pfit12_rg4 <- predict(cfit1, newdata = data_for_use_S1_rg4, cause = 2, times =0.5, se = F, keep.newdata = FALSE)
pfit13_rg4 <- predict(cfit1, newdata = data_for_use_S1_rg4, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit14_rg4 <- predict(cfit1, newdata = data_for_use_S1_rg4, cause = 4, times =0.5, se = F, keep.newdata = FALSE)


predict1_rg4<-data.frame(
                pfit12_rg4$absRisk,  
                pfit13_rg4$absRisk,  
                pfit14_rg4$absRisk)

colnames(predict1_rg4)=c("r12","r13","r14")


##predict in dataset 2

new_data2_1_rg4<-data_for_use_S2_rg4
new_data2_1_rg4$sub2="htn-chd"

new_data2_2_rg4<-data_for_use_S2_rg4
new_data2_2_rg4$sub2="well-chd"

new_data2_rg4=rbind(new_data2_1_rg4,new_data2_2_rg4)


pfit23_rg4 <- predict(cfit2, newdata = new_data2_rg4, cause = 3, times =0.5, se = F, keep.newdata = FALSE)
pfit24_rg4 <- predict(cfit2, newdata = new_data2_rg4, cause = 4, times =0.5, se = F, keep.newdata = FALSE)

predict2_rg4<-data.frame(new_data2_rg4$sub2,
                pfit23_rg4$absRisk, 
                pfit24_rg4$absRisk)

colnames(predict2_rg4)=c("sub2","r23", "r24")

is.numeric(predict2_rg4$r23)

predict2_0_rg4= predict2_rg4[which(predict2_rg4$sub2=="well-chd"),]

predict2_1_rg4= predict2_rg4[which(predict2_rg4$sub2=="htn-chd"),]


##predict in dataset 3

new_data3_1_rg4<-data_for_use_S3_rg4
new_data3_1_rg4$sub3="chd-chf"

new_data3_2_rg4<-data_for_use_S3_rg4
new_data3_2_rg4$sub3="chf"

new_data3_3_rg4<-data_for_use_S3_rg4
new_data3_3_rg4$sub3="htn-chd-chf"

new_data3_4_rg4<-data_for_use_S3_rg4
new_data3_4_rg4$sub3="htn-chf"

new_data3_rg4=rbind(new_data3_1_rg4, new_data3_2_rg4, new_data3_3_rg4, new_data3_4_rg4)



if (nrow(as.matrix(table(new_data3_rg4$sub3)))==4){

pfit34_rg4 <- predictCox(cfit3, newdata= new_data3_rg4, times=0.5, se = F)

} else {

  pfit34_rg4$survival=matrix(NA, nrow=nrow(new_data3_rg4), ncol=1)

}


predict3_rg4<-data.frame(new_data3_rg4$sub3,
                pfit34_rg4$survival)

colnames(predict3_rg4)=c("sub3","r34_survival")


predict3_rg4$r34=1-predict3_rg4$r34_survival


predict3_0_rg4=predict3_rg4[which(predict3_rg4$sub3=="chf"),]

predict3_01_rg4=predict3_rg4[which(predict3_rg4$sub3=="htn-chf"),]

predict3_02_rg4=predict3_rg4[which(predict3_rg4$sub3=="chd-chf"),]

predict3_012_rg4=predict3_rg4[which(predict3_rg4$sub3=="htn-chd-chf"),]




########Step 3b2. Regime 1-3. estimate TR, TP, SOP, MALY, disease path


  for (i in 1:nrow(data_for_use_base)) {   ##each individual in data_for_use data


####Regime 1 

    
    for (t in 1:tm) {    ##we assume that each individual has tm years to live

      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=9, ncol=9)
      
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]=predict0_rg1$r01[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]= predict0_rg1$r02[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]= predict0_rg1$r03[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]= predict0_rg1$r04[t+(i-1)*tm]
      
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,4]=predict1_rg1$r12[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,6]=predict1_rg1$r13[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,9]=predict1_rg1$r14[t+(i-1)*tm]
      
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,7]=predict2_0_rg1$r23[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,9]=predict2_0_rg1$r24[t+(i-1)*tm]
      
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,8]=predict2_1_rg1$r23[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,9]=predict2_1_rg1$r24[t+(i-1)*tm]
      
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,9]=predict3_0_rg1$r34[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,9]=predict3_01_rg1$r34[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,9]=predict3_02_rg1$r34[t+(i-1)*tm]
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,9]=predict3_012_rg1$r34[t+(i-1)*tm]
      
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]=-sum(TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2:9])
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,2]=-sum(TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,3:9])
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,3]=-sum(TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,4:9])
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,4]=-sum(TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,5:9])
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,5]=-sum(TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,6:9])
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,6]=-sum(TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,7:9])
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,7]=-sum(TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,8:9])
      TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,8]=-sum(TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,9:9])
      
  }
    
    
    #state occupational probability

    ##for each individual, SOP for t=0 differs by baseline disease states
    
    if (data_for_use_base$state_0[i]=="healthy") {
      SOP_var_0_rg1=c(1, 0, 0, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="risk") {
      SOP_var_0_rg1=c(0, 1, 0, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="chd_healthy") {
      SOP_var_0_rg1=c(0, 0, 1, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="chd_risk") {
      SOP_var_0_rg1=c(0, 0, 0, 1, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_healthy") {
      SOP_var_0_rg1=c(0, 0, 0, 0, 1, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_risk") {
      SOP_var_0_rg1=c(0, 0, 0, 0, 0, 1, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_chd") {
      SOP_var_0_rg1=c(0, 0, 0, 0, 0, 0, 1, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_risk_chd") {
      SOP_var_0_rg1=c(0, 0, 0, 0, 0, 0, 0, 1, 0)
    }   
    
    
    ##SOP at the end of the first year

    #t=1
    
    SOP_var_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_0_rg1%*%(I+TR_var_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]])
    
    
    for (t in 2:tm) {
      
      SOP_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_rg1[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]%*%(I+TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]])
    }


    #once death probability>0.95, assume dead, all following SOP and TR are assumed to be 0
    
    for (t in 1:tm) {
      if (SOP_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][9]>=0.95){
        for (t_in_t in 1:(tm-t)) {
          SOP_var_rg1[[t+t_in_t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=c(0, 0, 0, 0, 0, 0, 0, 0, 0)
          TR_var_rg1[[t+t_in_t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=9, ncol=9)
        }
      }
    }
    

    ##path at the end of year 1

    path_year_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=1, ncol=9)
    

    for (k_s in 1:9){
      path_year_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,k_s]=SOP_var_0_rg1[k_s]%*%TR_var_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s,9]
    }
    
    
    for (t in 2:tm) {
      path_year_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=1, ncol=9)
      
      for (k_s in 1:9){
        path_year_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,k_s]=SOP_var_rg1[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s]%*%TR_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s,9]
      }
      
    }
    
    ##SSLY and MALY
    
    SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    LE_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= colSums(as.matrix(SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1:8]))
    
    LE_total_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= as.numeric(data_for_use_base$age_base[i])+ LE_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    
DW1=1 
DW2=1-0.049
DW3=1-0.072
DW4=(1-0.072)*(1-0.049)
DW5=1-0.074
DW6=(1-0.074)*(1-0.049)
DW7=(1-0.074)*(1-0.072)
DW8=(1-0.074)*(1-0.072)*(1-0.049)

    
    MALY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=
      SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]*DW1+
      SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]*DW2+
      SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]*DW3+
      SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]*DW4+
      SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]*DW5+
      SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]*DW6+
      SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]*DW7+
      SSLY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]*DW8
    
    MALY_total_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= as.numeric(data_for_use_base$age_base[i])+ MALY_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    path_total_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= path_year_rg1[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    
    for (t in 2:tm) {
      
      SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SSLY_rg1[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]+SOP_var_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      LE_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=colSums(as.matrix(SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1:8]))
      
      LE_total_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=as.numeric(data_for_use_base$age_base[i])+LE_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      MALY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=
        SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]*DW1+
        SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]*DW2+
        SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]*DW3+
        SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]*DW4+
        SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]*DW5+
        SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]*DW6+
        SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]*DW7+
        SSLY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]*DW8
      
      MALY_total_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=as.numeric(data_for_use_base$age_base[i])+MALY_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      path_total_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=path_total_rg1[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]+ path_year_rg1[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
    }     
    
    

########Regime 2


    for (t in 1:tm) {    ##we assume that each individual has tm years to live

      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=9, ncol=9)
      
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]=predict0_rg2$r01[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]= predict0_rg2$r02[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]= predict0_rg2$r03[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]= predict0_rg2$r04[t+(i-1)*tm]
      
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,4]=predict1_rg2$r12[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,6]=predict1_rg2$r13[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,9]=predict1_rg2$r14[t+(i-1)*tm]
      
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,7]=predict2_0_rg2$r23[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,9]=predict2_0_rg2$r24[t+(i-1)*tm]
      
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,8]=predict2_1_rg2$r23[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,9]=predict2_1_rg2$r24[t+(i-1)*tm]
      
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,9]=predict3_0_rg2$r34[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,9]=predict3_01_rg2$r34[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,9]=predict3_02_rg2$r34[t+(i-1)*tm]
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,9]=predict3_012_rg2$r34[t+(i-1)*tm]
      
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]=-sum(TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2:9])
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,2]=-sum(TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,3:9])
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,3]=-sum(TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,4:9])
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,4]=-sum(TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,5:9])
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,5]=-sum(TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,6:9])
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,6]=-sum(TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,7:9])
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,7]=-sum(TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,8:9])
      TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,8]=-sum(TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,9:9])
      
  }
    
    
    ##for each individual, SOP for t=0 differs by baseline disease states
    
    if (data_for_use_base$state_0[i]=="healthy") {
      SOP_var_0_rg2=c(1, 0, 0, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="risk") {
      SOP_var_0_rg2=c(0, 1, 0, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="chd_healthy") {
      SOP_var_0_rg2=c(0, 0, 1, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="chd_risk") {
      SOP_var_0_rg2=c(0, 0, 0, 1, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_healthy") {
      SOP_var_0_rg2=c(0, 0, 0, 0, 1, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_risk") {
      SOP_var_0_rg2=c(0, 0, 0, 0, 0, 1, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_chd") {
      SOP_var_0_rg2=c(0, 0, 0, 0, 0, 0, 1, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_risk_chd") {
      SOP_var_0_rg2=c(0, 0, 0, 0, 0, 0, 0, 1, 0)
    }   
    
    
    ##SOP at the end of the first year

    #t=1

    
    SOP_var_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_0_rg2%*%(I+TR_var_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]])
    
    
    for (t in 2:tm) {
      
      
      SOP_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_rg2[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]%*%(I+TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]])
    }
    
    
    #once death probability>0.95, assume dead, all following SOP and TR are assumed to be 0
    
    for (t in 1:tm) {
      if (SOP_var_rg2[[t +(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][9]>=0.95){
        for (t_in_t in 1:(tm-t)) {
          SOP_var_rg2[[t+t_in_t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=c(0, 0, 0, 0, 0, 0, 0, 0, 0)
          TR_var_rg2[[t+t_in_t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=9, ncol=9)
        }
      }
    }
    

    ##path at the end of year 1

    path_year_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=1, ncol=9)
    

    for (k_s in 1:9){
      path_year_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,k_s]=SOP_var_0_rg2[k_s]%*%TR_var_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s,9]
    }
    
    
    for (t in 2:tm) {
      path_year_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=1, ncol=9)
      
      for (k_s in 1:9){
        path_year_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,k_s]=SOP_var_rg2[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s]%*%TR_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s,9]
      }
      
    }
    
    ##SSLY and MALY
    
    SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    LE_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= colSums(as.matrix(SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1:8]))
    
    LE_total_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= as.numeric(data_for_use_base$age_base[i])+ LE_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    
DW1=1 
DW2=1-0.049
DW3=1-0.072
DW4=(1-0.072)*(1-0.049)
DW5=1-0.074
DW6=(1-0.074)*(1-0.049)
DW7=(1-0.074)*(1-0.072)
DW8=(1-0.074)*(1-0.072)*(1-0.049)

    
    MALY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=
      SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]*DW1+
      SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]*DW2+
      SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]*DW3+
      SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]*DW4+
      SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]*DW5+
      SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]*DW6+
      SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]*DW7+
      SSLY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]*DW8
    
    MALY_total_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= as.numeric(data_for_use_base$age_base[i])+ MALY_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    path_total_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= path_year_rg2[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    
    for (t in 2:tm) {
      
      SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SSLY_rg2[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]+SOP_var_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      LE_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=colSums(as.matrix(SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1:8]))
      
      LE_total_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=as.numeric(data_for_use_base$age_base[i])+LE_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      MALY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=
        SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]*DW1+
        SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]*DW2+
        SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]*DW3+
        SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]*DW4+
        SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]*DW5+
        SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]*DW6+
        SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]*DW7+
        SSLY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]*DW8
      
      MALY_total_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=as.numeric(data_for_use_base$age_base[i])+MALY_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      path_total_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=path_total_rg2[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]+ path_year_rg2[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
    }     
    
    
########Regime 3


    for (t in 1:tm) {    ##we assume that each individual has tm years to live

      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=9, ncol=9)
      
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]=predict0_rg3$r01[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]= predict0_rg3$r02[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]= predict0_rg3$r03[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]= predict0_rg3$r04[t+(i-1)*tm]
      
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,4]=predict1_rg3$r12[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,6]=predict1_rg3$r13[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,9]=predict1_rg3$r14[t+(i-1)*tm]
      
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,7]=predict2_0_rg3$r23[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,9]=predict2_0_rg3$r24[t+(i-1)*tm]
      
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,8]=predict2_1_rg3$r23[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,9]=predict2_1_rg3$r24[t+(i-1)*tm]
      
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,9]=predict3_0_rg3$r34[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,9]=predict3_01_rg3$r34[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,9]=predict3_02_rg3$r34[t+(i-1)*tm]
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,9]=predict3_012_rg3$r34[t+(i-1)*tm]
      
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]=-sum(TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2:9])
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,2]=-sum(TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,3:9])
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,3]=-sum(TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,4:9])
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,4]=-sum(TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,5:9])
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,5]=-sum(TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,6:9])
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,6]=-sum(TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,7:9])
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,7]=-sum(TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,8:9])
      TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,8]=-sum(TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,9:9])
      
  }
    
    
    ##for each individual, SOP for t=0 differs by baseline disease states
    
    if (data_for_use_base$state_0[i]=="healthy") {
      SOP_var_0_rg3=c(1, 0, 0, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="risk") {
      SOP_var_0_rg3=c(0, 1, 0, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="chd_healthy") {
      SOP_var_0_rg3=c(0, 0, 1, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="chd_risk") {
      SOP_var_0_rg3=c(0, 0, 0, 1, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_healthy") {
      SOP_var_0_rg3=c(0, 0, 0, 0, 1, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_risk") {
      SOP_var_0_rg3=c(0, 0, 0, 0, 0, 1, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_chd") {
      SOP_var_0_rg3=c(0, 0, 0, 0, 0, 0, 1, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_risk_chd") {
      SOP_var_0_rg3=c(0, 0, 0, 0, 0, 0, 0, 1, 0)
    }   
    
    
    ##SOP at the end of the first year

    SOP_var_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_0_rg3%*%(I+TR_var_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]])
    
    for (t in 2:tm) {
      SOP_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_rg3[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]%*%(I+TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]])
    }
    
    
    #once death probability>0.95, assume dead, all following SOP and TR are assumed to be 0
    
    for (t in 1:tm) {
      if (SOP_var_rg3[[t +(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][9]>=0.95){
        for (t_in_t in 1:(tm-t)) {
          SOP_var_rg3[[t+t_in_t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=c(0, 0, 0, 0, 0, 0, 0, 0, 0)
          TR_var_rg3[[t+t_in_t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=9, ncol=9)
        }
      }
    }
    


    path_year_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=1, ncol=9)
    

    for (k_s in 1:9){
      path_year_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,k_s]=SOP_var_0_rg3[k_s]%*%TR_var_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s,9]
    }
    
    
    for (t in 2:tm) {
      path_year_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=1, ncol=9)
      
      for (k_s in 1:9){
        path_year_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,k_s]=SOP_var_rg3[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s]%*%TR_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s,9]
      }
      
    }
    
    ##SSLY and MALY
    
    SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    LE_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= colSums(as.matrix(SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1:8]))
    
    LE_total_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= as.numeric(data_for_use_base$age_base[i])+ LE_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    
DW1=1 
DW2=1-0.049
DW3=1-0.072
DW4=(1-0.072)*(1-0.049)
DW5=1-0.074
DW6=(1-0.074)*(1-0.049)
DW7=(1-0.074)*(1-0.072)
DW8=(1-0.074)*(1-0.072)*(1-0.049)

    
    MALY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=
      SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]*DW1+
      SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]*DW2+
      SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]*DW3+
      SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]*DW4+
      SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]*DW5+
      SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]*DW6+
      SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]*DW7+
      SSLY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]*DW8
    
    MALY_total_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= as.numeric(data_for_use_base$age_base[i])+ MALY_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    path_total_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= path_year_rg3[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    
    for (t in 2:tm) {
      
      SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SSLY_rg3[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]+SOP_var_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      LE_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=colSums(as.matrix(SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1:8]))
      
      LE_total_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=as.numeric(data_for_use_base$age_base[i])+LE_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      MALY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=
        SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]*DW1+
        SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]*DW2+
        SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]*DW3+
        SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]*DW4+
        SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]*DW5+
        SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]*DW6+
        SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]*DW7+
        SSLY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]*DW8
      
      MALY_total_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=as.numeric(data_for_use_base$age_base[i])+MALY_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      path_total_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=path_total_rg3[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]+ path_year_rg3[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
    }     
    

########Regime 4


    for (t in 1:tm) {    ##we assume that each individual has tm years to live

      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=9, ncol=9)
      
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]=predict0_rg4$r01[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]= predict0_rg4$r02[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]= predict0_rg4$r03[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]= predict0_rg4$r04[t+(i-1)*tm]
      
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,4]=predict1_rg4$r12[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,6]=predict1_rg4$r13[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,9]=predict1_rg4$r14[t+(i-1)*tm]
      
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,7]=predict2_0_rg4$r23[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,9]=predict2_0_rg4$r24[t+(i-1)*tm]
      
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,8]=predict2_1_rg4$r23[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,9]=predict2_1_rg4$r24[t+(i-1)*tm]
      
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,9]=predict3_0_rg4$r34[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,9]=predict3_01_rg4$r34[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,9]=predict3_02_rg4$r34[t+(i-1)*tm]
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,9]=predict3_012_rg4$r34[t+(i-1)*tm]
      
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]=-sum(TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2:9])
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,2]=-sum(TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][2,3:9])
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,3]=-sum(TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][3,4:9])
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,4]=-sum(TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][4,5:9])
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,5]=-sum(TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][5,6:9])
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,6]=-sum(TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][6,7:9])
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,7]=-sum(TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][7,8:9])
      TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,8]=-sum(TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][8,9:9])
      
  }
    
    

    if (data_for_use_base$state_0[i]=="healthy") {
      SOP_var_0_rg4=c(1, 0, 0, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="risk") {
      SOP_var_0_rg4=c(0, 1, 0, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="chd_healthy") {
      SOP_var_0_rg4=c(0, 0, 1, 0, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="chd_risk") {
      SOP_var_0_rg4=c(0, 0, 0, 1, 0, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_healthy") {
      SOP_var_0_rg4=c(0, 0, 0, 0, 1, 0, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_risk") {
      SOP_var_0_rg4=c(0, 0, 0, 0, 0, 1, 0, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_chd") {
      SOP_var_0_rg4=c(0, 0, 0, 0, 0, 0, 1, 0, 0)
    }   else if (data_for_use_base$state_0[i]=="hf_risk_chd") {
      SOP_var_0_rg4=c(0, 0, 0, 0, 0, 0, 0, 1, 0)
    }   
    
    
    ##SOP at the end of the first year

    #t=1

    SOP_var_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_0_rg4%*%(I+TR_var_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]])
    
    for (t in 2:tm) {
      SOP_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_rg4[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]%*%(I+TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]])
    }
    
    
    #once death probability>0.95, assume dead, all following SOP and TR are assumed to be 0
    
    for (t in 1:tm) {
      if (SOP_var_rg4[[t +(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][9]>=0.95){
        for (t_in_t in 1:(tm-t)) {
          SOP_var_rg4[[t+t_in_t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=c(0, 0, 0, 0, 0, 0, 0, 0, 0)
          TR_var_rg4[[t+t_in_t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=9, ncol=9)
        }
      }
    }
    

    path_year_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=1, ncol=9)
    

    for (k_s in 1:9){
      path_year_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,k_s]=SOP_var_0_rg4[k_s]%*%TR_var_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s,9]
    }
    
    
    for (t in 2:tm) {
      path_year_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=matrix(0, nrow=1, ncol=9)
      
      for (k_s in 1:9){
        path_year_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,k_s]=SOP_var_rg4[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s]%*%TR_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][k_s,9]
      }
      
    }
    
    ##SSLY and MALY
    
    SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SOP_var_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    LE_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= colSums(as.matrix(SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1:8]))
    
    LE_total_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= as.numeric(data_for_use_base$age_base[i])+ LE_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    
DW1=1 
DW2=1-0.049
DW3=1-0.072
DW4=(1-0.072)*(1-0.049)
DW5=1-0.074
DW6=(1-0.074)*(1-0.049)
DW7=(1-0.074)*(1-0.072)
DW8=(1-0.074)*(1-0.072)*(1-0.049)

    
    MALY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=
      SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]*DW1+
      SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]*DW2+
      SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]*DW3+
      SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]*DW4+
      SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]*DW5+
      SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]*DW6+
      SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]*DW7+
      SSLY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]*DW8
    
    MALY_total_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= as.numeric(data_for_use_base$age_base[i])+ MALY_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    path_total_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]= path_year_rg4[[1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    
    for (t in 2:tm) {
      
      SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=SSLY_rg4[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]+SOP_var_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      LE_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=colSums(as.matrix(SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1:8]))
      
      LE_total_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=as.numeric(data_for_use_base$age_base[i])+LE_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      MALY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=
        SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]*DW1+
        SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]*DW2+
        SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]*DW3+
        SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]*DW4+
        SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]*DW5+
        SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]*DW6+
        SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]*DW7+
        SSLY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]*DW8
      
      MALY_total_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=as.numeric(data_for_use_base$age_base[i])+MALY_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
      path_total_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]=path_total_rg4[[t-1+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]+ path_year_rg4[[t+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
      
    }     
    

  
}     


}     





#############################################
##################tables #################### 
#############################################


SSLY_1_rg1=matrix(NA, nrow=var_loop, ncol=nrow(data_for_use_base))
SSLY_2_rg1=matrix(NA, nrow=var_loop, ncol=nrow(data_for_use_base))
SSLY_3_rg1=matrix(NA, nrow=var_loop, ncol=nrow(data_for_use_base))
SSLY_4_rg1=matrix(NA, nrow=var_loop, ncol=nrow(data_for_use_base))
SSLY_5_rg1=matrix(NA, nrow=var_loop, ncol=nrow(data_for_use_base))
SSLY_6_rg1=matrix(NA, nrow=var_loop, ncol=nrow(data_for_use_base))
SSLY_7_rg1=matrix(NA, nrow=var_loop, ncol=nrow(data_for_use_base))
SSLY_8_rg1=matrix(NA, nrow=var_loop, ncol=nrow(data_for_use_base))
SSLY_9_rg1=matrix(NA, nrow=var_loop, ncol=nrow(data_for_use_base))


MALY_1_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
MALY_1_total_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
LE_1_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
LE_1_total_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))

path_1_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_2_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_3_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_4_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_5_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_6_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_7_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_8_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_9_rg1=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))



for (simu in 1:var_loop) {
  
  for (i in 1:nrow(data_for_use_base)) {
    
    ##extract the final result for each individual
    
    SSLY_1_rg1[simu,i]=SSLY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]
    SSLY_2_rg1[simu,i]=SSLY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]
    SSLY_3_rg1[simu,i]=SSLY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]
    SSLY_4_rg1[simu,i]=SSLY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]
    SSLY_5_rg1[simu,i]=SSLY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]
    SSLY_6_rg1[simu,i]=SSLY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]
    SSLY_7_rg1[simu,i]=SSLY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]
    SSLY_8_rg1[simu,i]=SSLY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]
    SSLY_9_rg1[simu,i]=SSLY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]
    
    MALY_1_rg1[simu,i]=MALY_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    MALY_1_total_rg1[simu,i]=MALY_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    LE_1_rg1[simu,i]=LE_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    LE_1_total_rg1[simu,i]=LE_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    path_1_rg1[simu,i]=path_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]
    path_2_rg1[simu,i]=path_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]
    path_3_rg1[simu,i]=path_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]
    path_4_rg1[simu,i]=path_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]
    path_5_rg1[simu,i]=path_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]
    path_6_rg1[simu,i]=path_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]
    path_7_rg1[simu,i]=path_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]
    path_8_rg1[simu,i]=path_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]
    path_9_rg1[simu,i]=path_total_rg1[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]
    
  }
  
}




SSLY_1_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_2_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_3_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_4_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_5_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_6_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_7_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_8_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_9_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))


MALY_1_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
MALY_1_total_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
LE_1_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
LE_1_total_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))

path_1_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_2_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_3_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_4_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_5_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_6_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_7_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_8_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_9_rg2=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))



for (simu in 1:var_loop) {
  
  for (i in 1:nrow(data_for_use_base)) {
    
    SSLY_1_rg2[simu,i]=SSLY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]
    SSLY_2_rg2[simu,i]=SSLY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]
    SSLY_3_rg2[simu,i]=SSLY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]
    SSLY_4_rg2[simu,i]=SSLY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]
    SSLY_5_rg2[simu,i]=SSLY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]
    SSLY_6_rg2[simu,i]=SSLY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]
    SSLY_7_rg2[simu,i]=SSLY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]
    SSLY_8_rg2[simu,i]=SSLY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]
    SSLY_9_rg2[simu,i]=SSLY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]
    
    MALY_1_rg2[simu,i]=MALY_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    MALY_1_total_rg2[simu,i]=MALY_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    LE_1_rg2[simu,i]=LE_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    LE_1_total_rg2[simu,i]=LE_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    path_1_rg2[simu,i]=path_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]
    path_2_rg2[simu,i]=path_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]
    path_3_rg2[simu,i]=path_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]
    path_4_rg2[simu,i]=path_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]
    path_5_rg2[simu,i]=path_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]
    path_6_rg2[simu,i]=path_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]
    path_7_rg2[simu,i]=path_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]
    path_8_rg2[simu,i]=path_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]
    path_9_rg2[simu,i]=path_total_rg2[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]
    
  }
  
}




SSLY_1_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_2_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_3_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_4_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_5_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_6_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_7_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_8_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_9_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))


MALY_1_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
MALY_1_total_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
LE_1_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
LE_1_total_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))

path_1_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_2_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_3_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_4_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_5_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_6_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_7_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_8_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_9_rg3=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))



for (simu in 1:var_loop) {
  
  for (i in 1:nrow(data_for_use_base)) {
    
    SSLY_1_rg3[simu,i]=SSLY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]
    SSLY_2_rg3[simu,i]=SSLY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]
    SSLY_3_rg3[simu,i]=SSLY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]
    SSLY_4_rg3[simu,i]=SSLY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]
    SSLY_5_rg3[simu,i]=SSLY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]
    SSLY_6_rg3[simu,i]=SSLY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]
    SSLY_7_rg3[simu,i]=SSLY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]
    SSLY_8_rg3[simu,i]=SSLY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]
    SSLY_9_rg3[simu,i]=SSLY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]
    
    MALY_1_rg3[simu,i]=MALY_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    MALY_1_total_rg3[simu,i]=MALY_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    LE_1_rg3[simu,i]=LE_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    LE_1_total_rg3[simu,i]=LE_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    path_1_rg3[simu,i]=path_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]
    path_2_rg3[simu,i]=path_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]
    path_3_rg3[simu,i]=path_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]
    path_4_rg3[simu,i]=path_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]
    path_5_rg3[simu,i]=path_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]
    path_6_rg3[simu,i]=path_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]
    path_7_rg3[simu,i]=path_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]
    path_8_rg3[simu,i]=path_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]
    path_9_rg3[simu,i]=path_total_rg3[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]
    
  }
  
}




SSLY_1_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_2_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_3_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_4_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_5_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_6_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_7_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_8_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
SSLY_9_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))


MALY_1_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
MALY_1_total_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
LE_1_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
LE_1_total_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))

path_1_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_2_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_3_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_4_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_5_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_6_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_7_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_8_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))
path_9_rg4=matrix(NA, nrow=var_loop,ncol=nrow(data_for_use_base))



for (simu in 1:var_loop) {
  
  for (i in 1:nrow(data_for_use_base)) {
    
    SSLY_1_rg4[simu,i]=SSLY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]
    SSLY_2_rg4[simu,i]=SSLY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]
    SSLY_3_rg4[simu,i]=SSLY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]
    SSLY_4_rg4[simu,i]=SSLY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]
    SSLY_5_rg4[simu,i]=SSLY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]
    SSLY_6_rg4[simu,i]=SSLY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]
    SSLY_7_rg4[simu,i]=SSLY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]
    SSLY_8_rg4[simu,i]=SSLY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]
    SSLY_9_rg4[simu,i]=SSLY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]
    
    MALY_1_rg4[simu,i]=MALY_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    MALY_1_total_rg4[simu,i]=MALY_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    LE_1_rg4[simu,i]=LE_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    LE_1_total_rg4[simu,i]=LE_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]]
    
    path_1_rg4[simu,i]=path_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,1]
    path_2_rg4[simu,i]=path_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,2]
    path_3_rg4[simu,i]=path_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,3]
    path_4_rg4[simu,i]=path_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,4]
    path_5_rg4[simu,i]=path_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,5]
    path_6_rg4[simu,i]=path_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,6]
    path_7_rg4[simu,i]=path_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,7]
    path_8_rg4[simu,i]=path_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,8]
    path_9_rg4[simu,i]=path_total_rg4[[tm+(i-1)*tm+(simu-1)*tm*nrow(data_for_use_base)]][1,9]
    
  }
  
}

##data_for_use base

write.table(data_for_use_base,"./result/data_for_use_base.txt",row.names=T, col.names=T)

##regime 1

write.table(MALY_1_rg1,"./result/MALY_1_rg1.txt",row.names=T, col.names=T)

write.table(SSLY_1_rg1,"./result/SSLY_1_rg1.txt",row.names=T, col.names=T)
write.table(SSLY_2_rg1,"./result/SSLY_2_rg1.txt",row.names=T, col.names=T)
write.table(SSLY_3_rg1,"./result/SSLY_3_rg1.txt",row.names=T, col.names=T)
write.table(SSLY_4_rg1,"./result/SSLY_4_rg1.txt",row.names=T, col.names=T)
write.table(SSLY_5_rg1,"./result/SSLY_5_rg1.txt",row.names=T, col.names=T)
write.table(SSLY_6_rg1,"./result/SSLY_6_rg1.txt",row.names=T, col.names=T)
write.table(SSLY_7_rg1,"./result/SSLY_7_rg1.txt",row.names=T, col.names=T)
write.table(SSLY_8_rg1,"./result/SSLY_8_rg1.txt",row.names=T, col.names=T)
write.table(SSLY_9_rg1,"./result/SSLY_9_rg1.txt",row.names=T, col.names=T)

write.table(path_1_rg1,"./result/path_1_rg1.txt",row.names=T, col.names=T)
write.table(path_2_rg1,"./result/path_2_rg1.txt",row.names=T, col.names=T)
write.table(path_3_rg1,"./result/path_3_rg1.txt",row.names=T, col.names=T)
write.table(path_4_rg1,"./result/path_4_rg1.txt",row.names=T, col.names=T)
write.table(path_5_rg1,"./result/path_5_rg1.txt",row.names=T, col.names=T)
write.table(path_6_rg1,"./result/path_6_rg1.txt",row.names=T, col.names=T)
write.table(path_7_rg1,"./result/path_7_rg1.txt",row.names=T, col.names=T)
write.table(path_8_rg1,"./result/path_8_rg1.txt",row.names=T, col.names=T)
write.table(path_9_rg1,"./result/path_9_rg1.txt",row.names=T, col.names=T)

##regime 2

write.table(MALY_1_rg2,"./result/MALY_1_rg2.txt",row.names=T, col.names=T)

write.table(SSLY_1_rg2,"./result/SSLY_1_rg2.txt",row.names=T, col.names=T)
write.table(SSLY_2_rg2,"./result/SSLY_2_rg2.txt",row.names=T, col.names=T)
write.table(SSLY_3_rg2,"./result/SSLY_3_rg2.txt",row.names=T, col.names=T)
write.table(SSLY_4_rg2,"./result/SSLY_4_rg2.txt",row.names=T, col.names=T)
write.table(SSLY_5_rg2,"./result/SSLY_5_rg2.txt",row.names=T, col.names=T)
write.table(SSLY_6_rg2,"./result/SSLY_6_rg2.txt",row.names=T, col.names=T)
write.table(SSLY_7_rg2,"./result/SSLY_7_rg2.txt",row.names=T, col.names=T)
write.table(SSLY_8_rg2,"./result/SSLY_8_rg2.txt",row.names=T, col.names=T)
write.table(SSLY_9_rg2,"./result/SSLY_9_rg2.txt",row.names=T, col.names=T)

write.table(path_1_rg2,"./result/path_1_rg2.txt",row.names=T, col.names=T)
write.table(path_2_rg2,"./result/path_2_rg2.txt",row.names=T, col.names=T)
write.table(path_3_rg2,"./result/path_3_rg2.txt",row.names=T, col.names=T)
write.table(path_4_rg2,"./result/path_4_rg2.txt",row.names=T, col.names=T)
write.table(path_5_rg2,"./result/path_5_rg2.txt",row.names=T, col.names=T)
write.table(path_6_rg2,"./result/path_6_rg2.txt",row.names=T, col.names=T)
write.table(path_7_rg2,"./result/path_7_rg2.txt",row.names=T, col.names=T)
write.table(path_8_rg2,"./result/path_8_rg2.txt",row.names=T, col.names=T)
write.table(path_9_rg2,"./result/path_9_rg2.txt",row.names=T, col.names=T)

##regime 3

write.table(MALY_1_rg3,"./result/MALY_1_rg3.txt",row.names=T, col.names=T)

write.table(SSLY_1_rg3,"./result/SSLY_1_rg3.txt",row.names=T, col.names=T)
write.table(SSLY_2_rg3,"./result/SSLY_2_rg3.txt",row.names=T, col.names=T)
write.table(SSLY_3_rg3,"./result/SSLY_3_rg3.txt",row.names=T, col.names=T)
write.table(SSLY_4_rg3,"./result/SSLY_4_rg3.txt",row.names=T, col.names=T)
write.table(SSLY_5_rg3,"./result/SSLY_5_rg3.txt",row.names=T, col.names=T)
write.table(SSLY_6_rg3,"./result/SSLY_6_rg3.txt",row.names=T, col.names=T)
write.table(SSLY_7_rg3,"./result/SSLY_7_rg3.txt",row.names=T, col.names=T)
write.table(SSLY_8_rg3,"./result/SSLY_8_rg3.txt",row.names=T, col.names=T)
write.table(SSLY_9_rg3,"./result/SSLY_9_rg3.txt",row.names=T, col.names=T)

write.table(path_1_rg3,"./result/path_1_rg3.txt",row.names=T, col.names=T)
write.table(path_2_rg3,"./result/path_2_rg3.txt",row.names=T, col.names=T)
write.table(path_3_rg3,"./result/path_3_rg3.txt",row.names=T, col.names=T)
write.table(path_4_rg3,"./result/path_4_rg3.txt",row.names=T, col.names=T)
write.table(path_5_rg3,"./result/path_5_rg3.txt",row.names=T, col.names=T)
write.table(path_6_rg3,"./result/path_6_rg3.txt",row.names=T, col.names=T)
write.table(path_7_rg3,"./result/path_7_rg3.txt",row.names=T, col.names=T)
write.table(path_8_rg3,"./result/path_8_rg3.txt",row.names=T, col.names=T)
write.table(path_9_rg3,"./result/path_9_rg3.txt",row.names=T, col.names=T)

##regime 4

write.table(MALY_1_rg4,"./result/MALY_1_rg4.txt",row.names=T, col.names=T)

write.table(SSLY_1_rg4,"./result/SSLY_1_rg4.txt",row.names=T, col.names=T)
write.table(SSLY_2_rg4,"./result/SSLY_2_rg4.txt",row.names=T, col.names=T)
write.table(SSLY_3_rg4,"./result/SSLY_3_rg4.txt",row.names=T, col.names=T)
write.table(SSLY_4_rg4,"./result/SSLY_4_rg4.txt",row.names=T, col.names=T)
write.table(SSLY_5_rg4,"./result/SSLY_5_rg4.txt",row.names=T, col.names=T)
write.table(SSLY_6_rg4,"./result/SSLY_6_rg4.txt",row.names=T, col.names=T)
write.table(SSLY_7_rg4,"./result/SSLY_7_rg4.txt",row.names=T, col.names=T)
write.table(SSLY_8_rg4,"./result/SSLY_8_rg4.txt",row.names=T, col.names=T)
write.table(SSLY_9_rg4,"./result/SSLY_9_rg4.txt",row.names=T, col.names=T)

write.table(path_1_rg4,"./result/path_1_rg4.txt",row.names=T, col.names=T)
write.table(path_2_rg4,"./result/path_2_rg4.txt",row.names=T, col.names=T)
write.table(path_3_rg4,"./result/path_3_rg4.txt",row.names=T, col.names=T)
write.table(path_4_rg4,"./result/path_4_rg4.txt",row.names=T, col.names=T)
write.table(path_5_rg4,"./result/path_5_rg4.txt",row.names=T, col.names=T)
write.table(path_6_rg4,"./result/path_6_rg4.txt",row.names=T, col.names=T)
write.table(path_7_rg4,"./result/path_7_rg4.txt",row.names=T, col.names=T)
write.table(path_8_rg4,"./result/path_8_rg4.txt",row.names=T, col.names=T)
write.table(path_9_rg4,"./result/path_9_rg4.txt",row.names=T, col.names=T)

