var_loop=3    ##bootstrap loops 100


setwd("./")

data_for_use_base<-read.table("./data_for_use_base.txt", header=T)

##regime 1

MALY_1_rg1<-read.table("./MALY_1_rg1.txt", header=T)

SSLY_1_rg1<-read.table("./SSLY_1_rg1.txt", header=T)
SSLY_2_rg1<-read.table("./SSLY_2_rg1.txt", header=T)
SSLY_3_rg1<-read.table("./SSLY_3_rg1.txt", header=T)
SSLY_4_rg1<-read.table("./SSLY_4_rg1.txt", header=T)
SSLY_5_rg1<-read.table("./SSLY_5_rg1.txt", header=T)
SSLY_6_rg1<-read.table("./SSLY_6_rg1.txt", header=T)
SSLY_7_rg1<-read.table("./SSLY_7_rg1.txt", header=T)
SSLY_8_rg1<-read.table("./SSLY_8_rg1.txt", header=T)
SSLY_9_rg1<-read.table("./SSLY_9_rg1.txt", header=T)

path_1_rg1<-read.table("./path_1_rg1.txt", header=T)
path_2_rg1<-read.table("./path_2_rg1.txt", header=T)
path_3_rg1<-read.table("./path_3_rg1.txt", header=T)
path_4_rg1<-read.table("./path_4_rg1.txt", header=T)
path_5_rg1<-read.table("./path_5_rg1.txt", header=T)
path_6_rg1<-read.table("./path_6_rg1.txt", header=T)
path_7_rg1<-read.table("./path_7_rg1.txt", header=T)
path_8_rg1<-read.table("./path_8_rg1.txt", header=T)
path_9_rg1<-read.table("./path_9_rg1.txt", header=T)

##regime 2

MALY_1_rg2<-read.table("./MALY_1_rg2.txt", header=T)

SSLY_1_rg2<-read.table("./SSLY_1_rg2.txt", header=T)
SSLY_2_rg2<-read.table("./SSLY_2_rg2.txt", header=T)
SSLY_3_rg2<-read.table("./SSLY_3_rg2.txt", header=T)
SSLY_4_rg2<-read.table("./SSLY_4_rg2.txt", header=T)
SSLY_5_rg2<-read.table("./SSLY_5_rg2.txt", header=T)
SSLY_6_rg2<-read.table("./SSLY_6_rg2.txt", header=T)
SSLY_7_rg2<-read.table("./SSLY_7_rg2.txt", header=T)
SSLY_8_rg2<-read.table("./SSLY_8_rg2.txt", header=T)
SSLY_9_rg2<-read.table("./SSLY_9_rg2.txt", header=T)

path_1_rg2<-read.table("./path_1_rg2.txt", header=T)
path_2_rg2<-read.table("./path_2_rg2.txt", header=T)
path_3_rg2<-read.table("./path_3_rg2.txt", header=T)
path_4_rg2<-read.table("./path_4_rg2.txt", header=T)
path_5_rg2<-read.table("./path_5_rg2.txt", header=T)
path_6_rg2<-read.table("./path_6_rg2.txt", header=T)
path_7_rg2<-read.table("./path_7_rg2.txt", header=T)
path_8_rg2<-read.table("./path_8_rg2.txt", header=T)
path_9_rg2<-read.table("./path_9_rg2.txt", header=T)


##regime 3

MALY_1_rg3<-read.table("./MALY_1_rg3.txt", header=T)

SSLY_1_rg3<-read.table("./SSLY_1_rg3.txt", header=T)
SSLY_2_rg3<-read.table("./SSLY_2_rg3.txt", header=T)
SSLY_3_rg3<-read.table("./SSLY_3_rg3.txt", header=T)
SSLY_4_rg3<-read.table("./SSLY_4_rg3.txt", header=T)
SSLY_5_rg3<-read.table("./SSLY_5_rg3.txt", header=T)
SSLY_6_rg3<-read.table("./SSLY_6_rg3.txt", header=T)
SSLY_7_rg3<-read.table("./SSLY_7_rg3.txt", header=T)
SSLY_8_rg3<-read.table("./SSLY_8_rg3.txt", header=T)
SSLY_9_rg3<-read.table("./SSLY_9_rg3.txt", header=T)

path_1_rg3<-read.table("./path_1_rg3.txt", header=T)
path_2_rg3<-read.table("./path_2_rg3.txt", header=T)
path_3_rg3<-read.table("./path_3_rg3.txt", header=T)
path_4_rg3<-read.table("./path_4_rg3.txt", header=T)
path_5_rg3<-read.table("./path_5_rg3.txt", header=T)
path_6_rg3<-read.table("./path_6_rg3.txt", header=T)
path_7_rg3<-read.table("./path_7_rg3.txt", header=T)
path_8_rg3<-read.table("./path_8_rg3.txt", header=T)
path_9_rg3<-read.table("./path_9_rg3.txt", header=T)

##regime 4

MALY_1_rg4<-read.table("./MALY_1_rg4.txt", header=T)

SSLY_1_rg4<-read.table("./SSLY_1_rg4.txt", header=T)
SSLY_2_rg4<-read.table("./SSLY_2_rg4.txt", header=T)
SSLY_3_rg4<-read.table("./SSLY_3_rg4.txt", header=T)
SSLY_4_rg4<-read.table("./SSLY_4_rg4.txt", header=T)
SSLY_5_rg4<-read.table("./SSLY_5_rg4.txt", header=T)
SSLY_6_rg4<-read.table("./SSLY_6_rg4.txt", header=T)
SSLY_7_rg4<-read.table("./SSLY_7_rg4.txt", header=T)
SSLY_8_rg4<-read.table("./SSLY_8_rg4.txt", header=T)
SSLY_9_rg4<-read.table("./SSLY_9_rg4.txt", header=T)

path_1_rg4<-read.table("./path_1_rg4.txt", header=T)
path_2_rg4<-read.table("./path_2_rg4.txt", header=T)
path_3_rg4<-read.table("./path_3_rg4.txt", header=T)
path_4_rg4<-read.table("./path_4_rg4.txt", header=T)
path_5_rg4<-read.table("./path_5_rg4.txt", header=T)
path_6_rg4<-read.table("./path_6_rg4.txt", header=T)
path_7_rg4<-read.table("./path_7_rg4.txt", header=T)
path_8_rg4<-read.table("./path_8_rg4.txt", header=T)
path_9_rg4<-read.table("./path_9_rg4.txt", header=T)


###############################################
########################MALY###################
###############################################


MALY_1_pop_rg1=data.frame(y=unlist(data.frame(MALY_1_rg1)))
MALY_1_pop_rg2=data.frame(y=unlist(data.frame(MALY_1_rg2)))
MALY_1_pop_rg3=data.frame(y=unlist(data.frame(MALY_1_rg3)))
MALY_1_pop_rg4=data.frame(y=unlist(data.frame(MALY_1_rg4)))

###difference in MALY compare regimes 2, 3, 4 to regime 1

MALY_rg1_2 <- data.frame(y=unlist(data.frame(MALY_1_rg2 - MALY_1_rg1)))
MALY_rg1_3 <- data.frame(y=unlist(data.frame(MALY_1_rg3 - MALY_1_rg1)))
MALY_rg1_4 <- data.frame(y=unlist(data.frame(MALY_1_rg4 - MALY_1_rg1)))

##95% CI

MALY_final_rg1=quantile(MALY_1_pop_rg1[,1], probs = c(0.025, 0.5, 0.975))
MALY_final_rg2=quantile(MALY_1_pop_rg2[,1], probs = c(0.025, 0.5, 0.975))
MALY_final_rg3=quantile(MALY_1_pop_rg3[,1], probs = c(0.025, 0.5, 0.975))
MALY_final_rg4=quantile(MALY_1_pop_rg4[,1], probs = c(0.025, 0.5, 0.975))

MALY_diff_rg12=quantile(MALY_rg1_2[,1], probs = c(0.025, 0.5, 0.975))
MALY_diff_rg13=quantile(MALY_rg1_3[,1], probs = c(0.025, 0.5, 0.975))
MALY_diff_rg14=quantile(MALY_rg1_4[,1], probs = c(0.025, 0.5, 0.975))

##output

MALY_table<-rbind(MALY_final_rg1, MALY_final_rg2, MALY_final_rg3, MALY_final_rg4, MALY_diff_rg12, MALY_diff_rg13, MALY_diff_rg14)

write.table(MALY_table,"z.summary_MALY.txt")


###############################################
########################SSLY###################
###############################################

##exclude 0 value, as 0 indicates participants never stay in the state
##the reason is that some people started from the healthy state and others started from at-risk state

SSLY_1_rg1[SSLY_1_rg1== 0] <- NA
SSLY_2_rg1[SSLY_2_rg1== 0] <- NA
SSLY_3_rg1[SSLY_3_rg1== 0] <- NA
SSLY_4_rg1[SSLY_4_rg1== 0] <- NA
SSLY_5_rg1[SSLY_5_rg1== 0] <- NA
SSLY_6_rg1[SSLY_6_rg1== 0] <- NA
SSLY_7_rg1[SSLY_7_rg1== 0] <- NA
SSLY_8_rg1[SSLY_8_rg1== 0] <- NA
SSLY_9_rg1[SSLY_9_rg1== 0] <- NA


SSLY_1_pop_rg1=data.frame(y=unlist(data.frame(SSLY_1_rg1)))
SSLY_2_pop_rg1=data.frame(y=unlist(data.frame(SSLY_2_rg1))) 
SSLY_3_pop_rg1=data.frame(y=unlist(data.frame(SSLY_3_rg1)))  
SSLY_4_pop_rg1=data.frame(y=unlist(data.frame(SSLY_4_rg1)))  
SSLY_5_pop_rg1=data.frame(y=unlist(data.frame(SSLY_5_rg1)))  
SSLY_6_pop_rg1=data.frame(y=unlist(data.frame(SSLY_6_rg1)))  
SSLY_7_pop_rg1=data.frame(y=unlist(data.frame(SSLY_7_rg1)))  
SSLY_8_pop_rg1=data.frame(y=unlist(data.frame(SSLY_8_rg1)))  
SSLY_9_pop_rg1=data.frame(y=unlist(data.frame(SSLY_9_rg1)))  


SSLY_1_final_rg1 =quantile(SSLY_1_pop_rg1[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_2_final_rg1 =quantile(SSLY_2_pop_rg1[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_3_final_rg1 =quantile(SSLY_3_pop_rg1[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_4_final_rg1 =quantile(SSLY_4_pop_rg1[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_5_final_rg1 =quantile(SSLY_5_pop_rg1[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_6_final_rg1 =quantile(SSLY_6_pop_rg1[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_7_final_rg1 =quantile(SSLY_7_pop_rg1[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_8_final_rg1 =quantile(SSLY_8_pop_rg1[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_9_final_rg1 =quantile(SSLY_9_pop_rg1[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)


SSLY_1_rg2[SSLY_1_rg2== 0] <- NA
SSLY_2_rg2[SSLY_2_rg2== 0] <- NA
SSLY_3_rg2[SSLY_3_rg2== 0] <- NA
SSLY_4_rg2[SSLY_4_rg2== 0] <- NA
SSLY_5_rg2[SSLY_5_rg2== 0] <- NA
SSLY_6_rg2[SSLY_6_rg2== 0] <- NA
SSLY_7_rg2[SSLY_7_rg2== 0] <- NA
SSLY_8_rg2[SSLY_8_rg2== 0] <- NA
SSLY_9_rg2[SSLY_9_rg2== 0] <- NA


SSLY_1_pop_rg2=data.frame(y=unlist(data.frame(SSLY_1_rg2)))
SSLY_2_pop_rg2=data.frame(y=unlist(data.frame(SSLY_2_rg2))) 
SSLY_3_pop_rg2=data.frame(y=unlist(data.frame(SSLY_3_rg2)))  
SSLY_4_pop_rg2=data.frame(y=unlist(data.frame(SSLY_4_rg2)))  
SSLY_5_pop_rg2=data.frame(y=unlist(data.frame(SSLY_5_rg2)))  
SSLY_6_pop_rg2=data.frame(y=unlist(data.frame(SSLY_6_rg2)))  
SSLY_7_pop_rg2=data.frame(y=unlist(data.frame(SSLY_7_rg2)))  
SSLY_8_pop_rg2=data.frame(y=unlist(data.frame(SSLY_8_rg2)))  
SSLY_9_pop_rg2=data.frame(y=unlist(data.frame(SSLY_9_rg2)))  


SSLY_1_final_rg2 =quantile(SSLY_1_pop_rg2[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_2_final_rg2 =quantile(SSLY_2_pop_rg2[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_3_final_rg2 =quantile(SSLY_3_pop_rg2[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_4_final_rg2 =quantile(SSLY_4_pop_rg2[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_5_final_rg2 =quantile(SSLY_5_pop_rg2[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_6_final_rg2 =quantile(SSLY_6_pop_rg2[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_7_final_rg2 =quantile(SSLY_7_pop_rg2[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_8_final_rg2 =quantile(SSLY_8_pop_rg2[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_9_final_rg2 =quantile(SSLY_9_pop_rg2[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)


SSLY_1_rg3[SSLY_1_rg3== 0] <- NA
SSLY_2_rg3[SSLY_2_rg3== 0] <- NA
SSLY_3_rg3[SSLY_3_rg3== 0] <- NA
SSLY_4_rg3[SSLY_4_rg3== 0] <- NA
SSLY_5_rg3[SSLY_5_rg3== 0] <- NA
SSLY_6_rg3[SSLY_6_rg3== 0] <- NA
SSLY_7_rg3[SSLY_7_rg3== 0] <- NA
SSLY_8_rg3[SSLY_8_rg3== 0] <- NA
SSLY_9_rg3[SSLY_9_rg3== 0] <- NA


SSLY_1_pop_rg3=data.frame(y=unlist(data.frame(SSLY_1_rg3)))
SSLY_2_pop_rg3=data.frame(y=unlist(data.frame(SSLY_2_rg3))) 
SSLY_3_pop_rg3=data.frame(y=unlist(data.frame(SSLY_3_rg3)))  
SSLY_4_pop_rg3=data.frame(y=unlist(data.frame(SSLY_4_rg3)))  
SSLY_5_pop_rg3=data.frame(y=unlist(data.frame(SSLY_5_rg3)))  
SSLY_6_pop_rg3=data.frame(y=unlist(data.frame(SSLY_6_rg3)))  
SSLY_7_pop_rg3=data.frame(y=unlist(data.frame(SSLY_7_rg3)))  
SSLY_8_pop_rg3=data.frame(y=unlist(data.frame(SSLY_8_rg3)))  
SSLY_9_pop_rg3=data.frame(y=unlist(data.frame(SSLY_9_rg3)))  


SSLY_1_final_rg3 =quantile(SSLY_1_pop_rg3[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_2_final_rg3 =quantile(SSLY_2_pop_rg3[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_3_final_rg3 =quantile(SSLY_3_pop_rg3[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_4_final_rg3 =quantile(SSLY_4_pop_rg3[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_5_final_rg3 =quantile(SSLY_5_pop_rg3[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_6_final_rg3 =quantile(SSLY_6_pop_rg3[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_7_final_rg3 =quantile(SSLY_7_pop_rg3[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_8_final_rg3 =quantile(SSLY_8_pop_rg3[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_9_final_rg3 =quantile(SSLY_9_pop_rg3[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)



SSLY_1_rg4[SSLY_1_rg4== 0] <- NA
SSLY_2_rg4[SSLY_2_rg4== 0] <- NA
SSLY_3_rg4[SSLY_3_rg4== 0] <- NA
SSLY_4_rg4[SSLY_4_rg4== 0] <- NA
SSLY_5_rg4[SSLY_5_rg4== 0] <- NA
SSLY_6_rg4[SSLY_6_rg4== 0] <- NA
SSLY_7_rg4[SSLY_7_rg4== 0] <- NA
SSLY_8_rg4[SSLY_8_rg4== 0] <- NA
SSLY_9_rg4[SSLY_9_rg4== 0] <- NA


SSLY_1_pop_rg4=data.frame(y=unlist(data.frame(SSLY_1_rg4)))
SSLY_2_pop_rg4=data.frame(y=unlist(data.frame(SSLY_2_rg4))) 
SSLY_3_pop_rg4=data.frame(y=unlist(data.frame(SSLY_3_rg4)))  
SSLY_4_pop_rg4=data.frame(y=unlist(data.frame(SSLY_4_rg4)))  
SSLY_5_pop_rg4=data.frame(y=unlist(data.frame(SSLY_5_rg4)))  
SSLY_6_pop_rg4=data.frame(y=unlist(data.frame(SSLY_6_rg4)))  
SSLY_7_pop_rg4=data.frame(y=unlist(data.frame(SSLY_7_rg4)))  
SSLY_8_pop_rg4=data.frame(y=unlist(data.frame(SSLY_8_rg4)))  
SSLY_9_pop_rg4=data.frame(y=unlist(data.frame(SSLY_9_rg4)))  


SSLY_1_final_rg4 =quantile(SSLY_1_pop_rg4[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_2_final_rg4 =quantile(SSLY_2_pop_rg4[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_3_final_rg4 =quantile(SSLY_3_pop_rg4[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_4_final_rg4 =quantile(SSLY_4_pop_rg4[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_5_final_rg4 =quantile(SSLY_5_pop_rg4[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_6_final_rg4 =quantile(SSLY_6_pop_rg4[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_7_final_rg4 =quantile(SSLY_7_pop_rg4[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_8_final_rg4 =quantile(SSLY_8_pop_rg4[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)
SSLY_9_final_rg4 =quantile(SSLY_9_pop_rg4[,1], probs = c(0.025, 0.5, 0.975), na.rm=T)


SSLY_table=rbind(

SSLY_1_final_rg1,
SSLY_2_final_rg1,
SSLY_3_final_rg1,
SSLY_4_final_rg1,
SSLY_5_final_rg1,
SSLY_6_final_rg1,
SSLY_7_final_rg1,
SSLY_8_final_rg1,

SSLY_1_final_rg2,
SSLY_2_final_rg2,
SSLY_3_final_rg2,
SSLY_4_final_rg2,
SSLY_5_final_rg2,
SSLY_6_final_rg2,
SSLY_7_final_rg2,
SSLY_8_final_rg2,

SSLY_1_final_rg3,
SSLY_2_final_rg3,
SSLY_3_final_rg3,
SSLY_4_final_rg3,
SSLY_5_final_rg3,
SSLY_6_final_rg3,
SSLY_7_final_rg3,
SSLY_8_final_rg3,

SSLY_1_final_rg4,
SSLY_2_final_rg4,
SSLY_3_final_rg4,
SSLY_4_final_rg4,
SSLY_5_final_rg4,
SSLY_6_final_rg4,
SSLY_7_final_rg4,
SSLY_8_final_rg4)

write.table(SSLY_table,"z.summary_SSLY.txt")


###############################################
################disease path###################
###############################################

##disease path by baseline status
##as people started from baseline or at-risk state

data_for_use_path_rg1=cbind(t(path_1_rg1), t(path_2_rg1), t(path_3_rg1), t(path_4_rg1), 
t(path_5_rg1), t(path_6_rg1), t(path_7_rg1), t(path_8_rg1), t(path_9_rg1), data_for_use_base)


data_for_use_path_healthy_rg1=data_for_use_path_rg1[which(data_for_use_path_rg1$state_0=="healthy"),]

data_for_use_path_risk_rg1=data_for_use_path_rg1[which(data_for_use_path_rg1$state_0=="risk"),]


####estimate the probabilities of transition through disease paths

path_1_pop_healthy_rg1=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg1[,(1:var_loop)])))  
path_2_pop_healthy_rg1=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg1[,((1*var_loop+1):(2*var_loop))])))  
path_3_pop_healthy_rg1=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg1[,((2*var_loop+1):(3*var_loop))])))   
path_4_pop_healthy_rg1=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg1[,((3*var_loop+1):(4*var_loop))])))  
path_5_pop_healthy_rg1=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg1[,((4*var_loop+1):(5*var_loop))])))   
path_6_pop_healthy_rg1=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg1[,((5*var_loop+1):(6*var_loop))])))  
path_7_pop_healthy_rg1=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg1[,((6*var_loop+1):(7*var_loop))])))  
path_8_pop_healthy_rg1=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg1[,((7*var_loop+1):(8*var_loop))])))  
path_9_pop_healthy_rg1=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg1[,((8*var_loop+1):(9*var_loop))])))  

path_1_pop_risk_rg1=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg1[,(1:var_loop)])))  
path_2_pop_risk_rg1=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg1[,((1*var_loop+1):(2*var_loop))])))  
path_3_pop_risk_rg1=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg1[,((2*var_loop+1):(3*var_loop))])))   
path_4_pop_risk_rg1=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg1[,((3*var_loop+1):(4*var_loop))])))  
path_5_pop_risk_rg1=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg1[,((4*var_loop+1):(5*var_loop))])))   
path_6_pop_risk_rg1=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg1[,((5*var_loop+1):(6*var_loop))])))  
path_7_pop_risk_rg1=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg1[,((6*var_loop+1):(7*var_loop))])))  
path_8_pop_risk_rg1=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg1[,((7*var_loop+1):(8*var_loop))])))  
path_9_pop_risk_rg1=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg1[,((8*var_loop+1):(9*var_loop))])))  


path_1_final_healthy_rg1=quantile(path_1_pop_healthy_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_2_final_healthy_rg1=quantile(path_2_pop_healthy_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_3_final_healthy_rg1=quantile(path_3_pop_healthy_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_4_final_healthy_rg1=quantile(path_4_pop_healthy_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_5_final_healthy_rg1=quantile(path_5_pop_healthy_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_6_final_healthy_rg1=quantile(path_6_pop_healthy_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_7_final_healthy_rg1=quantile(path_7_pop_healthy_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_8_final_healthy_rg1=quantile(path_8_pop_healthy_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_9_final_healthy_rg1=quantile(path_9_pop_healthy_rg1[,1], probs = c(0.025, 0.5, 0.975))

path_1_final_risk_rg1=quantile(path_1_pop_risk_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_2_final_risk_rg1=quantile(path_2_pop_risk_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_3_final_risk_rg1=quantile(path_3_pop_risk_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_4_final_risk_rg1=quantile(path_4_pop_risk_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_5_final_risk_rg1=quantile(path_5_pop_risk_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_6_final_risk_rg1=quantile(path_6_pop_risk_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_7_final_risk_rg1=quantile(path_7_pop_risk_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_8_final_risk_rg1=quantile(path_8_pop_risk_rg1[,1], probs = c(0.025, 0.5, 0.975))
path_9_final_risk_rg1=quantile(path_9_pop_risk_rg1[,1], probs = c(0.025, 0.5, 0.975))


data_for_use_path_rg2=cbind(t(path_1_rg2), t(path_2_rg2), t(path_3_rg2), t(path_4_rg2), 
t(path_5_rg2), t(path_6_rg2), t(path_7_rg2), t(path_8_rg2), t(path_9_rg2), data_for_use_base)


data_for_use_path_healthy_rg2=data_for_use_path_rg2[which(data_for_use_path_rg2$state_0=="healthy"),]

data_for_use_path_risk_rg2=data_for_use_path_rg2[which(data_for_use_path_rg2$state_0=="risk"),]

path_1_pop_healthy_rg2=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg2[,(1:var_loop)])))  
path_2_pop_healthy_rg2=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg2[,((1*var_loop+1):(2*var_loop))])))  
path_3_pop_healthy_rg2=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg2[,((2*var_loop+1):(3*var_loop))])))   
path_4_pop_healthy_rg2=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg2[,((3*var_loop+1):(4*var_loop))])))  
path_5_pop_healthy_rg2=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg2[,((4*var_loop+1):(5*var_loop))])))   
path_6_pop_healthy_rg2=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg2[,((5*var_loop+1):(6*var_loop))])))  
path_7_pop_healthy_rg2=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg2[,((6*var_loop+1):(7*var_loop))])))  
path_8_pop_healthy_rg2=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg2[,((7*var_loop+1):(8*var_loop))])))  
path_9_pop_healthy_rg2=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg2[,((8*var_loop+1):(9*var_loop))])))  

path_1_pop_risk_rg2=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg2[,(1:var_loop)])))  
path_2_pop_risk_rg2=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg2[,((1*var_loop+1):(2*var_loop))])))  
path_3_pop_risk_rg2=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg2[,((2*var_loop+1):(3*var_loop))])))   
path_4_pop_risk_rg2=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg2[,((3*var_loop+1):(4*var_loop))])))  
path_5_pop_risk_rg2=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg2[,((4*var_loop+1):(5*var_loop))])))   
path_6_pop_risk_rg2=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg2[,((5*var_loop+1):(6*var_loop))])))  
path_7_pop_risk_rg2=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg2[,((6*var_loop+1):(7*var_loop))])))  
path_8_pop_risk_rg2=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg2[,((7*var_loop+1):(8*var_loop))])))  
path_9_pop_risk_rg2=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg2[,((8*var_loop+1):(9*var_loop))])))  


path_1_final_healthy_rg2=quantile(path_1_pop_healthy_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_2_final_healthy_rg2=quantile(path_2_pop_healthy_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_3_final_healthy_rg2=quantile(path_3_pop_healthy_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_4_final_healthy_rg2=quantile(path_4_pop_healthy_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_5_final_healthy_rg2=quantile(path_5_pop_healthy_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_6_final_healthy_rg2=quantile(path_6_pop_healthy_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_7_final_healthy_rg2=quantile(path_7_pop_healthy_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_8_final_healthy_rg2=quantile(path_8_pop_healthy_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_9_final_healthy_rg2=quantile(path_9_pop_healthy_rg2[,1], probs = c(0.025, 0.5, 0.975))

path_1_final_risk_rg2=quantile(path_1_pop_risk_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_2_final_risk_rg2=quantile(path_2_pop_risk_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_3_final_risk_rg2=quantile(path_3_pop_risk_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_4_final_risk_rg2=quantile(path_4_pop_risk_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_5_final_risk_rg2=quantile(path_5_pop_risk_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_6_final_risk_rg2=quantile(path_6_pop_risk_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_7_final_risk_rg2=quantile(path_7_pop_risk_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_8_final_risk_rg2=quantile(path_8_pop_risk_rg2[,1], probs = c(0.025, 0.5, 0.975))
path_9_final_risk_rg2=quantile(path_9_pop_risk_rg2[,1], probs = c(0.025, 0.5, 0.975))


data_for_use_path_rg3=cbind(t(path_1_rg3), t(path_2_rg3), t(path_3_rg3), t(path_4_rg3), 
t(path_5_rg3), t(path_6_rg3), t(path_7_rg3), t(path_8_rg3), t(path_9_rg3), data_for_use_base)


data_for_use_path_healthy_rg3=data_for_use_path_rg3[which(data_for_use_path_rg3$state_0=="healthy"),]

data_for_use_path_risk_rg3=data_for_use_path_rg3[which(data_for_use_path_rg3$state_0=="risk"),]

path_1_pop_healthy_rg3=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg3[,(1:var_loop)])))  
path_2_pop_healthy_rg3=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg3[,((1*var_loop+1):(2*var_loop))])))  
path_3_pop_healthy_rg3=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg3[,((2*var_loop+1):(3*var_loop))])))   
path_4_pop_healthy_rg3=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg3[,((3*var_loop+1):(4*var_loop))])))  
path_5_pop_healthy_rg3=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg3[,((4*var_loop+1):(5*var_loop))])))   
path_6_pop_healthy_rg3=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg3[,((5*var_loop+1):(6*var_loop))])))  
path_7_pop_healthy_rg3=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg3[,((6*var_loop+1):(7*var_loop))])))  
path_8_pop_healthy_rg3=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg3[,((7*var_loop+1):(8*var_loop))])))  
path_9_pop_healthy_rg3=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg3[,((8*var_loop+1):(9*var_loop))])))  

path_1_pop_risk_rg3=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg3[,(1:var_loop)])))  
path_2_pop_risk_rg3=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg3[,((1*var_loop+1):(2*var_loop))])))  
path_3_pop_risk_rg3=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg3[,((2*var_loop+1):(3*var_loop))])))   
path_4_pop_risk_rg3=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg3[,((3*var_loop+1):(4*var_loop))])))  
path_5_pop_risk_rg3=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg3[,((4*var_loop+1):(5*var_loop))])))   
path_6_pop_risk_rg3=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg3[,((5*var_loop+1):(6*var_loop))])))  
path_7_pop_risk_rg3=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg3[,((6*var_loop+1):(7*var_loop))])))  
path_8_pop_risk_rg3=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg3[,((7*var_loop+1):(8*var_loop))])))  
path_9_pop_risk_rg3=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg3[,((8*var_loop+1):(9*var_loop))])))  


path_1_final_healthy_rg3=quantile(path_1_pop_healthy_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_2_final_healthy_rg3=quantile(path_2_pop_healthy_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_3_final_healthy_rg3=quantile(path_3_pop_healthy_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_4_final_healthy_rg3=quantile(path_4_pop_healthy_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_5_final_healthy_rg3=quantile(path_5_pop_healthy_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_6_final_healthy_rg3=quantile(path_6_pop_healthy_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_7_final_healthy_rg3=quantile(path_7_pop_healthy_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_8_final_healthy_rg3=quantile(path_8_pop_healthy_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_9_final_healthy_rg3=quantile(path_9_pop_healthy_rg3[,1], probs = c(0.025, 0.5, 0.975))

path_1_final_risk_rg3=quantile(path_1_pop_risk_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_2_final_risk_rg3=quantile(path_2_pop_risk_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_3_final_risk_rg3=quantile(path_3_pop_risk_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_4_final_risk_rg3=quantile(path_4_pop_risk_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_5_final_risk_rg3=quantile(path_5_pop_risk_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_6_final_risk_rg3=quantile(path_6_pop_risk_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_7_final_risk_rg3=quantile(path_7_pop_risk_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_8_final_risk_rg3=quantile(path_8_pop_risk_rg3[,1], probs = c(0.025, 0.5, 0.975))
path_9_final_risk_rg3=quantile(path_9_pop_risk_rg3[,1], probs = c(0.025, 0.5, 0.975))


##regime 4

data_for_use_path_rg4=cbind(t(path_1_rg4), t(path_2_rg4), t(path_3_rg4), t(path_4_rg4), 
t(path_5_rg4), t(path_6_rg4), t(path_7_rg4), t(path_8_rg4), t(path_9_rg4), data_for_use_base)

data_for_use_path_healthy_rg4=data_for_use_path_rg4[which(data_for_use_path_rg4$state_0=="healthy"),]

data_for_use_path_risk_rg4=data_for_use_path_rg4[which(data_for_use_path_rg4$state_0=="risk"),]

path_1_pop_healthy_rg4=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg4[,(1:var_loop)])))  
path_2_pop_healthy_rg4=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg4[,((1*var_loop+1):(2*var_loop))])))  
path_3_pop_healthy_rg4=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg4[,((2*var_loop+1):(3*var_loop))])))   
path_4_pop_healthy_rg4=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg4[,((3*var_loop+1):(4*var_loop))])))  
path_5_pop_healthy_rg4=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg4[,((4*var_loop+1):(5*var_loop))])))   
path_6_pop_healthy_rg4=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg4[,((5*var_loop+1):(6*var_loop))])))  
path_7_pop_healthy_rg4=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg4[,((6*var_loop+1):(7*var_loop))])))  
path_8_pop_healthy_rg4=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg4[,((7*var_loop+1):(8*var_loop))])))  
path_9_pop_healthy_rg4=data.frame(y=unlist(data.frame(data_for_use_path_healthy_rg4[,((8*var_loop+1):(9*var_loop))])))  

path_1_pop_risk_rg4=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg4[,(1:var_loop)])))  
path_2_pop_risk_rg4=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg4[,((1*var_loop+1):(2*var_loop))])))  
path_3_pop_risk_rg4=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg4[,((2*var_loop+1):(3*var_loop))])))   
path_4_pop_risk_rg4=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg4[,((3*var_loop+1):(4*var_loop))])))  
path_5_pop_risk_rg4=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg4[,((4*var_loop+1):(5*var_loop))])))   
path_6_pop_risk_rg4=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg4[,((5*var_loop+1):(6*var_loop))])))  
path_7_pop_risk_rg4=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg4[,((6*var_loop+1):(7*var_loop))])))  
path_8_pop_risk_rg4=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg4[,((7*var_loop+1):(8*var_loop))])))  
path_9_pop_risk_rg4=data.frame(y=unlist(data.frame(data_for_use_path_risk_rg4[,((8*var_loop+1):(9*var_loop))])))  


path_1_final_healthy_rg4=quantile(path_1_pop_healthy_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_2_final_healthy_rg4=quantile(path_2_pop_healthy_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_3_final_healthy_rg4=quantile(path_3_pop_healthy_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_4_final_healthy_rg4=quantile(path_4_pop_healthy_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_5_final_healthy_rg4=quantile(path_5_pop_healthy_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_6_final_healthy_rg4=quantile(path_6_pop_healthy_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_7_final_healthy_rg4=quantile(path_7_pop_healthy_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_8_final_healthy_rg4=quantile(path_8_pop_healthy_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_9_final_healthy_rg4=quantile(path_9_pop_healthy_rg4[,1], probs = c(0.025, 0.5, 0.975))

path_1_final_risk_rg4=quantile(path_1_pop_risk_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_2_final_risk_rg4=quantile(path_2_pop_risk_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_3_final_risk_rg4=quantile(path_3_pop_risk_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_4_final_risk_rg4=quantile(path_4_pop_risk_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_5_final_risk_rg4=quantile(path_5_pop_risk_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_6_final_risk_rg4=quantile(path_6_pop_risk_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_7_final_risk_rg4=quantile(path_7_pop_risk_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_8_final_risk_rg4=quantile(path_8_pop_risk_rg4[,1], probs = c(0.025, 0.5, 0.975))
path_9_final_risk_rg4=quantile(path_9_pop_risk_rg4[,1], probs = c(0.025, 0.5, 0.975))


##combine tables

path_table=data.frame(cbind(
rbind(path_1_final_healthy_rg1,path_2_final_healthy_rg1,path_3_final_healthy_rg1,
path_4_final_healthy_rg1, path_5_final_healthy_rg1, path_6_final_healthy_rg1,
path_7_final_healthy_rg1, path_8_final_healthy_rg1, path_9_final_healthy_rg1),

rbind(path_1_final_risk_rg1,path_2_final_risk_rg1,path_3_final_risk_rg1,
path_4_final_risk_rg1, path_5_final_risk_rg1, path_6_final_risk_rg1,
path_7_final_risk_rg1, path_8_final_risk_rg1, path_9_final_risk_rg1),

rbind(path_1_final_healthy_rg2,path_2_final_healthy_rg2,path_3_final_healthy_rg2,
path_4_final_healthy_rg2, path_5_final_healthy_rg2, path_6_final_healthy_rg2,
path_7_final_healthy_rg2, path_8_final_healthy_rg2, path_9_final_healthy_rg2),

rbind(path_1_final_risk_rg2,path_2_final_risk_rg2,path_3_final_risk_rg2,
path_4_final_risk_rg2, path_5_final_risk_rg2, path_6_final_risk_rg2,
path_7_final_risk_rg2, path_8_final_risk_rg2, path_9_final_risk_rg2),

rbind(path_1_final_healthy_rg3,path_2_final_healthy_rg3,path_3_final_healthy_rg3,
path_4_final_healthy_rg3, path_5_final_healthy_rg3, path_6_final_healthy_rg3,
path_7_final_healthy_rg3, path_8_final_healthy_rg3, path_9_final_healthy_rg3),

rbind(path_1_final_risk_rg3,path_2_final_risk_rg3,path_3_final_risk_rg3,
path_4_final_risk_rg3, path_5_final_risk_rg3, path_6_final_risk_rg3,
path_7_final_risk_rg3, path_8_final_risk_rg3, path_9_final_risk_rg3),

rbind(path_1_final_healthy_rg4,path_2_final_healthy_rg4,path_3_final_healthy_rg4,
path_4_final_healthy_rg4, path_5_final_healthy_rg4, path_6_final_healthy_rg4,
path_7_final_healthy_rg4, path_8_final_healthy_rg4, path_9_final_healthy_rg4),

rbind(path_1_final_risk_rg4,path_2_final_risk_rg4,path_3_final_risk_rg4,
path_4_final_risk_rg4, path_5_final_risk_rg4, path_6_final_risk_rg4,
path_7_final_risk_rg4, path_8_final_risk_rg4, path_9_final_risk_rg4)
)
)

rownames(path_table)=c("S0→S4","S0→S1→S4","S0→S2→S4","S0→S1→S2→S4","S0→S3→S4",
                                   "S0→S1→S3→S4","S0→S2→S3→S4","S0→S1→S2→S3→S4", "S4")

colnames(path_table)=c(
"r1_healthy_ll",
"r1_healthy_median",
"r1_healthy_ul",
"r1_risk_ll",
"r1_risk_median",
"r1_risk_ul",

"r2_healthy_ll",
"r2_healthy_median",
"r2_healthy_ul",
"r2_risk_ll",
"r2_risk_median",
"r2_risk_ul",

"r3_healthy_ll",
"r3_healthy_median",
"r3_healthy_ul",
"r3_risk_ll",
"r3_risk_median",
"r3_risk_ul",

"r4_healthy_ll",
"r4_healthy_median",
"r4_healthy_ul",
"r4_risk_ll",
"r4_risk_median",
"r4_risk_ul")



##rescale

path_table_final=cbind(
path_table$r1_healthy_median,
path_table$r2_healthy_median,
path_table$r3_healthy_median,
path_table$r4_healthy_median,

path_table$r1_risk_median,
path_table$r2_risk_median,
path_table$r3_risk_median,
path_table$r4_risk_median)


rownames(path_table_final)=c("S0→S4","S0→S1→S4","S0→S2→S4","S0→S1→S2→S4","S0→S3→S4",
                                   "S0→S1→S3→S4","S0→S2→S3→S4","S0→S1→S2→S3→S4", "S4")

colnames(path_table_final)=c(
"r1_healthy",
"r2_healthy",
"r3_healthy",
"r4_healthy",

"r1_risk",
"r2_risk",
"r3_risk",
"r4_risk")


colSums(path_table_final)  

path_table_final= 100*path_table_final/colSums(path_table_final)

write.table(path_table_final,"z.summary_path.txt")

