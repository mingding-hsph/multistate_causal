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


