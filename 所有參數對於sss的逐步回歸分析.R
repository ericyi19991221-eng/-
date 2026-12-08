install.packages("ISLR")
install.packages("leaps")
library(ISLR)
library(leaps)
library(minpack.lm)
library(dplyr)
data <- read.csv("C:/Users/USER/Desktop/師大/論文/颱風資料/暴風半徑與路徑分類/七級暴風半徑/暴風半徑的誤差與sss關係.csv")
View(data)
names(data)
data[,"error"] <- as.numeric(data[,"error"])           
data[,"sim.7km"] <- as.numeric(data[,"sim.7km"]) 
data[,"obs.7km"] <- as.numeric(data[,"obs.7km"]) 
#data<-na.omit(data)
data <- data[,-4]
#error <- data[,"error"]
#cte <- data[,"CTE"]
#ate <- data[,"ATE"]
#te <- data[,"TE"]
#s <- data[,"SSS"]
#r34 <- data[,"sim.7km"]
data$CTE <- -1*data$CTE
data$ATE <- -1*data$ATE
##########################################################################
t1<- data[73:80,]
t1<-rbind(t1,data[84:88,])
t1<-rbind(t1,data[193,])
type1<-rbind(t1,data[195:210,])

neg_data1 <- type1 %>% filter(error < 0)
pos_data1 <- type1 %>% filter(error >= 0)



te1 <- type1[,"TE"]
s1 <- type1[,"SSS"]
r341<- type1[,"sim.7km"]
error1 <- type1[,"error"]
cte <- type1[,"CTE"]
ate <- type1[,"ATE"]
##########################################################################
t2<- data[1:32,]
t2<-rbind(t2,data[58:64,])
t2<-rbind(t2,data[66:72,])
t2<-rbind(t2,data[139:144,])
t2<-rbind(t2,data[146:152,])
t2<-rbind(t2,data[179:184,])
type2<-rbind(t2,data[186:192,])

neg_data2 <- type2 %>% filter(error < 0)
pos_data2 <- type2 %>% filter(error >= 0)



te2 <- type2[,"TE"]
s2 <- type2[,"SSS"]
r342<- type2[,"sim.7km"]
error2 <- type2[,"error"]
cte2 <- type2[,"CTE"]
ate2 <- type2[,"ATE"]
##########################################################################
t3<- data[105:136,]
type3<-rbind(t3,data[153:160,])

neg_data3 <- type3 %>% filter(error < 0)
pos_data3 <- type3 %>% filter(error >= 0)





te3 <- type3[,"TE"]
s3 <- type3[,"SSS"]
r343<- type3[,"sim.7km"]
error3 <- type3[,"error"]
cte3 <- type3[,"CTE"]
ate3 <- type3[,"ATE"]
##########################################################################
t4<- data[33:40,]
t4<-rbind(t4,data[42:49,])
t4<-rbind(t4,data[51:56,])
t4<-rbind(t4,data[161:176,])
t4<-rbind(t4,data[211:215,])
t4<-rbind(t4,data[226:240,])
type4<-rbind(t4,data[241:255,])

neg_data4 <- type4 %>% filter(error < 0)
pos_data4 <- type4 %>% filter(error >= 0)




te4 <- type4[,"TE"]
s4 <- type4[,"SSS"]
r344<- type4[,"sim.7km"]
error4 <- type4[,"error"]
cte4 <- type4[,"CTE"]
ate4 <- type4[,"ATE"]
##########################################################################
t5<- data[89:96,]
type5<-rbind(t5,data[98:104,])
type5<-rbind(type5,data[216:217,])
type5<-rbind(type5,data[219:221,])
type5<-rbind(type5,data[223:225,])

neg_data5 <- type5 %>% filter(error < 0)
pos_data5 <- type5 %>% filter(error >= 0)




te5 <- type5[,"TE"]
s5 <- type5[,"SSS"]
r345<- type5[,"sim.7km"]
error5 <- type5[,"error"]
cte5 <- type5[,"CTE"]
ate5 <- type5[,"ATE"]
############################ALL##############################################

regfit.fwd1<-regsubsets(SSS ~., data = type1,nvmax = 4,method = c("exhaustive"))
reg.summary1 <- summary(regfit.fwd1)
which.max(reg.summary1$adjr2)
coef(regfit.fwd1,4,scale="adjr2")
res1 <- lm(SSS~ ATE + error + sim.7km + CTE ,data=type1)
summary(res1)


regfit.fwd2<-regsubsets(SSS ~., data = type2,nvmax = 4,method = c("exhaustive"))
reg.summary2 <- summary(regfit.fwd2)
which.max(reg.summary2$adjr2)
coef(regfit.fwd2,3,scale="adjr2")
res2 <- lm(SSS~  error + sim.7km + CTE ,data=type2)
summary(res2)

regfit.fwd3<-regsubsets(SSS ~., data = type3,nvmax = 4,method = c("exhaustive"))
reg.summary3 <- summary(regfit.fwd3)
which.max(reg.summary3$adjr2)
coef(regfit.fwd3,3,scale="adjr2")
res3 <- lm(SSS~  ATE  + sim.7km + CTE ,data=type3)
summary(res3)


regfit.fwd4<-regsubsets(SSS ~., data = type4,nvmax = 4,method = c("exhaustive"))
reg.summary4 <- summary(regfit.fwd4)
which.max(reg.summary4$adjr2)
coef(regfit.fwd4,3,scale="adjr2")
res4 <- lm(SSS~  error  + sim.7km + CTE ,data=type4)
summary(res4)

regfit.fwd5<-regsubsets(SSS ~., data = type5,nvmax = 4,method = c("exhaustive"))
reg.summary5 <- summary(regfit.fwd5)
which.max(reg.summary5$adjr2)
coef(regfit.fwd5,2,scale="adjr2")
res5 <- lm(SSS~  error  + ATE ,data=type5)
summary(res5)

regfit.fwd<-regsubsets(SSS ~., data = data,nvmax = 4,method = c("exhaustive"))
reg.summary <- summary(regfit.fwd)
which.max(reg.summary$adjr2)
coef(regfit.fwd,3,scale="adjr2")
res <- lm(SSS~  sim.7km  + ATE+ CTE ,data=data)
summary(res)



############################cte、ATE、ERROR ##############################################

regfit.fwd11<-regsubsets(SSS ~., data = neg_data1,nvmax = 4,method = c("exhaustive"))
reg.summary11 <- summary(regfit.fwd11)
which.max(reg.summary11$adjr2)
coef(regfit.fwd11,3,scale="adjr2")
res11 <- lm(SSS~ ATE + error + sim.7km ,data=neg_data1)
summary(res11)
regfit.fwd12<-regsubsets(SSS ~., data = pos_data1,nvmax = 4,method = c("exhaustive"))
reg.summary12 <- summary(regfit.fwd12)
which.max(reg.summary12$adjr2)
coef(regfit.fwd12,3,scale="adjr2")
res12 <- lm(SSS~ CTE + error + sim.7km ,data=pos_data1)
summary(res12)

regfit.fwd21<-regsubsets(SSS ~., data = neg_data2,nvmax = 4,method = c("exhaustive"))
reg.summary21 <- summary(regfit.fwd21)
which.max(reg.summary21$adjr2)
coef(regfit.fwd21,1,scale="adjr2")
res21 <- lm(SSS~ CTE  ,data=neg_data2)
summary(res21)



regfit.fwd22<-regsubsets(SSS ~., data = pos_data2,nvmax = 4,method = c("exhaustive"))
reg.summary22<- summary(regfit.fwd22)
which.max(reg.summary22$adjr2)
coef(regfit.fwd22,3,scale="adjr2")
res22 <- lm(SSS~ CTE+sim.7km+error  ,data=pos_data2)
summary(res22)




regfit.fwd31<-regsubsets(SSS ~., data = neg_data3,nvmax = 4,method = c("exhaustive"))
reg.summary31 <- summary(regfit.fwd31)
which.max(reg.summary31$adjr2)
coef(regfit.fwd31,2,scale="adjr2")
res31 <- lm(SSS~ CTE+sim.7km  ,data=neg_data3)
summary(res31)



regfit.fwd32<-regsubsets(SSS ~., data = pos_data3,nvmax = 4,method = c("exhaustive"))
reg.summary32 <- summary(regfit.fwd32)
which.max(reg.summary32$adjr2)
coef(regfit.fwd32,3,scale="adjr2")
res32 <- lm(SSS~ CTE+sim.7km+ATE  ,data=pos_data3)
summary(res32)


regfit.fwd41<-regsubsets(SSS ~., data = neg_data4,nvmax = 4,method = c("exhaustive"))
reg.summary41 <- summary(regfit.fwd41)
which.max(reg.summary41$adjr2)
coef(regfit.fwd41,2,scale="adjr2")
res41 <- lm(SSS~ CTE+sim.7km  ,data=neg_data4)
summary(res41)



regfit.fwd42<-regsubsets(SSS ~., data = pos_data4,nvmax = 4,method = c("exhaustive"))
reg.summary42 <- summary(regfit.fwd42)
which.max(reg.summary42$adjr2)
coef(regfit.fwd42,3,scale="adjr2")
res42 <- lm(SSS~ CTE+sim.7km+error  ,data=pos_data4)
summary(res42)




regfit.fwd51<-regsubsets(SSS ~., data = neg_data5,nvmax = 4,method = c("exhaustive"))
reg.summary51 <- summary(regfit.fwd51)
which.max(reg.summary51$adjr2)
coef(regfit.fwd51,2,scale="adjr2")
res51 <- lm(SSS~ CTE+ATE  ,data=neg_data5)
summary(res51)



regfit.fwd52<-regsubsets(SSS ~., data = pos_data5,nvmax = 4,method = c("exhaustive"))
reg.summary52 <- summary(regfit.fwd52)
which.max(reg.summary52$adjr2)
coef(regfit.fwd52,3,scale="adjr2")
res52 <- lm(SSS~ CTE+ATE+error  ,data=pos_data5)
summary(res52)
