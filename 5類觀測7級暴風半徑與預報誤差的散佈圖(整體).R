library(ggplot2)
library(minpack.lm)
library(dplyr)
library(gam)
data <- read.csv("D:/備分/師大/論文/颱風資料/暴風半徑與路徑分類/七級暴風半徑/暴風半徑的誤差與sss關係.csv")
View(data)
data[,"sim.7km"] <- as.numeric(data[,"sim.7km"])
data[,"obs.7km"] <- as.numeric(data[,"obs.7km"])
so<- data$sim.7km - data$obs.7km
data <- cbind(data,so)
t1<- data[73:80,]
t1<-rbind(t1,data[84:88,])
t1<-rbind(t1,data[193,])
type1<-rbind(t1,data[195:210,])
s1 <- type1[,"so"]
te1 <- type1[,"obs.7km"]
type1<-data.frame(obs.7km=te1,so=s1)
model1 <- lm(so ~ obs.7km, data = type1)
type1$fit1 <- predict(model1,newdata = type1)

t2<- data[1:32,]
t2<-rbind(t2,data[58:64,])
t2<-rbind(t2,data[66:72,])
t2<-rbind(t2,data[139:144,])
t2<-rbind(t2,data[146:152,])
t2<-rbind(t2,data[179:184,])
type2<-rbind(t2,data[186:192,])
s2 <- type2[,"so"]
te2 <- type2[,"obs.7km"]
type2<-data.frame(obs.7km=te2,so=s2)
model2 <- lm(so ~ obs.7km, data = type2)
type2$fit2 <- predict(model2,newdata = type2)

t3<- data[105:136,]
type3<-rbind(t3,data[153:160,])
s3 <- type3[,"so"]
te3 <- type3[,"obs.7km"]
type3<-data.frame(obs.7km=te3,so=s3)
model3 <- lm(so ~ obs.7km, data = type3)
type3$fit3 <- predict(model3,newdata = type3)


t4<- data[33:40,]
t4<-rbind(t4,data[42:49,])
t4<-rbind(t4,data[51:56,])
t4<-rbind(t4,data[161:176,])
t4<-rbind(t4,data[211:215,])
t4<-rbind(t4,data[226:240,])
type4<-rbind(t4,data[241:255,])
s4 <- type4[,"so"]
te4 <- type4[,"obs.7km"]
type4<-data.frame(obs.7km=te4,so=s4)
model4 <- lm(so ~ obs.7km, data = type4)
type4$fit4 <- predict(model4,newdata = type4)

t5<- data[89:96,]
type5<-rbind(t5,data[98:104,])
type5<-rbind(type5,data[216:217,])
type5<-rbind(type5,data[219:221,])
type5<-rbind(type5,data[223:225,])
s5 <- type5[,"so"]
te5 <- type5[,"obs.7km"]
type5<-data.frame(obs.7km=te5,so=s5)
model5 <- lm(so ~ obs.7km, data = type5)
type5$fit5 <- predict(model5,newdata = type5)

# 為每個子集加上路徑類別欄位
type1$path <- "Type1"
type2$path <- "Type2"
type3$path <- "Type3"
type4$path <- "Type4"
type5$path <- "Type5"

# 合併所有
all_data <- bind_rows(type1, type2, type3, type4, type5)



all_data <- all_data %>%
  mutate(
    range_cat = cut(
      obs.7km,
      breaks = c(0, 200, 300, 400),
      labels = c("small","middle","large"),
      right = FALSE
    )
  )

type1<- all_data %>% filter(path == "Type1")
type2 <- all_data%>% filter(path == "Type2")
type3 <- all_data%>% filter(path == "Type3")
type4 <- all_data%>% filter(path == "Type4")
type5 <- all_data%>% filter(path == "Type5")

ggplot() +
  geom_point(data = type1, aes(x = obs.7km, y = so, shape = range_cat), color = "black",size = 3.5) +
  geom_point(data = type2, aes(x = obs.7km, y = so, shape = range_cat), color = "red", size = 3.5) +
  geom_point(data = type3, aes(x = obs.7km, y = so, shape = range_cat), color = "blue", size = 3.5) +
  geom_point(data = type4, aes(x = obs.7km, y = so, shape = range_cat), color = "darkgreen", size = 3.5) +
  geom_point(data = type5, aes(x = obs.7km, y = so, shape = range_cat), color = "orange1",size = 3.5 )+
  geom_line(data = type1,aes(x = obs.7km,y = fit1),color = "black",lty = 1,size = 2 )+
  geom_line(data = type2,aes(x = obs.7km,y = fit2),color = "red",lty = 1,size = 2 )+
  geom_line(data = type3,aes(x = obs.7km,y = fit3),color = "blue",lty = 1,size = 2 )+
  geom_line(data = type4,aes(x = obs.7km,y = fit4),color = "darkgreen",lty = 1,size = 2 )+
  geom_line(data = type5,aes(x = obs.7km,y = fit5),color = "orange1",lty = 1,size = 2 )+
  labs(title = "觀測5種路徑類型7級暴風半徑與預報誤差的散佈圖",x = "CWA's R28 (km)",y = "Error of R28 (km)") +
  theme_bw()+
  theme(plot.title = element_text(size = 18, hjust = 0.5),
        legend.position = c(0.85, 0.85),  
        legend.title = element_blank(),
        axis.title.x = element_text(size = 16),# X軸標題字體大小
        axis.title.y = element_text(size = 16),# Y軸標題字體大小
        axis.text.x = element_text(size = 14), # X軸刻度字體大小
        axis.text.y = element_text(size = 14)  # Y軸刻度字體大小
  ) +
  scale_shape_manual(
    name   = "RR28 分類",
    values = c(small = 17, middle = 16, large = 15),
    labels = c(small = "小 R28 [0 ~ 200km)", middle = "中 R28 [200 ~ 300km)", large = "大 R28 [300 ~ 400km)"),
    guide = guide_legend(title.theme = element_text(size = 14, face = "bold"),
                         label.theme = element_text(size = 14))
  )+
  scale_x_continuous(breaks = seq(0, 400, by = 100), limits = c(0, 430), expand = c(0, 0)) +  # 限制X轴为0到1000
  scale_y_continuous(breaks = seq(-300, 200, by = 100), limits = c(-300, 210), expand = c(0, 0))+
  annotate("text", x = 50,y = 150, label = "Type 1 (30)", color = "black", size = 5.5, hjust = 1) +
  annotate("text", x = 50, y= 125, label = "R = - 0.091", color = "black", size = 5.5, hjust = 1) +
  annotate("text", x = 50, y = 100, label = "Type 2 (72)", color = "red", size = 5.5, hjust = 1) +
  annotate("text", x = 50, y = 75, label = "R = - 0.185", color = "red", size = 5.5, hjust = 1) +
  annotate("text", x = 50, y = 50, label = "Type 3 (40)", color = "blue", size = 5.5, hjust = 1) +
  annotate("text", x = 50, y = 25, label = "R = - 0.221", color = "blue", size = 5.5, hjust = 1) +
  annotate("text", x = 50, y = 0, label = "Type 4 (73)", color = "darkgreen", size = 5.5, hjust = 1) +
  annotate("text", x = 50, y = -25, label = "R =  0.067", color = "darkgreen", size = 5.5, hjust = 1) +
  annotate("text", x = 50, y = -50, label = "Type 5 (23)", color = "orange1", size = 5.5, hjust = 1) +
  annotate("text", x = 50, y = -75, label = "R = - 0.626", color = "orange1", size = 5.5, hjust = 1) 

