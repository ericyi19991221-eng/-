library(ggplot2)
library(minpack.lm)
library(dplyr)
library(gam)
data <- read.csv("D:/備分/師大/論文/颱風資料/暴風半徑與路徑分類/七級暴風半徑/暴風半徑的誤差與sss關係.csv")
View(data)
data[,"sim.7km"] <- as.numeric(data[,"sim.7km"])
data[,"obs.7km"] <- as.numeric(data[,"obs.7km"])

data <- na.omit(data)

er <- data[,"error"]
te <- data[,"obs.7km"]
type<-data.frame(obs.7km=te,error=er)
model <- lm(er ~ obs.7km, data = type)
type$fit <- predict(model,newdata = type)




type <- type %>%
  mutate(
    range_cat = cut(
      obs.7km,
      breaks = c(0, 200, 300, 400),
      labels = c("small","middle","large"),
      right = FALSE
    )
  )


ggplot() +
  geom_point(data = type, aes(x = obs.7km, y = er, shape = range_cat), color = "blue", size = 3.5) +
  geom_line(data = type,aes(x = obs.7km,y = fit),color = "red",lty = 2,size = 2 )+
  labs(title = "觀測7級暴風半徑與預報誤差的散佈圖",x = "CWA's R28 (km)",y = "Error of R28 (km)") +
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
    name   = "R28 分類",
    values = c(small = 17, middle = 16, large = 15),
    labels = c(small = "小 R28 [0 ~ 200km)", middle = "中 R28 [200 ~ 300km)", large = "大 R28 [300 ~ 400km)"),
    guide = guide_legend(title.theme = element_text(size = 14, face = "bold"),
                         label.theme = element_text(size = 14))
  )+
  scale_x_continuous(breaks = seq(0, 400, by = 100), limits = c(0, 430), expand = c(0, 0)) +  # 限制X轴为0到1000
  scale_y_continuous(breaks = seq(-300, 200, by = 100), limits = c(-300, 210), expand = c(0, 0))+
  annotate("text", x = 160, y = -225, label = "CWA (238)", color = "blue", size = 5.2, hjust = 1) +
  annotate("text", x = 160, y = -250, label = "R = - 0.242", color = "blue", size = 5.2, hjust = 1)+ 
  annotate("text", x = 160, y = -275, label = "Error of R28 ~ - 0.473 * CWA's R28 + 100.14", color = "red", size = 5.2, hjust = 1)

