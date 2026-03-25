setwd("C:/Users/user/Documents/Datos_PaBio/FB_limpia")
library(tidyverse)
library(ggplot2)
library(dygraphs)
library(hrbrthemes)

FB<-read.csv("PaBio_FC_Abril22-May31.csv",header = T)
FB$Interacciones = rowSums(FB[,c(5,6,7,8)])

######
#Alcance por tipo de publicación
#Repetie el código cambiando el parámetro "Alcance" y la selección de columnas 
#para obtener los Me gusta, Veces compartido, Comentarios y Seguimientos 

Alcance<-data.frame(
  "Tipo" = c(unique(FB$Tipo.de.publicación)),
  "Alcance" = NA,
  "N" = NA,
  "Alcance_P" = NA,
  "N_P" = NA)

for (tipo in Alcance$Tipo) {
  Alcance[which(Alcance$Tipo==tipo),3] <- sum(FB$Tipo.de.publicación==tipo)
}

for (tipo in Alcance$Tipo) {
  Alcance[which(Alcance$Tipo==tipo),2] <- sum(FB[which(FB$Tipo.de.publicación==tipo),12],na.rm = T)
}

Alcance$Alcance_P = Alcance$Alcance / sum(Alcance$Alcance)
Alcance$ymaxA = cumsum(Alcance$Alcance_P)
Alcance$yminA = c(0, head(Alcance$ymaxA, n=-1))
Alcance$Alcance_P <- signif(Alcance$Alcance_P, digits = 2)
Alcance$Alcance_P = Alcance$Alcance_P * 100
Alcance$labelPositionA <- (Alcance$ymaxA + Alcance$yminA) / 2
Alcance$Tipo <- c("Videos", "Fotos", "Reels", "Texto","Enlaces","En vivo")
Alcance$labelA <- paste0(Alcance$Tipo, "\n", Alcance$Alcance_P, "%")

Alcance$N_P = Alcance$N / sum(Alcance$N)
Alcance$ymaxN = cumsum(Alcance$N_P)
Alcance$yminN = c(0, head(Alcance$ymaxN, n=-1))
Alcance$N_P <- signif(Alcance$N_P, digits = 2)
Alcance$N_P = Alcance$N_P * 100
Alcance$labelPositionN <- (Alcance$ymaxN + Alcance$yminN) / 2
Alcance$labelN <- paste0(Alcance$Tipo, "\n", Alcance$N_P, "%")

ggplot(Alcance, aes(ymax=ymaxA, ymin=yminA, xmax=4, xmin=3, fill=Tipo)) +
  geom_rect() +
  geom_label( x=4.2, aes(y=labelPositionA, label=labelA), size=5) +
  scale_fill_brewer(palette=4) +
  coord_polar(theta="y") +
  xlim(c(2, 4)) +
  theme_void() +
  theme(legend.position = "none")

ggplot(Alcance, aes(ymax=ymaxN, ymin=yminN, xmax=4, xmin=3, fill=Tipo)) +
  geom_rect() +
  geom_label( x=4.2, aes(y=labelPositionN, label=labelN), size=5) +
  scale_fill_brewer(palette=4) +
  coord_polar(theta="y") +
  xlim(c(2, 4)) +
  theme_void() +
  theme(legend.position = "none")

######
#ANOVA para las Reacciones Me gusta, Veces compartido, Comentarios y Seguimientos por tipo de publicación

set.seed(1998)
an <- FB %>%
  group_by(Tipo.de.publicación) %>%
  filter(Tipo.de.publicación == "Videos"| Tipo.de.publicación == "Fotos"| Tipo.de.publicación == "Reels")%>%
  slice_sample(n = 120)

an <- FB %>%
  group_by(Tipo.de.publicación) %>%
  filter(Tipo.de.publicación == "Videos"| Tipo.de.publicación == "Fotos"| Tipo.de.publicación == "Reels"| 
        Tipo.de.publicación == "Enlaces")%>%
  slice_sample(n = 14)

anova <- aov(an$Alcance ~ an$Tipo.de.publicación)
summary(anova)
plot(anova)
tukeya <- TukeyHSD(anova)
print(tukeya)
ggplot(an, aes(x = Tipo.de.publicación, y = Alcance)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

anovar <- aov(an$Reacciones ~ an$Tipo.de.publicación)
summary(anovar)
plot(anovar)
tukeyr <- TukeyHSD(anovar)
print(tukeyr)
ggplot(an, aes(x = Tipo.de.publicación, y = Reacciones)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

anovacO <- aov(an$Comentarios ~ an$Tipo.de.publicación)
summary(anovacO)
plot(anovacO)
tukeycO <- TukeyHSD(anovacO)
print(tukeycO)
ggplot(an, aes(x = Tipo.de.publicación, y = Comentarios)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0)) 

anovac <- aov(an$Veces.que.se.compartió ~ an$Tipo.de.publicación)
summary(anovac)
plot(anovac)
tukeyc <- TukeyHSD(anovac)
print(tukeyc)
ggplot(an, aes(x = Tipo.de.publicación, y = Veces.que.se.compartió)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

anovacl <- aov(an$Total.de.clics ~ an$Tipo.de.publicación)
summary(anovacl)
plot(anovacl)
tukeycl <- TukeyHSD(anovacl)
print(tukeycl)
ggplot(an, aes(x = Tipo.de.publicación, y = Total.de.clics)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

anovasr <- an %>%
  filter(Segundos.reproducidos != 0) 
anovasr <-  aov(anovasr$Segundos.reproducidos ~ anovasr$Tipo.de.publicación)
summary(anovasr)
plot(anovasr)
tukeysr <- TukeyHSD(anovasr)
print(tukeysr)
ggplot(an, aes(x =Tipo.de.publicación , y = Segundos.reproducidos)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

anovat <- aov(an$Interacciones ~ an$Tipo.de.publicación)
summary(anovat)
plot(anovat)
tukeyt <- TukeyHSD(anovat)
print(tukeyt)
ggplot(an, aes(x = Tipo.de.publicación, y = Interacciones)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

######
#Reacciones por número de publicaciones

FB$Fecha <- as.Date(FB$Fecha)
FB$Mes <- months(FB$Fecha)
FB$Año <- format(FB$Fecha, "%Y")
###Ins$AñoMes <-format(Ins$Fecha, "%Y-%m")
###Ins$AñoMes <- as.Date(paste0(Ins$AñoMes, "-01"))


Reacc<-data.frame("Año" = c(rep("2022",7), rep("2023",12),rep("2024",12),rep("2025",5)),
                  "Mes" = c("junio", "julio","agosto","septiembre",
                            "octubre","noviembre","diciembre",rep(c("enero", "febrero", "marzo", "abril", "mayo", "junio",
                                                                    "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre"),2),
                            "enero", "febrero","marzo","abril","mayo"),
                  "N_publicaciones" = NA,
                  "Reacciones" = NA)

for  (mes in Reacc[c(1:7),2]) {
  Reacc[which(Reacc$Año == "2022" & Reacc$Mes == mes),4] <- sum(FB[which(FB$Mes== mes & FB$Año == "2022"),c(8)],na.rm = T)
}

for  (mes in Reacc[c(8:19),2]) {
  Reacc[which(Reacc$Año == "2023" & Reacc$Mes == mes),4] <- sum(FB[which(FB$Mes== mes & FB$Año == "2023"),c(8)],na.rm = T)
}

for  (mes in Reacc[c(20:31),2]) {
  Reacc[which(Reacc$Año == "2024" & Reacc$Mes == mes),4] <- sum(FB[which(FB$Mes== mes & FB$Año == "2024"),c(8)],na.rm = T)
}

for  (mes in Reacc[c(32:36),2]) {
  Reacc[which(Reacc$Año == "2025" & Reacc$Mes == mes),4] <- sum(FB[which(FB$Mes== mes & FB$Año == "2025"),c(8)],na.rm = T)
}


for  (mes in Reacc[c(1:7),2]) {
  Reacc[which(Reacc$Año == "2022" & Reacc$Mes == mes),3] <- count(FB[which(FB$Mes== mes & FB$Año == "2022"),])
}
for  (mes in Reacc[c(8:19),2]) {
  Reacc[which(Reacc$Año == "2023" & Reacc$Mes == mes),3] <- count(FB[which(FB$Mes== mes & FB$Año == "2023"),])
}
for  (mes in Reacc[c(20:31),2]) {
  Reacc[which(Reacc$Año == "2024" & Reacc$Mes == mes),3] <- count(FB[which(FB$Mes== mes & FB$Año == "2024"),])
}
for  (mes in Reacc[c(32:36),2]) {
  Reacc[which(Reacc$Año == "2025" & Reacc$Mes == mes),3] <- count(FB[which(FB$Mes== mes & FB$Año == "2025"),])
}


Reacc$Fecha <- as.Date(paste0(Reacc$Año,"-",rep(unique(format(FB$Fecha, "%m")), length.out = 36), "-01"))

Reacc$ReaccP = Reacc$Reacciones / sum(Reacc$Reacciones)
Reacc$pub_P = Reacc$N_publicaciones / sum(Reacc$N_publicaciones)

ggplot(Reacc, aes(x = Fecha)) +
  geom_bar(aes(y = pub_P), stat = "identity", fill = "#69b3a2") +
  geom_line(aes(y = ReaccP), color = "red") +
  labs(title = "Alacance", x = "Fecha", y = "%") +
  geom_hline(yintercept=quantile(Reacc$ReaccP, probs = 0.5), color="orange", size=.5)+
  theme_minimal()

######
#Reacciones por duración de video

tiempo<-unique(FB$Duración..segundos.)
tiempo<-tiempo[order(tiempo)]
tiempo<-tiempo[-1]
videos<-data.frame("Duración" = tiempo,
                   "Reacciones" = c(NA),
                   "Alcance" = c(NA),
                   "Comentarios" = c(NA),
                   "N" = c(NA),
                   "Compartidos" = c(NA),
                   "Clics" = c(NA),
                   "Reproducción" = c(NA))

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),2] <- sum(FB[which(FB$Duración..segundos. == ti ),5])
}

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),3] <- sum(FB[which(FB$Duración..segundos. == ti ),4])
}

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),4] <- sum(FB[which(FB$Duración..segundos. == ti ),6])
}

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),5] <- count(FB[which(FB$Duración..segundos. == ti ),])
}

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),6] <- sum(FB[which(FB$Duración..segundos. == ti ),7])
}

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),7] <- sum(FB[which(FB$Duración..segundos. == ti ),8])
}

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),8] <- sum(FB[which(FB$Duración..segundos. == ti ),9])
}

videos %>%
  ggplot(aes(x=Duración, y=Reacciones)) +
  geom_point( color="#69b3a2")

videos %>%
  filter(videos$Duración < 250 ) %>%
  ggplot(aes(x=Duración, y=Reacciones)) +
  geom_point( color="#69b3a2")+
  geom_smooth(method=lm , color="red", se=FALSE)

videos %>%
  ggplot(aes(x=Duración, y=Alcance)) +
  geom_point( color="#69b3a2") 

videos %>%
  filter(videos$Duración < 250 ) %>%
  ggplot(aes(x=Duración, y=Alcance)) +
  geom_point( color="#69b3a2") +
  geom_smooth(method=lm , color="red", se=FALSE)

videos %>%
  ggplot(aes(x=Duración, y=Comentarios)) +
  labs(y = "Cometarios") +
  geom_point( color="#69b3a2")

videos %>%
  filter(videos$Duración < 250 ) %>%
  ggplot(aes(x=Duración, y=Comentarios)) +
  labs(y = "Cometarios") +
  geom_point( color="#69b3a2")+
  geom_smooth(method=lm , color="red", se=FALSE)

videos %>%
  filter(videos$Duración < 250 ) %>%
  ggplot(aes(x=Duración, y=Compartidos)) +
  geom_point( color="#69b3a2") +
  geom_smooth(method=lm , color="red", se=FALSE)

videos %>%
  filter(videos$Duración < 250 ) %>%
  ggplot(aes(x=Duración, y=Clics)) +
  geom_point( color="#69b3a2") +
  geom_smooth(method=lm , color="red", se=FALSE)

videos %>%
  filter(videos$Duración < 250 ) %>%
  ggplot(aes(x=Duración, y=Reproducción)) +
  geom_point( color="#69b3a2") +
  geom_smooth(method=lm , color="red", se=FALSE)

videos$Tiempo2<-as.character(videos$Duración)

videos %>%
  ggplot(aes(x=Duración, y=N))+
  geom_segment( aes(xend=Duración, yend=0)) +
  geom_point( size=3, color="orange")

######
#Interacciones por hora del día

formato <- "%H:%M"
p<-unique(FB$Hora)
p<-p[order(p)]
p <-strptime(p, formato)

hora <- strptime(FB$Hora, formato)
FB$Ho<-hora

HP<-data.frame("hora" = p,
               "Interacciones" = NA,
               "N_p" = NA,
               "IP" = NA,
               "NP" = NA,
               "Alcance" = NA,
               "AP" = NA)

for (H in HP$hora) {
  HP[which(HP$hora == H),2] <- sum(FB[which(FB$Ho == H),12])
}

for (H in HP$hora) {
  HP[which(HP$hora == H),3] <- sum(FB[which(FB$Ho == H),12])
}

for (H in HP$hora) {
  HP[which(HP$hora == H),6] <- sum(FB[which(FB$Ho == H),c(4)])
}

HP$RP = HP$Interacciones/sum(HP$Interacciones)

HP$NP = HP$N_p/sum(HP$N_p)

HP$AP = HP$Alcance/sum(HP$Alcance)

dygraph(HP[,c(1,2)]) %>%
  dySeries("Interacciones", label = "Interacciones")

dygraph(HP[,c(1,3)]) %>%
  dySeries("N_p", label = "Publicaciones")

dygraph(HP[,c(1,6)]) %>%
  dySeries("Alcance", label = "Alcance")

dygraph(HP[,c(1,4,5,7)]) %>%
  dySeries("IP", label = "Interacciones")

prueba_chiP <- chisq.test(HP$Alcance / sum(HP$Alcance), p = HP$N_p / sum(HP$N_p))
