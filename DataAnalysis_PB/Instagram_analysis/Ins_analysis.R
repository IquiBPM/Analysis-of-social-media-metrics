setwd("C:/Users/user/Documents/Datos_PaBio/Ins_limpia")
library(tidyverse)
library(ggplot2)
library(dygraphs)
library(hrbrthemes)

Ins<-read.csv("PaBio_Ins_Abril22-May25.csv",header = T)

#Reacciones = Me gusta + Veces compartido + Comentarios + Seguimientos

######
#Alcance por tipo de publicación

Alcance<-data.frame(
  "Tipo" = c(unique(Ins$Tipo.de.publicación)),
  "Total" = NA,
  "N" = NA,
  "Total_P" = NA,
  "N_P" = NA)

for (tipo in Alcance$Tipo) {
  Alcance[which(Alcance$Tipo==tipo),3] <- sum(Ins$Tipo.de.publicación==tipo)
}

for (tipo in Alcance$Tipo) {
  Alcance[which(Alcance$Tipo==tipo),2] <- sum(Ins[which(Ins$Tipo.de.publicación==tipo),4],na.rm = T)
}

Alcance$Total_P = Alcance$Total / sum(Alcance$Total)
Alcance$ymaxA = cumsum(Alcance$Total_P)
Alcance$yminA = c(0, head(Alcance$ymaxA, n=-1))
Alcance$Total_P <- signif(Alcance$Total_P, digits = 2)
Alcance$Total_P = Alcance$Total_P * 100
Alcance$labelPositionA <- (Alcance$ymaxA + Alcance$yminA) / 2
Alcance$Tipo <- c("Reel", "IGTV", "Secuencia", "Imagen")
Alcance$labelA <- paste0(Alcance$Tipo, "\n", Alcance$Total_P, "%")

Alcance$N_P = Alcance$N / sum(Alcance$N)
Alcance$ymaxN = cumsum(Alcance$N_P)
Alcance$yminN = c(0, head(Alcance$ymaxN, n=-1))
Alcance$N_P <- signif(Alcance$N_P, digits = 2)
Alcance$N_P = Alcance$N_P * 100
Alcance$labelPositionN <- (Alcance$ymaxN + Alcance$yminN) / 2
Alcance$labelN <- paste0(Alcance$Tipo, "\n", Alcance$N_P, "%")

ggplot(Alcance, aes(ymax=ymaxA, ymin=yminA, xmax=4, xmin=3, fill=Tipo)) +
  geom_rect() +
  geom_label( x=3.5, aes(y=labelPositionA, label=labelA), size=5) +
  scale_fill_brewer(palette=4) +
  coord_polar(theta="y") +
  xlim(c(2, 4)) +
  theme_void() +
  theme(legend.position = "none")
  
ggplot(Alcance, aes(ymax=ymaxN, ymin=yminN, xmax=4, xmin=3, fill=Tipo)) +
  geom_rect() +
  geom_label( x=3.5, aes(y=labelPositionN, label=labelN), size=5) +
  scale_fill_brewer(palette=4) +
  coord_polar(theta="y") +
  xlim(c(2, 4)) +
  theme_void() +
  theme(legend.position = "none")

ggplot(data = Alcance, aes(x = Tipo, y = Total_P, color = Tipo)) +
  geom_boxplot() +
  theme_bw()

sample_n(Ins, size= 100)

qqnorm(Alcance[Alcance$Tipo == "C","bateo"], main = "C")
qqline(Alcance[Alcance$Tipo == "C","bateo"])

prueba_chi <- chisq.test(Alcance$Total / sum(Alcance$Total), p = Alcance$N / sum(Alcance$N))

######
#Reacciones por tipo de publicación
#Repetie el código cambiando el parámetro "Rec" y la selección de columnas 
#para obtener los Me gusta, Veces compartido, Comentarios y Seguimientos 

Reacc_tipo <-data.frame(
  "Tipo" = c(unique(Ins$Tipo.de.publicación)),
  "Rec" = NA,
  "Nu" = NA,
  "Rec_P" = NA,
  "Nu_P" = NA)

for (tipo in Reacc_tipo$Tipo) {
  Reacc_tipo[which(Reacc_tipo$Tipo==tipo),2] <- sum(Ins[which(Ins$Tipo.de.publicación == tipo),c(5:9)])
}

for (tipo in Reacc_tipo$Tipo) {
  Reacc_tipo[which(Reacc_tipo$Tipo==tipo),3] <- sum(Ins$Tipo.de.publicación==tipo)
}

Reacc_tipo$Rec_P = Reacc_tipo$Rec / sum(Reacc_tipo$Rec)
Reacc_tipo$ymaxA = cumsum(Reacc_tipo$Rec_P)
Reacc_tipo$yminA = c(0, head(Reacc_tipo$ymaxA, n=-1))
Reacc_tipo$Rec_P <- signif(Reacc_tipo$Rec_P, digits = 3)
Reacc_tipo$Rec_P = Reacc_tipo$Rec_P * 100
Reacc_tipo$labelPositionA <- (Reacc_tipo$ymaxA + Reacc_tipo$yminA) / 2
Reacc_tipo$Tipo <- c("Reel", "IGTV", "Secuencia", "Imagen")
Reacc_tipo$labelA <- paste0(Reacc_tipo$Tipo, "\n", Reacc_tipo$Rec_P, "%")

ggplot(Reacc_tipo, aes(ymax=ymaxA, ymin=yminA, xmax=4, xmin=3, fill=Tipo)) +
  geom_rect() +
  geom_label( x=3.5, aes(y=labelPositionA, label=labelA), size=5) +
  scale_fill_brewer(palette=4) +
  coord_polar(theta="y") +
  xlim(c(2, 4)) +
  theme_void() +
  theme(legend.position = "none")

prueba_chi2 <- chisq.test(Reacc_tipo$Rec / sum(Reacc_tipo$Rec), p = Reacc_tipo$Nu / sum(Reacc_tipo$Nu))

######
#ANOVA para las Reacciones Me gusta, Veces compartido, Comentarios y Seguimientos por tipo de publicación

set.seed(1998)
an <- Ins %>%
  group_by(Tipo.de.publicación) %>%
  slice_sample(n = 25)

an$Reacciones = rowSums(an[,c(5:9)])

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

anovag <- aov(an$Me.gusta ~ an$Tipo.de.publicación)
summary(anovag)
plot(anovag)
tukeyg <- TukeyHSD(anovag)
print(tukeyg)
ggplot(an, aes(x = Tipo.de.publicación, y = Me.gusta)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

anovac <- aov(an$Veces.que.se.compartió ~ an$Tipo.de.publicación)
summary(anovac)
plot(anovac)
tukeyc <- TukeyHSD(anovac)
print(tukeyc)
ggplot(an, aes(x = Tipo.de.publicación, y = Veces.que.se.compartió)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

anovacO <- aov(an$Comentarios ~ an$Tipo.de.publicación)
summary(anovacO)
plot(anovacO)
tukeycO <- TukeyHSD(anovacO)
print(tukeycO)
ggplot(an, aes(x = Tipo.de.publicación, y = Comentarios)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

anovag <- aov(an$Veces.que.se.guardó ~ an$Tipo.de.publicación)
summary(anovag)
plot(anovag)
tukeyg <- TukeyHSD(anovag)
print(tukeyg)
ggplot(an, aes(x = Tipo.de.publicación, y = Veces.que.se.guardó)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

anovas <- aov(an$Seguimientos ~ an$Tipo.de.publicación)
summary(anovas)
plot(anovas)
tukeys <- TukeyHSD(anovas)
print(tukeys)
ggplot(an, aes(x = Tipo.de.publicación, y = Seguimientos)) +
  geom_point(cex = 1.5, pch = 1.0,position = position_jitter(w = 0.1, h = 0))

######
#Agrupación de reacciones por mes (2022-2025)

Ins$Fecha <- as.Date(Ins$Fecha)
Ins$Mes <- months(Ins$Fecha)
Ins$Año <- format(Ins$Fecha, "%Y")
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
  Reacc[which(Reacc$Año == "2022" & Reacc$Mes == mes),4] <- sum(Ins[which(Ins$Mes== mes & Ins$Año == "2022"),c(8)],na.rm = T)
}

for  (mes in Reacc[c(8:19),2]) {
  Reacc[which(Reacc$Año == "2023" & Reacc$Mes == mes),4] <- sum(Ins[which(Ins$Mes== mes & Ins$Año == "2023"),c(8)],na.rm = T)
}

for  (mes in Reacc[c(20:31),2]) {
  Reacc[which(Reacc$Año == "2024" & Reacc$Mes == mes),4] <- sum(Ins[which(Ins$Mes== mes & Ins$Año == "2024"),c(8)],na.rm = T)
}

for  (mes in Reacc[c(32:36),2]) {
  Reacc[which(Reacc$Año == "2025" & Reacc$Mes == mes),4] <- sum(Ins[which(Ins$Mes== mes & Ins$Año == "2025"),c(8)],na.rm = T)
}


for  (mes in Reacc[c(1:7),2]) {
  Reacc[which(Reacc$Año == "2022" & Reacc$Mes == mes),3] <- count(Ins[which(Ins$Mes== mes & Ins$Año == "2022"),])
}
for  (mes in Reacc[c(8:19),2]) {
  Reacc[which(Reacc$Año == "2023" & Reacc$Mes == mes),3] <- count(Ins[which(Ins$Mes== mes & Ins$Año == "2023"),])
}
for  (mes in Reacc[c(20:31),2]) {
  Reacc[which(Reacc$Año == "2024" & Reacc$Mes == mes),3] <- count(Ins[which(Ins$Mes== mes & Ins$Año == "2024"),])
}
for  (mes in Reacc[c(32:36),2]) {
  Reacc[which(Reacc$Año == "2025" & Reacc$Mes == mes),3] <- count(Ins[which(Ins$Mes== mes & Ins$Año == "2025"),])
}

######
#Gráfica de las reacciones por mes

Reacc$Fecha <- as.Date(paste0(Reacc$Año,"-",rep(unique(format(Ins$Fecha, "%m")), length.out = 36), "-01"))

Reacc$ReaccP = Reacc$Reacciones / sum(Reacc$Reacciones)
Reacc$pub_P = Reacc$N_publicaciones / sum(Reacc$N_publicaciones)

ggplot(Reacc, aes(x = Fecha)) +
  geom_bar(aes(y = pub_P), stat = "identity", fill = "#69b3a2") + 
  geom_line(aes(y = ReaccP), color = "red") + 
  labs(title = "Alacance", x = "Fecha", y = "%") +
  geom_hline(yintercept=quantile(Reacc$ReaccP, probs = 0.5), color="orange", size=.5)+
  theme_minimal()


Reacc %>%
  filter(Año == "2023") %>%
  ggplot( aes(x=Fecha)) +
  geom_bar(aes(y = N_publicaciones), stat = "identity", fill = "#69b3a2") + 
  geom_line(aes(y = Reacciones), color = "red") + 
  labs(title = "Gráfica Combinada", x = "Fecha", y = "%") +
  theme_minimal()

Reacc %>%
  filter(Año == "2022") %>%
  ggplot( aes(x=Fecha, y=Reacciones)) +
  geom_point(shape=21, color="black", fill="#69b3a2", size=6)

Reacc %>%
  filter(Año == "2023") %>%
  ggplot( aes(x=fct_inorder(Mes), y=Reacciones)) +
  geom_point(shape=21, color="black", fill="#69b3a2", size=6)
Reacc %>%
  filter(Año == "2024") %>%
  ggplot( aes(x=fct_inorder(Mes), y=Reacciones)) +
  geom_point(shape=21, color="black", fill="#69b3a2", size=6)
Reacc %>%
  filter(Año == "2025") %>%
  ggplot( aes(x=fct_inorder(Mes), y=Reacciones)) +
  geom_point(shape=21, color="black", fill="#69b3a2", size=6)

######
#Reacciones por tiempo de duración de video

tiempo<-unique(Ins$Duración..segundos.)
tiempo<-tiempo[order(tiempo)]
tiempo<-tiempo[-1]
videos<-data.frame("Duración" = tiempo,
                   "Reacciones" = c(NA),
                   "Alcance" = c(NA),
                   "Seguimientos" = c(NA),
                   "N" = c(NA))

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),2] <- sum(Ins[which(Ins$Duración..segundos. == ti ),c(5:9)])
}

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),3] <- sum(Ins[which(Ins$Duración..segundos. == ti ),4])
}

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),4] <- sum(Ins[which(Ins$Duración..segundos. == ti ),9])
}

for (ti in videos$Duración ) {
  videos[which(videos$Duración == ti),5] <- count(Ins[which(Ins$Duración..segundos. == ti ),])
}

videos %>%
  filter(videos$Reacciones < 1500) %>%
  ggplot(aes(x=Duración, y=Reacciones)) + 
    geom_point( color="#69b3a2") 
#geom_smooth(method=lm , color="red", fill="#69b3d2", se=TRUE)

videos %>%
  filter(videos$Alcance < 2000) %>%
  ggplot(aes(x=Duración, y=Alcance)) + 
  geom_point( color="#69b3a2") +
 geom_smooth(method=lm , color="red", se=FALSE)

videos %>%
  filter(videos$Seguimientos < 300 ) %>%
  ggplot(aes(x=Duración, y=Seguimientos)) + 
  labs(y = "Cometarios") +
  geom_point( color="#69b3a2") 

videos$Tiempo2<-as.character(videos$Duración)
videos %>%
  ggplot(aes(x=Duración, y=N))+
  geom_segment( aes(xend=Duración, yend=0)) +
  geom_point( size=3, color="orange")


###
#Por hora

formato <- "%H:%M"

p<-unique(Ins$Hora)
p<-p[order(p)]
p <-strptime(p, formato) 

hora <- strptime(Ins$Hora, formato)
Ins$Ho<-hora

HP<-data.frame("hora" = p,
               "Reacc" = NA,
               "N_p" = NA,
               "RP" = NA,
               "NP" = NA,
               "Alcance" = NA,
               "AP" = NA)

for (H in HP$hora) {
  HP[which(HP$hora == H),2] <- sum(Ins[which(Ins$Ho == H),c(5:9)])
}

for (H in HP$hora) {
  HP[which(HP$hora == H),3] <- count(Ins[which(Ins$Ho == H),c(5:9)])
}

for (H in HP$hora) {
  HP[which(HP$hora == H),6] <- sum(Ins[which(Ins$Ho == H),c(4)])
}

HP$RP = HP$Reacc/sum(HP$Reacc) 

HP$NP = HP$N_p/sum(HP$N_p) 

HP$AP = HP$Alcance/sum(HP$Alcance) 

dygraph(HP[,c(1,2)]) %>%
  dySeries("Reacc", label = "Reacciones")

dygraph(HP[,c(1,3)]) %>%
  dySeries("N_p", label = "Publicaciones")

dygraph(HP[,c(1,6)]) %>%
  dySeries("Alcance", label = "Alcance")

dygraph(HP[,c(1,4,5,7)]) %>%
  dySeries("RP", label = "Reacción")

prueba_chiP <- chisq.test(HP$Alcance / sum(HP$Alcance), p = HP$N_p / sum(HP$N_p))


