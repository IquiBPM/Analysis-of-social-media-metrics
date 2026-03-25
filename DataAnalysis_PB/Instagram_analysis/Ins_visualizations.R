setwd("C:/Users/user/Documents/Datos_PaBio/Ins_limpia")
library(tidyverse)
library(ggplot2)
library(dygraphs)
library(hrbrthemes)

InsVi<-read.csv("PaBio_Ins_Vi_Jul01-May31.csv",header = T)

######
#Visualizaciones por tipo de publicación

Vi<-data.frame(
  "Tipo" = c(unique(InsVi$Tipo.de.publicación)),
  "Visualizaciones" = NA,
  "N" = NA,
  "Visualizaciones_P" = NA,
  "N_P" = NA)

for (tipo in Vi$Tipo) {
  Vi[which(Vi$Tipo==tipo),3] <- sum(InsVi$Tipo.de.publicación==tipo)
}

for (tipo in Vi$Tipo) {
  Vi[which(Vi$Tipo==tipo),2] <- sum(InsVi[which(InsVi$Tipo.de.publicación==tipo),3])
}

Vi$Visualizaciones_P = Vi$Visualizaciones / sum(Vi$Visualizaciones)
Vi$ymaxA = cumsum(Vi$Visualizaciones_P)
Vi$yminA = c(0, head(Vi$ymaxA, n=-1))
Vi$Visualizaciones_P <- signif(Vi$Visualizaciones_P, digits = 2)
Vi$Visualizaciones_P = Vi$Visualizaciones_P * 100
Vi$labelPositionA <- (Vi$ymaxA + Vi$yminA) / 2
Vi$Tipo <- c("Imagen", "Reel", "Secuencia")
Vi$labelA <- paste0(Vi$Tipo, "\n", Vi$Visualizaciones_P, "%")

Vi$N_P = Vi$N / sum(Vi$N)
Vi$ymaxN = cumsum(Vi$N_P)
Vi$yminN = c(0, head(Vi$ymaxN, n=-1))
Vi$N_P <- signif(Vi$N_P, digits = 2)
Vi$N_P = Vi$N_P * 100
Vi$labelPositionN <- (Vi$ymaxN + Vi$yminN) / 2
Vi$labelN <- paste0(Vi$Tipo, "\n", Vi$N_P, "%")

ggplot(Vi, aes(ymax=ymaxA, ymin=yminA, xmax=4, xmin=3, fill=Tipo)) +
  geom_rect() +
  geom_label( x=3.5, aes(y=labelPositionA, label=labelA), size=3.5) +
  scale_fill_brewer(palette=4) +
  coord_polar(theta="y") +
  xlim(c(2, 4)) +
  theme_void() +
  theme(legend.position = "none")

ggplot(Vi, aes(ymax=ymaxN, ymin=yminN, xmax=4, xmin=3, fill=Tipo)) +
  geom_rect() +
  geom_label( x=3.5, aes(y=labelPositionN, label=labelN), size=3.5) +
  scale_fill_brewer(palette=4) +
  coord_polar(theta="y") +
  xlim(c(2, 4)) +
  theme_void() +
  theme(legend.position = "none")

prueba_chi <- chisq.test(Vi$Visualizaciones / sum(Vi$Visualizaciones), p = Vi$N / sum(Vi$N))

######
#ANOVA para las visualizaciones por tipo de publicación

set.seed(1999)
anv <- InsVi %>%
  group_by(Tipo.de.publicación) %>%
  slice_sample(n = 30)

anova <- aov(anv$Visualizaciones ~ anv$Tipo.de.publicación)
summary(anova)
plot(anova)

######
#Visualizaciones por mes (2024-2025)

InsVi$Fecha <- as.Date(InsVi$Fecha)
InsVi$Mes <- months(InsVi$Fecha)
InsVi$Año <- format(InsVi$Fecha, "%Y")



Vis<-data.frame("Año" = c(rep("2024",6), rep("2025",3)),
                  "Mes" = c("julio","agosto","septiembre",
                            "octubre","noviembre","diciembre","enero", "febrero", "marzo"),
                  "N_publicaciones" = NA,
                  "Visualizaciones" = NA)

for  (mes in Vis[c(1:6),2]) {
  Vis[which(Vis$Año == "2024" & Vis$Mes == mes),4] <- sum(InsVi[which(InsVi$Mes== mes & InsVi$Año == "2024"),c(3)],na.rm = T)
}

for  (mes in Vis[c(7:9),2]) {
  Vis[which(Vis$Año == "2025" & Vis$Mes == mes),4] <- sum(InsVi[which(InsVi$Mes== mes & InsVi$Año == "2025"),c(3)],na.rm = T)
}


for  (mes in Vis[c(1:6),2]) {
  Vis[which(Vis$Año == "2024" & Vis$Mes == mes),3] <- count(InsVi[which(InsVi$Mes== mes & InsVi$Año == "2024"),])
}
for  (mes in Vis[c(7:9),2]) {
  Vis[which(Vis$Año == "2025" & Vis$Mes == mes),3] <- count(InsVi[which(InsVi$Mes== mes & InsVi$Año == "2025"),])
}

Vis$Fecha <- as.Date(paste0(Vis$Año,"-",rep(unique(format(InsVi$Fecha, "%m")), length.out = 9), "-01"))

Vis$VisP = Vis$Visualizaciones / sum(Vis$Visualizaciones)
Vis$pub_P = Vis$N_publicaciones / sum(Vis$N_publicaciones)

ggplot(Vis, aes(x = Fecha)) +
  geom_bar(aes(y = pub_P), stat = "identity", fill = "#69b3a2") + 
  geom_line(aes(y = VisP), color = "red") + 
  labs(title = "Gráfica Combinada", x = "Fecha", y = "%") +
  geom_hline(yintercept=quantile(Vis$VisP, probs = 0.5), color="orange", size=.5)+
  theme_minimal()



######
#Visualizaciones por hora

formato <- "%H:%M"

p<-unique(InsVi$Hora)
p<-p[order(p)]
p <-strptime(p, formato) 

hora <- strptime(InsVi$Hora, formato)
InsVi$Ho<-hora

HP<-data.frame("hora" = p,
               "Visualizaciones" = NA,
               "N_p" = NA,
               "VP" = NA,
               "NP" = NA)

for (H in HP$hora) {
  HP[which(HP$hora == H),2] <- sum(InsVi[which(InsVi$Ho == H),3])
}

for (H in HP$hora) {
  HP[which(HP$hora == H),3] <- count(InsVi[which(InsVi$Ho == H),])
}


HP$VP = HP$Visualizaciones/sum(HP$Visualizaciones) 

HP$NP = HP$N_p/sum(HP$N_p) 

dygraph(HP[,c(1,2)]) %>%
  dySeries("Visualizaciones", label = "Visualizaciones")

dygraph(HP[,c(1,3)]) %>%
  dySeries("N_p", label = "Publicaciones")

dygraph(HP[,c(1,4,5)]) %>%
  dySeries("VP", label = "Visualizaciones")

