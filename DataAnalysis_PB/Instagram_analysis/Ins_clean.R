setwd("C:/Users/user/Documents/Datos_PaBio/Ins_limpia")
Ins_11<-read.csv("Apr-01-Jun-30-2022_Ins.csv",header = T)
Ins_12<-read.csv("Jul-01-Sep-30-2022_Ins.csv",header = T)
Ins_13<-read.csv("Oct-01-Dec-30-2022_Ins.csv",header = T)
Ins_1<-read.csv("Jan-01-Mar-31-2023_Ins.csv",header = T)
Ins_2<-read.csv("Apr-01-Jun-30-2023_Ins.csv",header = T)
Ins_3<-read.csv("Jul-01-Sep-30-2023_Ins.csv",header = T)
Ins_4<-read.csv("Oct-01-Dec-31-2023_Ins.csv",header = T)
Ins_5<-read.csv("Jan-01-Mar-31-2024_Ins.csv",header = T)
Ins_6<-read.csv("Apr-01-Jun-30-2024_Ins.csv",header = T)
Ins_7<-read.csv("Jul-01-Sep-30-2024_Ins.csv",header = T)
Ins_8<-read.csv("Oct-01-Dec-31-2024_Ins.csv",header = T)
Ins_9<-read.csv("Jan-01-Mar-31-2025_Ins.csv",header = T)
Ins_10<-read.csv("Apr-01-2025_May-31-2025_Ins.csv",header = T)

######
#Toma de datos relevantes

Ins_11.1<-Ins_11[,c(5:6,9,12:17)]
Ins_12.1<-Ins_12[,c(5:6,9,12:17)]
Ins_13.1<-Ins_13[,c(5:6,9,12:17)]
Ins_1.1<-Ins_1[,c(5:6,9,12:17)]
Ins_2.1<-Ins_2[,c(5:6,9,12:17)]
Ins_3.1<-Ins_3[,c(5:6,9,12:17)]
Ins_4.1<-Ins_4[,c(5:6,9,12:17)]
Ins_5.1<-Ins_5[,c(5:6,9,12:17)]
Ins_6.1<-Ins_6[,c(5:6,9,12:17)]
Ins_7.1<-Ins_7[,c(5,6,9,13:18)]
Ins_8.1<-Ins_8[,c(5,6,9,13:18)]
Ins_9.1<-Ins_9[,c(5,6,9,13:18)]
Ins_10.1<-Ins_10[,c(5,6,9,13:18)]

######
#Separar la hora de la fecha
Fecha<-strsplit(x=Ins_11$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_11.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_11$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_11.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_12$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_12.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_12$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_12.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_13$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_13.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_13$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_13.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_1$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_1.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_1$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_1.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_2$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_2.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_2$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_2.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_3$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_3.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_3$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_3.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_4$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_4.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_4$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_4.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_5$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_5.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_5$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_5.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_6$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_6.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_6$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_6.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_7$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_7.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_7$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_7.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_8$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_8.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_8$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_8.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=Ins_9$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_9.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_9$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_9.1$Hora<-unlist(Hora)
#

Fecha<-strsplit(x=Ins_10$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
Ins_10.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=Ins_10$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
Ins_10.1$Hora<-unlist(Hora)

######
#Union de los datos
Pabio_Ins<-rbind(Ins_11.1,Ins_12.1,Ins_13.1,Ins_1.1,Ins_2.1,Ins_3.1,Ins_4.1,Ins_5.1,
                                 Ins_6.1,Ins_7.1,Ins_8.1,Ins_9.1,Ins_10.1)

Pabio_Ins$Fecha<-as.Date(Pabio_Ins$Fecha,"%m/%d/%Y")

Pabio_Ins<-Pabio_Ins[order(Pabio_Ins$Fecha, decreasing = FALSE),]

Pabio_Ins[is.na(Pabio_Ins)] <- 0

write.csv(Pabio_Ins, file = "PaBio_Ins_Abril22-May25.csv", row.names= F)

######
#Obtención de los datos de visualizavciones
Ins_7.2<-Ins_7[c(5,9,12)]
Ins_7.2$Fecha<-Ins_7.1$Fecha
Ins_7.2$Hora<-Ins_7.1$Hora

Ins_8.2<-Ins_8[c(5,9,12)]
Ins_8.2$Fecha<-Ins_8.1$Fecha
Ins_8.2$Hora<-Ins_8.1$Hora

Ins_9.2<-Ins_9[c(5,9,12)]
Ins_9.2$Fecha<-Ins_9.1$Fecha
Ins_9.2$Hora<-Ins_9.1$Hora

Ins_10.2<-Ins_10[c(5,9,12)]
Ins_10.2$Fecha<-Ins_10.1$Fecha
Ins_10.2$Hora<-Ins_10.1$Hora


Pabio_Ins_Vi<-rbind(Ins_7.2,Ins_8.2,Ins_9.2,Ins_10.2)

Pabio_Ins_Vi$Fecha<-as.Date(Pabio_Ins_Vi$Fecha,"%m/%d/%Y")

Pabio_Ins_Vi<-Pabio_Ins_Vi[order(Pabio_Ins_Vi$Fecha, decreasing = FALSE),]

Pabio_Ins_Vi[is.na(Pabio_Ins_Vi)] <- 0

write.csv(Pabio_Ins_Vi, file = "PaBio_Ins_Vi_Jul01-May31.csv", row.names= F)

