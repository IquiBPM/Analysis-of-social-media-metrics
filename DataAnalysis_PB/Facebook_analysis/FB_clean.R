setwd("C:/Users/user/Documents/Datos_PaBio/FB_limpia")
FC_11<-read.csv("Apr-01-Jun-30-2022_FC.csv",header = T)
FC_12<-read.csv("Jul-01-Sep-30-2022_FC.csv",header = T)
FC_13<-read.csv("Oct-01-Dec-30-2022_FC.csv",header = T)
FC_1<-read.csv("Jan-01-Mar-31-2023_FC.csv",header = T)
FC_2<-read.csv("Apr-01-Jun-30-2023_FC.csv",header = T)
FC_3<-read.csv("Jul-01-Sep-30-2023_FC.csv",header = T)
FC_4<-read.csv("Oct-01-Dec-31-2023_FC.csv",header = T)
FC_5<-read.csv("Jan-01-Mar-31-2024_FC.csv",header = T)
FC_6<-read.csv("Apr-01-Jun-30-2024_FC.csv",header = T)
FC_7<-read.csv("Jul-01-Sep-30-2024_FC.csv",header = T)
FC_8<-read.csv("Oct-01-Dec-31-2024_FC.csv",header = T)
FC_9<-read.csv("Jan-01-Mar-31-2025_FC.csv",header = T)
FC_10<-read.csv("Apr-01-2025_May-31-2025_FC.csv",header = T)

######
#Toma de datos relevantes###

FC_11.1<-FC_11[,c(4,6,12,18,19,20:23,30)]
FC_12.1<-FC_12[,c(4,6,12,18,19,20:23,28)]
FC_13.1<-FC_13[,c(4,6,12,18,19,20:23,28)]
FC_1.1<-FC_1[,c(4,6,12,18:23,27)]
FC_2.1<-FC_2[,c(4,6,12,18:23,32)]
FC_3.1<-FC_3[,c(4,6,12,18,20:24,28)]
FC_4.1<-FC_4[,c(4,6,12,18:23,29)]
FC_5.1<-FC_5[,c(4,6,12,18:23,29)]
FC_6.1<-FC_6[,c(4,6,12,18:23,29)]
FC_7.1<-FC_7[,c(4,6,12,19,20:24,30)]
FC_8.1<-FC_8[,c(4,6,12,19,20:24,50)]
FC_9.1<-FC_9[,c(4,6,12,19,20:24,34)]
FC_10.1<-FC_10[,c(4,6,12,19,20:24,38)]

######
#Separar la hora de la fecha

Fecha<-strsplit(x=FC_11$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_11.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_11$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_11.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_12$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_12.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_12$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_12.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_13$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_13.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_13$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_13.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_4$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_4.1$Fecha<-unlist(Fecha)
Fecha<-strsplit(x=FC_1$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_1.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_1$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_1.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_2$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_2.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_2$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_2.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_3$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_3.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_3$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_3.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_4$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_4.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_4$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_4.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_5$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_5.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_5$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_5.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_6$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_6.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_6$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_6.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_7$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_7.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_7$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_7.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_8$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_8.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_8$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_8.1$Hora<-unlist(Hora)
#
Fecha<-strsplit(x=FC_9$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_9.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_9$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_9.1$Hora<-unlist(Hora)

#
Fecha<-strsplit(x=FC_10$Hora.de.publicación,split = "")
Fecha<-lapply(Fecha, '[', c(1:10))
Fecha<-lapply(Fecha, FUN=paste, collapse="")
FC_10.1$Fecha<-unlist(Fecha)

Hora<-strsplit(x=FC_10$Hora.de.publicación,split = "")
Hora<-lapply(Hora, '[', c(11:16))
Hora<-lapply(Hora, FUN=paste, collapse="")
FC_10.1$Hora<-unlist(Hora)

######
#Union de los datos

Pabio_FC<-rbind(FC_11.1,FC_12.1,FC_13.1,FC_1.1,FC_2.1,FC_3.1,FC_4.1,FC_5.1,
                 FC_6.1,FC_7.1,FC_8.1,FC_9.1,FC_10.1)

Pabio_FC$Fecha<-as.Date(Pabio_FC$Fecha,"%m/%d/%Y")

Pabio_FC<-Pabio_FC[order(Pabio_FC$Fecha, decreasing = FALSE),]

Pabio_FC[is.na(Pabio_FC)] <- 0

Pabio_FC <- Pabio_FC %>% rename( Comentarios.Compartidos = Reacciones..comentarios.y.veces.que.se.compartió) 
Pabio_FC <- Pabio_FC[,-5]

write.csv(Pabio_FC, file = "PaBio_FC_Abril22-May31.csv", row.names= F)
