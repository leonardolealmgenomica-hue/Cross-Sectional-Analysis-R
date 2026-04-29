## Pruebas post Hoc ##
## Clase 2 ##

#install.packASTs("pROC")
#install.packASTs("ROCR")
rm(list = ls())

library(foreign) # llamar bases de datos de tipo SPSS++++
library(finalfit)# tablas y pruebas estadisticas, analisis de regresion univariante y multivariante
library(arsenal) 
library(dplyr)
library(ggpubr)
library(ggsignif)
library(RColorBrewer)
library(ggprism)
library(nortest)
library(car)
library(ggpubr)
library(rstatix)


#cargar base de datos tipo SPSS
data <- read.spss("0_BASE_HIV_Fake.sav", use.value.labels = TRUE, to.data.frame = TRUE)


#pruebas de normalidad
shapiro.test(data$Age[data$G_LAB=="VIH"])# prueba de normalidad para un solo grupo
shapiro.test(data$Age[data$G_LAB=="VIH/VHC"])# prueba de normalidad para un solo grupo
shapiro.test(data$Age[data$G_LAB=="VIH/VHB"])# prueba de normalidad para un solo grupo
shapiro.test(data$Age[data$G_LAB=="VIH/VHC/VHB"])# prueba de normalidad para un solo grupo

#pruebas de normalidad
lillie.test(data$AST[data$G_LAB=="VIH"])# prueba de normalidad para un solo grupo
lillie.test(data$AST[data$G_LAB=="VIH/VHC"])# prueba de normalidad para un solo grupo
lillie.test(data$AST[data$G_LAB=="VIH/VHB"])# prueba de normalidad para un solo grupo
lillie.test(data$AST[data$G_LAB=="VIH/VHC/VHB"])# prueba de normalidad para un solo grupo



##### la cv por cada grupo no tiene distribucion normal
# es necesaro usar t-student para variables independientes
leveneTest(data=data, AST~G_LAB)# prueba de igualdad de varianzas, en no parametricas no es necesario

#-------------------------------------------------------------
compare_means(AST ~ G_LAB, data = data, method = "anova")
compare_means(AST ~ G_LAB, data = data, method = "kruskal.test")

# Perorm pairwise comparisons
compare_means(AST ~ G_LAB,  data = data)
compare_means(AST ~ G_LAB, data = data, method = "t.test")



#----------------------------------------------------------------
my_comparisons <- list( c("VIH",  "VIH/VHC" ),c( "VIH/VHC" , "VIH/VHB" ),c("VIH/VHB","VIH/VHC/VHB"), c("VIH","VIH/VHC/VHB"))



a<-ggboxplot(data=subset(data, !is.na(G_LAB)), x = "G_LAB", y = "AST",
             color = "G_LAB", palette = "jco",width = 0.4)+
  stat_compare_means(comparisons = my_comparisons)+ # Add pairwise comparisons p-value
  stat_compare_means(label.y = 420)+     # Add global p-value
  
  scale_y_continuous(breaks = seq(0, 300, by=50), guide = "prism_offset_minor")+
  
  
  theme(legend.position="none",
        axis.line = element_line(size = 0.25, linetype = "solid"),
        axis.title.y = element_text(size=14),
        axis.title.x = element_text(size=14),
        axis.text.x = element_text(color="black",size = 12,angle=0),
        axis.text.y = element_text(color="black",angle=0, size = 12))+
  
  xlab("") + ylab("ALT IU/mL")

a

### Plot de comparaciones para Age 
my_comparisons <- list( c("VIH",  "VIH/VHC" ),c( "VIH/VHC" , "VIH/VHB" ),c("VIH/VHB","VIH/VHC/VHB"), c("VIH","VIH/VHC/VHB"))



a<-ggboxplot(data=subset(data, !is.na(G_LAB)), x = "G_LAB", y = "Age",
             color = "G_LAB", palette = "jco",width = 0.4)+
  stat_compare_means(comparisons = my_comparisons)+ # Add pairwise comparisons p-value
  stat_compare_means(label.y = 120)+     # Add global p-value
  
  scale_y_continuous(breaks = seq(0, 100, by=10), guide = "prism_offset_minor")+
  
  
  theme(legend.position="none",
        axis.line = element_line(size = 0.25, linetype = "solid"),
        axis.title.y = element_text(size=14),
        axis.title.x = element_text(size=14),
        axis.text.x = element_text(color="black",size = 12,angle=0),
        axis.text.y = element_text(color="black",angle=0, size = 12))+
  
  xlab("") + ylab("Age y/o")

a

### Plot de comparaciones para AST 
b<-ggboxplot(data=subset(data, !is.na(G_LAB)), x = "G_LAB", y = "AST",
               color = "G_LAB", palette = "jco",width = 0.4)+
  stat_compare_means(comparisons = my_comparisons)+ # Add pairwise comparisons p-value
  stat_compare_means(label.y = 420)+     # Add global p-value
  
  scale_y_continuous(breaks = seq(0, 500, by=50), guide = "prism_offset_minor")+
  
  
  theme(legend.position="none",
        axis.line = element_line(size = 0.25, linetype = "solid"),
        axis.title.y = element_text(size=14),
        axis.title.x = element_text(size=14),
        axis.text.x = element_text(color="black",size = 12,angle=0),
        axis.text.y = element_text(color="black",angle=0, size = 12))+
  
  xlab("") + ylab("AST")

b

### Plot de comparaciones para ALT 
c<-ggboxplot(data=subset(data, !is.na(G_LAB)), x = "G_LAB", y = "AST",
               color = "G_LAB", palette = "jco",width = 0.4)+
  stat_compare_means(comparisons = my_comparisons)+ # Add pairwise comparisons p-value
  stat_compare_means(label.y = 420)+     # Add global p-value
  
  scale_y_continuous(breaks = seq(0, 500, by=50), guide = "prism_offset_minor")+
  
  
  theme(legend.position="none",
        axis.line = element_line(size = 0.25, linetype = "solid"),
        axis.title.y = element_text(size=14),
        axis.title.x = element_text(size=14),
        axis.text.x = element_text(color="black",size = 12,angle=0),
        axis.text.y = element_text(color="black",angle=0, size = 12))+
  
  xlab("") + ylab("AST")

c


### Plot de comparaciones para Platelets 
d<-ggboxplot(data=subset(data, !is.na(G_LAB)), x = "G_LAB", y = "Platelets",
               color = "G_LAB", palette = "jco",width = 0.4)+
  stat_compare_means(comparisons = my_comparisons)+ # Add pairwise comparisons p-value
  stat_compare_means(label.y = 420)+     # Add global p-value
  
  scale_y_continuous(breaks = seq(0, 3000, by=300), guide = "prism_offset_minor")+
  
  
  theme(legend.position="none",
        axis.line = element_line(size = 0.25, linetype = "solid"),
        axis.title.y = element_text(size=14),
        axis.title.x = element_text(size=14),
        axis.text.x = element_text(color="black",size = 12,angle=0),
        axis.text.y = element_text(color="black",angle=0, size = 12))+
  
  xlab("") + ylab("Platelets")

d

#############################################################################

plot_all <-ggarrange(a,b,c,d, labels = c("A","B","C","D"))

ggsave("Figure1.jpg", plot = plot_all, dpi= 600, width = 10, height = 10, units="in")




