# Recuperar memoria RAM
rm(list = ls())

# Librerías necesarias
library(gmodels)       # CrossTable
library(dplyr)         # Manipulación de datos
library(rstatix)       # pairwise_fisher_test y pairwise_prop_test
library(foreign)       # read.spss

# Leer datos SPSS
data <- read.spss("0_BASE_HIV_Fake.sav", use.value.labels = TRUE, to.data.frame = TRUE)

#------------------------------------------------------------------------------
# TABLA DE FRECUENCIAS: DanoAvanzado vs G_LAB

CrossTable(data$DanoAvanzado, data$G_LAB,
           digits=2,
           max.width = 5,
           expected=FALSE,
           prop.r=FALSE,
           prop.c=TRUE,
           prop.t=FALSE,
           prop.chisq=FALSE,
           chisq = TRUE,
           fisher=TRUE,
           mcnemar=FALSE,
           resid=FALSE,
           sresid=FALSE,
           asresid=FALSE,
           missing.include=FALSE,
           format=c("SPSS"),
           dnn = NULL)

# Tabla de contingencia básica
tablax <- table(data$DanoAvanzado, data$G_LAB)
print(tablax)

# Comparaciones por pares con test exacto de Fisher (p ajustado por Holm)
pairwise_fisher_test(tablax, p.adjust.method = "holm", detailed = FALSE)

# Comparaciones por pares usando proporciones (chi-squared) con Holm
pairwise_prop_test(tablax, p.adjust.method = "holm")

