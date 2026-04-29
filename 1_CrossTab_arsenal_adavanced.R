#recuperar memoria ram
rm(list = ls())
#.rs.restartR()

library(arsenal)
library(foreign) # llamar bases de datos de tipo SPSS++++
library(finalfit)
library(dplyr)

library(tibble) # for rownames_to_column() function
library(stringr) # for str_squish()
library(flextable)
library(officer)
library(forcats)
library(tableone)
#source("customtab.R")

#llamar base de datos spss
data<-read.spss("3_BASE_HIV_C.sav", use.value.labels = TRUE, to.data.frame = TRUE) 

head(data)
#summary(data)analisis general
# craer una tabla resumen, bajo los criterios de la libreria arsenal
my_controls<- tableby.control(
  test=T,
  total = T,
  numeric.test = "kwt", cat.test = "chisq", # pruebas estadisticas dependiendo si son numeros o categorias (fequencias)
  numeric.stats = c("meansd", "medianq1q3", "range", "Nmiss2"), # valores para calcular
  cat.stats = c("countpct", "Nmiss2"),
  stats.labels = list(
    meansd= "Mean (SD)", # valores numericos expresados en media y desv est
    medianq1q3= "Median (Q1, Q3)", # expresion alternativa en mediana y cuartil q1 y q3, q2, es la mediana
    range= " Min - Max", # mostrar tambien los rangos
    Nmiss2= "Missing" # mostraran los datos perdidos, es el tratamiento que les da la libreria arsenal
  )
)

#??tableby.control

# comandos para crear las etiquetas de filas de la tabla, en este caso mustrara el SEXO, EDAD y carga viral segun la base de spss
my_labels <- list(
  Gender= "Gender",
  Age= "Age (year)",
  Civil_status="Civil status",
  DIABETES="Diabetes",
  OB_SP= "Obesity/overweight",
  CV_VIH_UImL="HIV viral load (IU/mL)",
  HCV= "HCV infection",
  ALT="ALT IU/L",
  AST="AST IU/L",
  GGT="GGT IU/L",
  GENOTYPE_BY_POLY= "HBV genotypes",
  Alkalin_phosfatase="ALP IU/L",
  Platelets="Platelets cells/µL",
  Albumin="Albumin g/dL",
  CD4 = "CD4 cells/mm3",
  CD8=" CD8 cells/mm3",
  APRIINDEX="APRI value",
  FIB4_Score="FIB4 value",
  Kpa_2="Liver stiffness (Kpa)",
  Liver_Disease="Liver inflammation",
  APRI="APRI class",
  FIB4="FIB4 class",
  Liver_stiffness_class1="Liver stiffness class",
  Genotype_B="HBV genotypes",
  Genotype_D="HBV recombinants",
  GENOTYPEBYPHYLO="HBV genotypes",
  HCV_viral_load="HCV viral load (IU/mL)",
  HIV_Viral_load= "HIV viral load (IU/mL)",
  HBV_CODE="Hepatitis B status",
  HCV_GEN_CODE = "HCV genotypes",
  Sexual_preferencel="Sexual preference",
  ALT_Unidad = ("ALT IU/L"),
  AST_Unidad = ("AST IU/L"),
  GGT_unidad = ("GGT IU/L"),
  Platelest_unidad = ("Platelets count/µL")
)

# se crea el objeto donde se guardara la tabla 
table_two <- tableby(HCV_STATUS~ Gender+Age+Education+Civil_status+Sexual_preferencel+DIABETES+OB_SP+HBV_CODE+
                       CD4+CD8+
                       ALT_Unidad+AST_Unidad+GGT_unidad+Platelest_unidad+HIV_Viral_load+HCV_viral_load+HCV_GEN_CODE, # VARIABLES PARA INCLUIR
                     data = data,# es el objeto donde estan guardados los datos
                     control = my_controls,# CONTROLES PARA ESTADISTICA POR CADA VARIABLE
                     total=TRUE, # control son los parametros que se calcularan para cada variable por grupos de estudio
                     total.pos="before"	#before or after, es la posicion de la columna total
)

# guardar tabla en un objeto previo a exportar tabla ---tableby---
tab<- summary(table_two, labelTranslations= my_labels, text = TRUE, pfootnote = TRUE, digits=1, digits.pct = 1L,
              title= "Summary Statistic") 

tab

# Convert to dataframe
tab1_df <- as.data.frame(tab)

tab1_df


# Renombrar la columna 1
tab1_df2 <- tab1_df %>%   rename(Variable = 1,)

tab1_df2
#Crear encabezado
header <- str_squish(str_remove("Table 1. Sociodemographic and clinical characteristics of study population with HIV", "\n"))

# Crear pie de tabla
footer <- str_squish(str_remove("(1) Chi-squared or Fisher's exact test; (2) Mann-Whitney test", "\n"))

#Configurar tipo de letra, tamano de letra color del borde
customtab_defaults <- function(){
  set_flextable_defaults(font.family = "Times new roman",
                         font.size = 10,
                         border.color = "black")
}

# Set custom_tab() defaults
customtab_defaults()
#custome advanced
######### Create default BioAVR table from dataframe
#
# Dependencies : dplyr, flextable, officer
#
custom_tab <- function(df, header, footer){
  flextable(df) %>%
    add_header_lines(header) %>%
    add_footer_lines(footer) %>%
    bold(i = 1, part = "header") %>%
    hline_top(part = "header",
              border = fp_border(color = "red",
                                 width = 3,
                                 style = "solid")) %>%
    hline(i = 1,
          part = "header",
          border = fp_border(color = "black",
                             width = 0.25,
                             style = "solid")) %>%
    hline_top(part = "body",
              border = fp_border(color = "black",
                                 width = 0.25,
                                 style = "solid")) %>%
    hline_bottom(part = "body",
                 border = fp_border(color = "black",
                                    width = 0.25,
                                    style = "solid")) %>%
    hline_bottom(part = "footer",
                 border = fp_border(color = "black",
                                    width = 0.25,
                                    style = "solid")) %>%
    border_inner_h(part = "body",
                   border = fp_border(color = "black",
                                      width = 0.25,
                                      style = "dotted")) %>%
    autofit(part = "body") %>%
    bg(part = "body", bg = "#f5f5f5") %>%
    align(part = "all", align = "center") %>%
    align(j = 1, part = "all", align = "left")
}
# Create the flextable object
flextable_1 <- custom_tab(tab1_df2, header, footer)
flextable_1

# Save as word .docx
save_as_docx(flextable_1, path = "table_1.docx",
             pr_section =
               prop_section(page_size = page_size(orient = "portrait"),
                            type = "continuous"))
