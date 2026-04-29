## Clase bioinformatica en medicina 
## 27.08.2025 
## TareaClase1: creacion de Boxplot, pie chart, bar plot, stacked bar chart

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
data<-read.spss("0_BASE_HIV_Fake.sav", use.value.labels = TRUE, to.data.frame = TRUE)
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
# comandos para crear las etiquetas de filas de la tabla,
# adaptadas a las variables nuevas de la base SPSS

my_labels <- list(
  n = "Identificador consecutivo",
  group_dataset = "Grupo de pertenencia (dataset)",
  VOL_B = "Volumen basal (protocolo)",
  HCV_method = "Método diagnóstico HCV",
  HCV_GEN_CODE_B = "Genotipo HCV",
  Gender = "Sexo biológico",
  Age = "Edad (años)",
  G_LAB = "Grupo diagnóstico (laboratorio)",
  viajes = "Antecedente de viajes",
  DESEMPLEADO = "Ocupación: Desempleado",
  HOGAR = "Ocupación: Hogar",
  AGRICULTOR = "Ocupación: Agricultor",
  ELEMENTAL = "Ocupación: Elemental",
  ESTUDIANTE = "Ocupación: Estudiante",
  TRABAJADORESPECIALIZADO = "Ocupación: Trabajador especializado",
  PROFESIONAL = "Ocupación: Profesional",
  SOLTERO = "Estado civil: Soltero",
  CASADO = "Estado civil: Casado",
  UNIONLIBRE = "Estado civil: Unión libre",
  VIUDO = "Estado civil: Viudo",
  DIVORCIADO = "Estado civil: Divorciado",
  Education = "Nivel educativo",
  NINGUNA = "Escolaridad: Ninguna",
  BASICA = "Escolaridad: Básica",
  MEDIASUPE = "Escolaridad: Media superior",
  SUPERIOR = "Escolaridad: Superior",
  VerylowLow = "Nivel socioeconómico: Muy bajo/Bajo",
  VERYLOW = "Nivel socioeconómico: Muy bajo",
  LOW = "Nivel socioeconómico: Bajo",
  MEDIUMLOW = "Nivel socioeconómico: Medio-bajo",
  MEDIUM = "Nivel socioeconómico: Medio",
  Bloodtransfusion = "Antecedente de transfusión",
  Surgery = "Antecedente de cirugía",
  Tattooing = "Antecedente de tatuajes",
  Bodypiercing = "Antecedente de perforaciones",
  DENTAL = "Procedimientos dentales invasivos",
  Hemodialysis = "Antecedente de hemodiálisis",
  Acupunture = "Antecedente de acupuntura",
  peopleimprisoned = "Antecedente de encarcelamiento",
  ACCESORIOS = "Uso de accesorios de riesgo",
  Healthcareworker = "Ocupación: Trabajador de la salud",
  Sexualworker = "Ocupación: Trabajador sexual",
  IVSA = "Inicio de vida sexual (edad)",
  IVSA_class = "Clasificación inicio de vida sexual",
  Homosexual = "Orientación sexual: Homosexual",
  bisexual = "Orientación sexual: Bisexual",
  hetero = "Orientación sexual: Heterosexual",
  Preference_sexual = "Preferencia sexual reportada",
  Parejas_sin_extremos = "Parejas sexuales (rango central)",
  `NO.PAREJASSEXUALES` = "Número total de parejas sexuales",
  Sexual_promiscuity = "Promiscuidad sexual",
  MSM = "Hombres que tienen sexo con hombres (MSM)",
  EJERCICIODESEXUALIDAD = "Actividad sexual (referencia)",
  USODESEXOSERVIDORAS = "Uso de servicios sexuales",
  ETS = "Enfermedades de transmisión sexual",
  PRESERVATIVO = "Uso de preservativo",
  IDUs = "Uso de drogas inyectables",
  DRINKER = "Consumo de alcohol",
  MARIHUANA = "Consumo de marihuana",
  COCAINA = "Consumo de cocaína",
  HEROÍNA = "Consumo de heroína",
  PIEDRA = "Consumo de crack (piedra)",
  SOLVENTES = "Consumo de solventes",
  PASTILLAS = "Consumo de fármacos recreativos (pastillas)",
  CRISTAL = "Consumo de metanfetaminas (cristal)",
  EXTASIS = "Consumo de éxtasis",
  LSD = "Consumo de LSD",
  kPA2 = "Rigidez hepática (kPa)",
  ESTADIO = "Estadio de fibrosis (general)",
  ESTA_COD = "Código de estadio hepático",
  Cirrosis = "Diagnóstico de cirrosis",
  DanoHepatico = "Daño hepático",
  DanoAvanzado = "Daño hepático avanzado",
  ESTADIO_F1 = "Fibrosis estadio F1",
  ESTADIO_F2 = "Fibrosis estadio F2",
  ESTADIO_F3 = "Fibrosis estadio F3",
  ESTADIO_F4 = "Fibrosis estadio F4",
  APRIINDEX = "Índice APRI",
  APRIINDEXREF1APRI1.5 = "Referencia APRI 1.5",
  apriindexref1apri1.051 = "Referencia APRI 1.0–1.5",
  TX = "Tratamiento antiviral (sí/no)",
  HIV_Viral_load = "Carga viral VIH (copias/mL)",
  Platelets = "Plaquetas (células/µL)",
  BD = "Bilirrubina directa (mg/dL)",
  BI = "Bilirrubina indirecta (mg/dL)",
  CrSmgdL = "Creatinina sérica (mg/dL)",
  GlucosamgdL = "Glucosa sérica (mg/dL)",
  ALT = "ALT (U/L)",
  ALT_more30 = "ALT > 30 U/L",
  AST = "AST (U/L)",
  AST_more30 = "AST > 30 U/L",
  GGT = "GGT (U/L)",
  GGT_Cod = "GGT (categorizado)",
  GGT_MORE45 = "GGT > 45 U/L",
  Alkalin_phosfatase = "Fosfatasa alcalina (U/L)",
  FA_MORE98 = "Fosfatasa alcalina > 98 U/L",
  DHLUIL = "LDH (U/L)",
  LDH_MORE190 = "LDH > 190 U/L",
  `PlaquetasµL` = "Plaquetas (células/µL)",
  PTL_MINUS150 = "Plaquetas < 150 ×10^3/µL",
  Total_Bilirrubin = "Bilirrubina total (mg/dL)",
  BT_MORE1.2 = "Bilirrubina total > 1.2 mg/dL",
  Albumin = "Albúmina (g/dL)",
  ALB_MINUS3.5 = "Albúmina < 3.5 g/dL",
  CD8 = "CD8 (células/µL)",
  CD4 = "CD4 (células/µL)",
  CD4_CLASS = "Clasificación CD4",
  LDLmgdL = "Colesterol LDL (mg/dL)",
  VLDLmgdL = "Colesterol VLDL (mg/dL)",
  HDLmgdL = "Colesterol HDL (mg/dL)",
  ColesterolmgdL = "Colesterol total (mg/dL)",
  TrigliceridosmgdL = "Triglicéridos (mg/dL)"
)
## Revisar tipos de variables ##
dplyr::glimpse(data)

## ================== Boxplot: ALT vs Cirrosis ==================
library(ggplot2)
library(dplyr)
library(forcats)

## 1) Normalizar variable Cirrosis
df_plot <- data |>
  mutate(
    Cirrosis = as.character(Cirrosis),
    Cirrosis = case_when(
      Cirrosis %in% c("1","Yes","SI","Sí","si","SÍ") ~ "Sí",
      Cirrosis %in% c("0","No","NO")                 ~ "No",
      TRUE                                           ~ Cirrosis
    ),
    Cirrosis = fct_relevel(factor(Cirrosis), c("No","Sí")),
    ALT_num  = suppressWarnings(as.numeric(as.character(ALT)))
  ) |>
  filter(!is.na(Cirrosis), !is.na(ALT_num))

## 2) Boxplot
p_box_alt <- ggplot(df_plot, aes(x = Cirrosis, y = ALT_num, fill = Cirrosis)) +
  geom_boxplot(width = 0.6, outlier.alpha = 0.35, outlier.stroke = 0.3) +
  labs(
    title = "ALT según cirrosis",
    x = "Cirrosis",
    y = "ALT (U/L)"
  ) +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "none",
    axis.title = element_text(face = "bold"),
    axis.text  = element_text(color = "black"),
    plot.title = element_text(face = "bold")
  )

print(p_box_alt)

## 3) Exportar (opcional, alta calidad)
# ggsave("boxplot_ALT_
# PNG
ggsave("boxplot_ALT_vs_Cirrosis.png", p_box_alt,
       width = 6, height = 5, dpi = 300)


## ================== Pie chart: Cirrosis ==================
library(ggplot2)
library(dplyr)
library(scales)
library(forcats)

## 1) Normalizar variable Cirrosis (igual que en boxplot)
df_pie <- data |>
  mutate(
    Cirrosis = as.character(Cirrosis),
    Cirrosis = case_when(
      Cirrosis %in% c("1","Yes","SI","Sí","si","SÍ") ~ "Sí",
      Cirrosis %in% c("0","No","NO")                 ~ "No",
      TRUE                                           ~ Cirrosis
    ),
    Cirrosis = fct_relevel(factor(Cirrosis), c("No","Sí"))
  ) |>
  filter(!is.na(Cirrosis)) |>
  count(Cirrosis, name = "n") |>
  mutate(
    pct   = n / sum(n),
    label = percent(pct, accuracy = 0.1)
  )

## 2) Gráfico tipo Lancet
p_pie_cirr <- ggplot(df_pie, aes(x = "", y = pct, fill = Cirrosis)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = label),
            position = position_stack(vjust = 0.5),
            size = 4) +
  labs(
    title = "Distribución de cirrosis",
    fill  = "Cirrosis"
  ) +
  theme_void(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

print(p_pie_cirr)

## 3) Exportar en alta calidad (igual que boxplot)
ggsave("pie_Cirrosis.png", p_pie_cirr, width = 6, height = 5, dpi = 300)



##### Barplot con media ± error estándar___________________________________________
library(ggplot2)
library(dplyr)
library(forcats)

## Preparar datos
df_bar <- data |>
  mutate(
    Cirrosis = as.character(Cirrosis),
    Cirrosis = case_when(
      Cirrosis %in% c("1","Yes","SI","Sí","si","SÍ") ~ "Sí",
      Cirrosis %in% c("0","No","NO")                 ~ "No",
      TRUE                                           ~ Cirrosis
    ),
    Cirrosis = fct_relevel(factor(Cirrosis), c("No","Sí")),
    TG_num = suppressWarnings(as.numeric(as.character(TrigliceridosmgdL)))
  ) |>
  filter(!is.na(Cirrosis), !is.na(TG_num)) |>
  group_by(Cirrosis) |>
  summarise(
    mean_TG = mean(TG_num, na.rm = TRUE),
    se_TG   = sd(TG_num, na.rm = TRUE)/sqrt(n())
  )

## Gráfico tipo Lancet
p_bar_TG <- ggplot(df_bar, aes(x = Cirrosis, y = mean_TG, fill = Cirrosis)) +
  geom_col(width = 0.6, color = "black") +
  geom_errorbar(aes(ymin = mean_TG - se_TG, ymax = mean_TG + se_TG),
                width = 0.15, linewidth = 0.6) +
  labs(
    title = "Triglicéridos séricos según cirrosis",
    x = "Cirrosis",
    y = "Triglicéridos (mg/dL)"
  ) +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "none",
    axis.title = element_text(face = "bold"),
    axis.text  = element_text(color = "black"),
    plot.title = element_text(face = "bold")
  )

print(p_bar_TG)
## Exportar a PNG
ggsave(
  filename = "p_bar_TG.png",
  plot     = p_bar_TG,
  width    = 6,     # en pulgadas
  height   = 5,     # en pulgadas
  dpi      = 300
)

####### Stacked Bar Plot ########__________________________
## ================== Stacked bar plot: CD4_CLASS por Cirrosis ==================
library(ggplot2)
library(dplyr)
library(forcats)

df_stack <- data |>
  mutate(
    # Normalizar variable Cirrosis
    Cirrosis = as.character(Cirrosis),
    Cirrosis = case_when(
      Cirrosis %in% c("1","Yes","SI","Sí","si","SÍ") ~ "Sí",
      Cirrosis %in% c("0","No","NO")                 ~ "No",
      TRUE                                           ~ Cirrosis
    ),
    Cirrosis = fct_relevel(factor(Cirrosis), c("No","Sí")),
    # Asegurar que CD4_CLASS es factor y ordenar categorías si aplica
    CD4_CLASS = as.factor(CD4_CLASS)
  ) |>
  filter(!is.na(Cirrosis), !is.na(CD4_CLASS)) |>
  count(Cirrosis, CD4_CLASS) |>
  group_by(Cirrosis) |>
  mutate(pct = n/sum(n))

## Gráfico stacked bar
p_stack_cd4 <- ggplot(df_stack, aes(x = Cirrosis, y = pct, fill = CD4_CLASS)) +
  geom_col(color = "black", width = 0.7) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Distribución de CD4 por cirrosis",
    x = "Cirrosis",
    y = "% dentro de cada grupo",
    fill = "CD4 (categorías)"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    axis.text  = element_text(color = "black")
  )

print(p_stack_cd4)

## Exportar a PNG 300 dpi
ggsave(
  filename = "stackedbar_CD4_vs_Cirrosis.png",  # extensión PNG
  plot     = p_stack_cd4,                       # tu objeto del gráfico
  width    = 6,                                 # ancho en pulgadas
  height   = 5,                                 # alto en pulgadas
  dpi      = 300                                # resolución
)
