
#recuperar memoria ram
rm(list = ls())
#.rs.restartR()
library(arsenal)
library(foreign) # llamar bases de datos de tipo SPSS++++
library(finalfit)
library(dplyr)
library(tidyverse)

library(tibble) # for rownames_to_column() function
library(stringr) # for str_squish()
library(flextable)
library(officer)
library(forcats)
library(tableone)

library(grid)
library(forestploter)
library(forstringr)
library(ggplot2)
library(scales)
library(ggpubr)
library(ggprism)
library(cowplot)


#source("customtab.R")
#llamar base de datos spss
data<-read.spss("0_BASE_HIV_Fake.sav", use.value.labels = TRUE, to.data.frame = TRUE) 


# crear la  variable estudio
data <- data %>%
  mutate(
    HCV_infection = case_when(
      G_LAB == "VIH/VHC" ~ "VIH/VHC",
      G_LAB %in% c("VIH", "VIH/VHB", "VIH/VHC/VHB") ~ "HIV/hepatitis"
    ),
    HCV_infection = factor(HCV_infection, levels = c("HIV/hepatitis","VIH/VHC"))
  )


table(data$HCV_infection)
#---------------------------------------------------

explanatory = c("Gender","Age","IVSA",
                "IDUs",
                "MSM"	,"Bloodtransfusion","Surgery","Tattooing","Bodypiercing","Acupunture","peopleimprisoned","Healthcareworker","Sexualworker","IVSA_class"
)
explanatory_multi = c("IDUs",#"Education",
                      "Bloodtransfusion",
                      "Surgery"	,
                      "Sexualworker","Tattooing","peopleimprisoned","IVSA_class"
)
explanatory_multi2 = c("IDUs",#"Education",
                      "Bloodtransfusion",
                      "Surgery"	,
                      "Sexualworker","Tattooing","peopleimprisoned","IVSA_class"
)

dependent = 'HCV_infection'

# Separate tables
data %>%
  summary_factorlist(dependent, 
                     explanatory, fit_id=TRUE) -> example.summary

example.summary

data %>%
  glmuni(dependent, explanatory) %>%
  fit2df(estimate_suffix=" (univariable)") -> example.univariable

example.univariable

data %>%
  glmmulti(dependent, explanatory_multi) %>%
  fit2df(estimate_suffix=" (multivariable)") -> example.multivariable

example.multivariable

data %>%
  glmmulti(dependent, explanatory_multi2) %>%
  fit2df(estimate_suffix=" (multivariable2)") -> example.multilevel
example.multilevel

# Pipe together
example.summary %>%
  finalfit_merge(example.univariable) %>%
  finalfit_merge(example.multivariable) %>%
  finalfit_merge(example.multilevel, last_merge = TRUE) %>%
  dependent_label(data, dependent, prefix="") -> t8 # place dependent variable label
t8

t9<-knitr::kable(t8, row.names=FALSE, align=c("l", "l", "r", "r", "r", "r", "r"))
t9

#write2word(t9,"OR_TABLE_LST") # exportar tabla en word, yo recomiendo este formato porque se puede transformar a excel


#--------------------------------------------------------------------------------------------------------------------
#make table for the interpretation
library(dplyr)
library(finalfit)
library(stringr)
library(flextable)
library(officer)

# Optional: custom defaults
customtab_defaults <- function(){
  set_flextable_defaults(
    font.family = "Times New Roman",
    font.size = 10,
    border.color = "black"
  )
}

customtab_defaults()

# Create combined table and format it
flextable_combined <- data %>%
  summary_factorlist(dependent, explanatory, fit_id=TRUE) %>%
  finalfit_merge(
    data %>% glmuni(dependent, explanatory) %>% fit2df(estimate_suffix=" (univariable)")
  ) %>%
  finalfit_merge(
    data %>% glmmulti(dependent, explanatory_multi) %>% fit2df(estimate_suffix=" (multivariable)")
  ) %>%
  finalfit_merge(
    data %>% glmmulti(dependent, explanatory_multi2) %>% fit2df(estimate_suffix=" (multivariable2)"),
    last_merge = TRUE
  ) %>%
  dependent_label(data, dependent, prefix="") %>%
  as.data.frame() %>%
  rename(Variable = 1) %>%
  { 
    header <- str_squish("Table 1. Risk Factors associated with HCV infection among HIV patients from Wester Mexico")
    footer <- str_squish("(1) Chi-squared or Fisher's exact test; (2) Mann-Whitney test")
    
    flextable(.) %>%
      add_header_lines(header) %>%
      add_footer_lines(footer) %>%
      bold(i = 1, part = "header") %>%
      hline_top(part = "header", border = fp_border(color = "red", width = 3, style = "solid")) %>%
      hline(i = 1, part = "header", border = fp_border(color = "black", width = 0.25, style = "solid")) %>%
      hline_top(part = "body", border = fp_border(color = "black", width = 0.25, style = "solid")) %>%
      hline_bottom(part = "body", border = fp_border(color = "black", width = 0.25, style = "solid")) %>%
      hline_bottom(part = "footer", border = fp_border(color = "black", width = 0.25, style = "solid")) %>%
      border_inner_h(part = "body", border = fp_border(color = "black", width = 0.25, style = "dotted")) %>%
      autofit(part = "body") %>%
      bg(part = "body", bg = "#f5f5f5") %>%
      align(part = "all", align = "center") %>%
      align(j = 1, part = "all", align = "left")
  }

flextable_combined


#-------------------------------------------------------------------------------------------------------------------
# Convert to dataframe to plot


#PLot
data %>%
  or_plot(dependent, explanatory)


# Convert to dataframe
tab1_df <- as.data.frame(example.univariable)
tab1_df

tab1_df3 <- tab1_df %>% 
  mutate(
    OR = as.numeric(str_extract(`OR (univariable)`, "\\d+\\.\\d+")),
    lower = as.numeric(str_match(`OR (univariable)`, "\\(([-\\d.]+)-")[, 2]),
    upper = as.numeric(str_extract(`OR (univariable)`, "(?<=-)[\\d.-]+")),
    p_value = as.numeric(str_extract(`OR (univariable)`, "(?<=p[=<>])[0-9.]+")),
    p_value_label = str_extract(`OR (univariable)`, "p[=<>]\\d+\\.\\d+"))
  

tab1_df3


# Create a data frame for the forest plot
forest_df <- data.frame(
  Variablex = factor(tab1_df3$explanatory),
  OR = tab1_df3$OR,
  lower = tab1_df3$lower,
  upper = tab1_df3$upper,
  p_value = tab1_df3$p_value,
  p_value_label = tab1_df3$p_value_label
  
)
forest_df
forest_dfx<- forest_df %>% mutate(Variable=recode(Variablex, 'GenderMale'='Gender (Male)', 'IDUsPRESENTE'='IDUs','EducationBasic/none'='Education (Basic/none)',
                                                   "MSMPRESENTE" = "MSM","BloodtransfusionPRESENTE"="Blood transfusion",
                                                   "SurgeryPRESENTE"="Surgery", "TattooingPRESENTE"="Tattooing",
                                                   "BodypiercingPRESENTE"="Body piercing", "HemodialysisPRESENTE"="Hemodialysis",
                                                   "AcupunturePRESENTE"="Acupunture","peopleimprisonedPRESENTE"="Imprisonment",
                                                   "HealthcareworkerPRESENTE"="Healthcare worker","SexualworkerPRESENTE"="Sexual worker",
                                                   "Sexual_promiscuityPRESENTE"="Sexual promiscuity",
                                                  "IVSA_class<=17.5 years"= "Onset of sexual life (≤17.5 years)"
                                                   
                                                   ))
                                                                                  
forest_dfx



# Order the data frame by the OR values

# Create the forest plot using ggplot2 with sorted OR values
plt<-ggplot(forest_dfx, aes(x = OR, y = reorder(Variable, OR))) +
  geom_point(color="#C84547") +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2,size = 0.25, color="darkblue") +
  geom_vline(xintercept = 1, linetype = "dashed", color="grey", alpha=0.8) +
  geom_text(aes(label = paste0(round(OR, 2), " (", round(lower, 2), "-", round(upper, 2), ") ",p_value_label)), 
            #hjust = -0.1,
            vjust= -1,
            size = 3.5) +
  scale_x_continuous(trans='log10')+
  
 # scale_y_discrete(guide = guide_prism_bracket(outside = FALSE))+
  
  labs(x = "Odds Ratio (95% IC, log scale)", y = "Risk factor (Univariate)") +
theme_classic()+
  theme(#legend.position="right",
    axis.line = element_line(size = 0.25, linetype = "solid"),
        axis.text.x = element_text(face="bold", color="black",angle=0, size = 11),
        axis.text.y = element_text(face="bold", color="black",angle=0, size = 11),
    axis.title.x = element_text(size = 11),  # Change x-axis title size
    axis.title.y = element_text(size = 11))  # Change y-axis title size)


plt


#multivariado


# Convert to dataframe
tab2_df <- as.data.frame(example.multilevel)
tab2_df

tab2_df3 <- tab2_df %>% 
  mutate(
    OR = as.numeric(str_extract(`OR (multivariable2)`, "\\d+\\.\\d+")),
    lower = as.numeric(str_match(`OR (multivariable2)`, "\\(([-\\d.]+)-")[, 2]),
    upper = as.numeric(str_extract(`OR (multivariable2)`, "(?<=-)[\\d.-]+")),
    p_value = as.numeric(str_extract(`OR (multivariable2)`, "(?<=p[=<>])[0-9.]+")),
    p_value_label = str_extract(`OR (multivariable2)`, "p[=<>]\\d+\\.\\d+"))


tab2_df3


# Create a data frame for the forest plot
forest_df2 <- data.frame(
  Variablex = factor(tab2_df3$explanatory),
  OR = tab2_df3$OR,
  lower = tab2_df3$lower,
  upper = tab2_df3$upper,
  p_value = tab2_df3$p_value,
  p_value_label = tab2_df3$p_value_label
  
)
forest_df2
forest_dfx2<- forest_df2 %>% mutate(Variable=recode(Variablex, 'GenderMale'='Gender (Male)', 'IDUsPRESENTE'='IDUs','EducationBasic/none'='Education (Basic/none)',
                                                  "MSMPRESENTE" = "MSM","BloodtransfusionPRESENTE"="Blood transfusion",
                                                  "SurgeryPRESENTE"="Surgery", "TattooingPRESENTE"="Tattooing",
                                                  "BodypiercingPRESENTE"="Body piercing", "HemodialysisPRESENTE"="Hemodialysis",
                                                  "AcupunturePRESENTE"="Acupunture","peopleimprisonedPRESENTE"="Imprisonment",
                                                  "HealthcareworkerPRESENTE"="Healthcare worker","SexualworkerPRESENTE"="Sexual worker",
                                                  "Sexual_promiscuityPRESENTE"="Sexual promiscuity",
                                                  "IVSA_class<=17.5 years"= "Onset of sexual life (≤17.5 years)"
                                                  
                                                  
                                                  
))

forest_dfx2



# Order the data frame by the OR values

# Create the forest plot using ggplot2 with sorted OR values
plt2<-ggplot(forest_dfx2, aes(x = OR, y = reorder(Variable, OR))) +
  geom_point(color="#C84547") +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2,size = 0.25, color="darkblue") +
  geom_vline(xintercept = 1, linetype = "dashed", color="grey",alpha=0.8) +
  geom_text(aes(label = paste0(round(OR, 2), " (", round(lower, 2), "-", round(upper, 2), ") ",p_value_label)), 
            #hjust = -0.1,
            vjust= -1.5,
            size = 3.5) +
  scale_x_continuous(trans='log10')+
  
  #scale_y_discrete(guide = guide_prism_bracket(outside = FALSE))+
  
  
  labs(x = "Odds Ratio (95% IC, log scale)", y = "Risk factor (Multivariate)") +
  theme_classic()+
  theme(#legend.position="right",
    axis.line = element_line(size = 0.25, linetype = "solid"),
    
    axis.text.x = element_text(face="bold", color="black",angle=0, size = 11),
    axis.text.y = element_text(face="bold", color="black",angle=0, size = 11),
    axis.title.x = element_text(size = 11),  # Change x-axis title size
    axis.title.y = element_text(size = 11))  # Change y-axis title size)


plt2

ggarrange(plt, plt2)

