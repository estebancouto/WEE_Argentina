# ============================================================================
# EEO (Encefalitis Equina Occidental) Analysis - SADI Study
# Descriptive and Statistical Analysis Script
# ============================================================================
# Author: Esteban M. Couto
# Date: 2026-08-21
# Purpose: Complete analysis of EEO patient data with tables, visualizations,
#          and logistic regression models for mortality and severity prediction
# ============================================================================

# Clean environment
rm(list = ls())

# ============================================================================
# 1. LIBRARIES AND SETTINGS
# ============================================================================

library(dplyr)
library(stringr)
library(lubridate)
library(ggplot2)
library(gridExtra)
library(tableone)
library(kableExtra)
library(arsenal)
library(gtsummary)
library(flextable)
library(corrplot)
library(tidyr)

# Set working directory
setwd("C:/Users/pc/Google Drive/SADI/EEO/EEO/Carpeta_EEO/")

# ============================================================================
# 2. LOAD DATA
# ============================================================================

EEO_analisis <- read.csv2("Base_EEO_Corte1.csv")

# ============================================================================
# 3. DEFINE VARIABLE LISTS FOR ANALYSIS
# ============================================================================

# Demographic variables
Demograficas <- c(
  "Ocupacion", "rural_motivo", "Edad", "Sexo", "Rural", 
  "Motivo_Rural", "Equinos", "Provincia_Residencia"
)

Demograficas_factor <- c(
  "Ocupacion", "rural_motivo", "Sexo", "Rural", "Motivo_Rural", 
  "Equinos", "Provincia_Residencia"
)

# Timeline variables (days from first symptoms)
Fechas <- c("Dias_prodromo", "Dias_internacion", "Dias_alta", "Dias_UTI")

# Comorbidities
Comorbilidades <- c(
  "Obesidad", "Diabetes", "HTA", "Ins_cardiaca", "Cirrosis", 
  "EPOC", "Inmunocompromiso", "Desnutricion", "ERC", "Enf_neurologica"
)

otras_comorbilidades <- setdiff(Comorbilidades, "HTA")

# Clinical presentation (multiple time points)
clinica <- c(
  "Fiebre", "Mioartralgias", "Astenia", "Vomitos", "Diarrea", 
  "Cefalea", "Neurologicos", "Glasgow"
)

clinica_ingreso <- paste0(clinica, "_ingreso")
clinica_internacion <- paste0(clinica, "_internacion")
clinica_alta <- paste0(clinica, "_alta")
clinica_post_alta <- paste0(clinica, "_post_alta")

# Neurological symptoms (comprehensive list)
Sint_Neuro <- c(
  "Convulsiones", "Foco_motor", "Facial_motor", "Braquial_motor", 
  "Crural_motor", "Foco_sensitivo", "Facial_sensitivo", "Braquial_sensitivo", 
  "Crural_sensitivo", "Afasia", "Afasia_tipo", "Extrapiramidal", "Temblores", 
  "Rigidez", "Marcha", "Cerebeloso", "Ataxia", "Dismetria", "Mareos", 
  "Pares_craneales", "Hipogloso", "Espinal", "Neumogástrico", "Glosofaríngeo", 
  "Acústico", "Facial_periferica", "MOE", "Trigémino", "Patético", "MOC", 
  "Optico", "Olfatorio", "Meningeo", "Cognitivo", "Amnesia", "Demencia", 
  "Psiquiatrico", "Ansiedad", "Depresion"
)

Sint_Neuro_ingreso <- paste0(Sint_Neuro, "_ingreso")
Sint_Neuro_internacion <- paste0(Sint_Neuro, "_internacion")
Sint_Neuro_alta <- paste0(Sint_Neuro, "_alta")
Sint_Neuro_post_alta <- paste0(Sint_Neuro, "_post_alta")

# Diagnostic methods
Diagnostico <- c(
  "IgM_suero", "PCR_LCR", "Neutralización", "IgM_LCR", 
  "TAC.y", "RM_realizada", "RM_patológica"
)

# Laboratory variables
Laboratorio <- c(
  "Globulos_Blancos", "Plaquetas", "GOT", "GPT", "LDH", "Coagulograma", 
  "Celularidad_LCR", "Linfocitos_LCR", "Neutrofilos_LCR", "Glucorraquia", 
  "Relación_Glucorraquia", "Proteinorraquia", "Gram_LCR"
)

Laboratorio_ingreso <- paste0(Laboratorio, "_ingreso")
Laboratorio_internacion <- paste0(Laboratorio, "_internacion")
Laboratorio_alta <- paste0(Laboratorio, "_alta")
Laboratorio_post_alta <- paste0(Laboratorio, "_post_alta")

# CSF variables
LCR <- c(
  "Celularidad_LCR", "Linfocitos_LCR", "Neutrofilos_LCR", "Glucorraquia", 
  "Relación_Glucorraquia", "Proteinorraquia", "Gram_LCR"
)

# Severity markers
Gravedad <- c(
  "Ins_renal", "Clearence", "Dialisis", "ARM", "ARM_dias", "UTI", 
  "UTI_dias", "UTI_fecha", "IACS", "NIH", "Bacteremia", "ITU"
)

Gravedad_ingreso <- paste0(Gravedad, "_ingreso")
Gravedad_internacion <- paste0(Gravedad, "_internacion")
Gravedad_post_alta <- paste0(Gravedad, "_post_alta")
Gravedad_total <- paste0(Gravedad, "_total")

# Evolution outcomes
Evolucion <- c("Evolucion", "Obito_EEO", "Grave")

# Imaging findings
Imagenes <- list(
  "TAC.y", "TAC_patologica", "TAC_secuela", "TAC_aguda", 
  "TAC_supratentorial", "TAC_infratentorial", "TAC_supra_infra", 
  "TAC_hipodensidad", "TAC_edema", "TAC_sust_blanca", "TC_ Ganglios_base", 
  "RM_realizada", "RM_patológica", "RM_secuela_previa", "RM_patología_aguda", 
  "RM_Supratentorial_exclusivo", "RM_Infratentorial_exclusivo", 
  "RM_Supra_e_infratentorial", "RM_cortical", 
  "RM_sustancia_blanca_profunda/periventricular", "RM_tálamo_y_ganglio_de_la_base", 
  "RM_hiperintensas_T2_y_FLAIR", "RM_refuerzo_con_gadolinio", 
  "RM_signos_de_isquemia_aguda", "RM_compromiso_de_senos_venosos", 
  "RM_depósitos_de_hemosiderina"
)

# ============================================================================
# 4. DATA CLEANING AND PREPARATION
# ============================================================================

# 4.1 Create composite diagnostic variable
EEO_analisis <- EEO_analisis %>%
  mutate(
    Neutralización = case_when(
      Neutralización_1era == "Reactivo" | Neutralización_2da == "Reactivo" ~ "Reactivo",
      Neutralización_1era == "No reactivo" & 
        (Neutralización_2da == "No reactivo" | Neutralización_2da == "No realizado") ~ "No Reactivo",
      TRUE ~ NA_character_
    )
  )

# 4.2 Handle low frequency categories in demographic variables
# Group categories with <10% frequency into "Otros"
EEO_analisis <- EEO_analisis %>%
  mutate(across(
    all_of(Demograficas_factor),
    ~ {
      prop <- prop.table(table(.))
      low_categories <- names(prop[prop < 0.1])
      x <- as.character(.)
      x[x %in% low_categories] <- "Otros"
      factor(x, levels = names(sort(table(x), decreasing = TRUE)))
    }
  ))

# 4.3 Create comorbidity indicator variables
EEO_analisis <- EEO_analisis %>%
  mutate(
    Comorbilidad = if_else(
      rowSums(across(all_of(Comorbilidades), ~ . == "Si"), na.rm = TRUE) > 0,
      "Si", "No"
    ),
    Comorbilidad_No_HTA = if_else(
      rowSums(across(all_of(otras_comorbilidades), ~ . == "Si"), na.rm = TRUE) > 0,
      "Si", "No"
    )
  )

# 4.4 Clean timeline variables (remove invalid values)
EEO_analisis <- EEO_analisis %>%
  mutate(
    Dias_prodromo_2 = if_else(
      Dias_prodromo >= 0 & Dias_prodromo <= 10, 
      Dias_prodromo, NA_real_
    ),
    Dias_internacion_2 = if_else(
      Dias_internacion >= 0 & Dias_internacion <= 10, 
      Dias_internacion, NA_real_
    ),
    Dias_alta_2 = if_else(Dias_alta > 0, Dias_alta, NA_real_),
    Dias_UTI_2 = if_else(Dias_UTI > 0, Dias_UTI, NA_real_)
  )

# 4.5 Create Glasgow severity categories
EEO_analisis <- EEO_analisis %>%
  mutate(
    Glasgow_ingreso = case_when(
      as.numeric(as.character(Glasgow_ingreso)) < 9 ~ "<9",
      as.numeric(as.character(Glasgow_ingreso)) %in% 9:14 ~ "9-14",
      as.numeric(as.character(Glasgow_ingreso)) == 15 ~ "15",
      TRUE ~ NA_character_
    )
  )

# 4.6 Create laboratory abnormality variables
EEO_analisis <- EEO_analisis %>%
  mutate(
    # Leucocytosis (>12000) and leukopenia (<4000)
    leucocitosis = case_when(
      is.na(Globulos_Blancos_ingreso) ~ NA_character_,
      as.numeric(Globulos_Blancos_ingreso) > 12000 ~ "Leucocitosis",
      as.numeric(Globulos_Blancos_ingreso) < 4000 ~ "Leucopenia",
      TRUE ~ "Normal"
    ),
    leucocitosis_2 = case_when(
      is.na(Globulos_Blancos_ingreso) ~ NA_character_,
      as.numeric(Globulos_Blancos_ingreso) > 12000 ~ "Si",
      TRUE ~ "No"
    ),
    # Thrombocytopenia: mild (<150000 & >100000), moderate (<100000)
    plaquetopenia = case_when(
      is.na(Plaquetas_ingreso) ~ NA_character_,
      as.numeric(Plaquetas_ingreso) < 150000 & as.numeric(Plaquetas_ingreso) > 100000 ~ "Leve",
      as.numeric(Plaquetas_ingreso) < 100000 ~ "Moderada",
      TRUE ~ "Normal"
    ),
    plaquetopenia_2 = case_when(
      is.na(Plaquetas_ingreso) ~ NA_character_,
      as.numeric(Plaquetas_ingreso) < 150000 ~ "Si",
      TRUE ~ "No"
    ),
    # Elevated transaminases (GOT >40 or GPT >40)
    transaminasas = case_when(
      is.na(GOT_ingreso) | is.na(GPT_ingreso) ~ NA_character_,
      as.numeric(GOT_ingreso) > 40 | as.numeric(GPT_ingreso) > 40 ~ "Si",
      TRUE ~ "No"
    )
  )

# 4.7 CSF analysis variables
EEO_LCR <- EEO_analisis %>%
  filter(Proteinorraquia_mg.dl < 300) %>%
  mutate(
    predominio_linfo = case_when(
      Linfocitos_LCR_ingreso >= 60 ~ "Si",
      Linfocitos_LCR_ingreso < 60 ~ "No",
      TRUE ~ NA_character_
    ),
    Relacion_Gluco_ingreso = case_when(
      Relación_Glucorraquia_ingreso < 0.6 | 
        (Relación_Glucorraquia_ingreso > 10 & Relación_Glucorraquia_ingreso < 60) ~ "Si",
      (Linfocitos_LCR_ingreso > 0.6 & Relación_Glucorraquia_ingreso <= 10) | 
        Relación_Glucorraquia_ingreso >= 60 ~ "No",
      TRUE ~ NA_character_
    ),
    LCR_patologico_ingreso = case_when(
      is.na(Proteinorraquia_mg.dl) | is.na(Relacion_Gluco_ingreso) | 
        is.na(Celularidad.ml) ~ NA_character_,
      Proteinorraquia_mg.dl > 60 | Relacion_Gluco_ingreso == "Si" | 
        Celularidad.ml > 5 ~ "Si",
      TRUE ~ "No"
    ),
    Proteinorraquia = if_else(Proteinorraquia_mg.dl > 60, "Si", "No"),
    Celularidad = if_else(Celularidad.ml > 5, "Si", "No")
  )

# 4.8 Create outcome analysis dataset with clean diagnostic variables
EEO_diagnostico <- EEO_analisis %>%
  mutate(
    across(
      c("IgM_suero", "PCR_LCR", "Neutralización", "IgM_LCR", "TAC.y", "RM_realizada"),
      ~ ifelse(. %in% c("No realizada", NA), NA, .)
    ),
    Tecnica_diagnostica = case_when(
      PCR_LCR == "Reactivo" ~ "PCR_LCR",
      Neutralización == "Reactivo" ~ "Neutralización",
      IgM_LCR == "Reactivo" ~ "IgM_LCR",
      IgM_suero == "Reactivo" ~ "IgM_suero",
      TRUE ~ NA_character_
    ),
    Tecnica_imagen = case_when(
      RM_realizada == "SI" ~ "RM",
      TAC.y == "SI" ~ "TAC",
      TRUE ~ NA_character_
    )
  )

# 4.9 Create mortality outcome analysis dataset
EEO_obito <- EEO_analisis %>%
  mutate(
    Grave = factor(Grave),
    Obito_analisis = factor(ifelse(Evolucion == "Óbito", "Si", "No")),
    Edad = as.numeric(as.character(Edad)),
    Dias_prodromo = as.numeric(as.character(Dias_prodromo)),
    Dias_internacion = as.numeric(as.character(Dias_internacion)),
    Globulos_Blancos_ingreso = as.numeric(Globulos_Blancos_ingreso),
    Glasgow_ingreso = as.numeric(as.character(Glasgow_ingreso)),
    # Convert factor variables to numeric for modeling
    Sexo = factor(Sexo),
    Comorbilidad = factor(Comorbilidad),
    Comorbilidad_No_HTA = factor(Comorbilidad_No_HTA),
    Neurologicos_ingreso = factor(Neurologicos_ingreso),
    Meningeo_ingreso = factor(Meningeo_ingreso),
    Cognitivo_ingreso = factor(Cognitivo_ingreso),
    Convulsiones_ingreso = factor(Convulsiones_ingreso),
    Extrapiramidal_ingreso = factor(Extrapiramidal_ingreso),
    Afasia_ingreso = factor(Afasia_ingreso),
    Glasgow_menor_a_9 = factor(Glasgow_menor_a_9),
    Glasgow_menor_a_15 = factor(Glasgow_menor_a_15),
    ARM_total = factor(ARM_total),
    TAC_aguda_2 = factor(case_when(
      TAC_aguda == "SI" ~ "Si",
      TAC_aguda == "NO" ~ "No",
      TAC_patologica == "NO" ~ "No",
      TRUE ~ NA_character_
    )),
    RM_patología_aguda_2 = factor(case_when(
      RM_patología_aguda == "SI" ~ "Si",
      RM_patología_aguda == "NO" ~ "No",
      RM_patológica == "NO" ~ "No",
      TRUE ~ NA_character_
    )),
    Imagen_realizada = factor(case_when(
      RM_realizada == "SI" | TAC.y == "SI" ~ "Si",
      RM_realizada == "NO" | TAC.y == "NO" ~ "No",
      TRUE ~ NA_character_
    )),
    Imagen_patologica_aguda = factor(case_when(
      Imagen_realizada == "Si" & RM_patología_aguda == "SI" ~ "Si",
      Imagen_realizada == "Si" & TAC_aguda == "SI" ~ "Si",
      Imagen_realizada == "Si" & RM_secuela_previa == "SI" ~ "No",
      Imagen_realizada == "Si" & TAC_secuela == "SI" ~ "No",
      Imagen_realizada == "Si" & TAC_patologica == "NO" ~ "No",
      Imagen_realizada == "Si" & RM_patológica == "NO" ~ "No",
      Imagen_realizada == "No" ~ NA_character_,
      TRUE ~ NA_character_
    )),
    Proteinorraquia_2 = case_when(
      as.numeric(Proteinorraquia_mg.dl) >= 300 ~ NA_real_,
      as.numeric(Proteinorraquia_mg.dl) < 300 ~ as.numeric(Proteinorraquia_mg.dl),
      TRUE ~ NA_real_
    ),
    IACS = factor(IACS)
  )

# 4.10 Create severity analysis subsets
EEO_analisis_clinica <- EEO_analisis %>%
  mutate(Glasgow_ingreso = as.numeric(as.character(Glasgow_ingreso)))

EEO_analisis_neuro <- EEO_analisis %>%
  filter(Neurologicos_ingreso == "Si")

EEO_analisis_secuela <- EEO_analisis %>%
  filter(Evolucion == "Secuelas neurológicas")

EEO_secuela <- EEO_obito %>%
  filter(Obito_analisis == "No") %>%
  mutate(Evolucion = factor(Evolucion))

EEO_IACS_Graves <- EEO_obito %>%
  filter(Grave == "Si")

EEO_IACS_Graves <- EEO_IACS_Graves %>%
  mutate(Obito_EEO = if_else(is.na(Obito_EEO), "No", Obito_EEO))

cat("Data preparation completed successfully.\n")
cat("Total patients:", nrow(EEO_analisis), "\n")
