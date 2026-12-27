# Western equine encephalitis in Argentina, 2023–2024
# SADI multicenter study | Analysis of the prepared cohort
#
# Run from the repository root with R >= 4.1 in a clean R session.
# Rscript WEE_analysis.R
# Rscript WEE_analysis.R /path/to/prepared.csv /path/to/results
# Required packages: dplyr, tidyr, tableone, arsenal, gtsummary, tibble, openxlsx, logistf.
# Input: one row per patient, unique record_id, semicolon delimiter, decimal comma,
# ISO dates and original Spanish field names and response codes from section A.
# For legacy Windows exports, set the environment variable WEE_ENCODING to Windows-1252.
# The analysis starts at section B. Section A and patient data are not distributed.
# Keep input files and generated results outside version control. Existing outputs
# with the same names are overwritten. Review small cell counts before sharing.

# 0. Setup ====================================
# 0.1 Packages ----
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tableone)
  library(arsenal)
  library(gtsummary)
  library(openxlsx)
  library(logistf)
})

# 0.2 Input and output paths ----
args <- commandArgs(trailingOnly = TRUE)
input_path <- if (length(args) >= 1) args[1] else file.path("data", "Base_EEO_Corte1_CORREGIDA.csv")
output_dir <- if (length(args) >= 2) args[2] else "Tablas_Rev1"
if (!file.exists(input_path)) stop("Prepared dataset not found at ", input_path)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(output_dir)) stop("Cannot create the output directory.")

# 0.3 Bivariate tables with Fisher’s exact and Kruskal–Wallis tests ----
gts_bivar <- function(data, by_var, vars) {
  data |>
    select(all_of(c(by_var, vars))) |>
    tbl_summary(
      by        = all_of(by_var),
      type = list(any_of(c("Dias_prodromo", "Dias_FIS_UTI", "Dias_Ingreso_UTI",
                           "Dias_control", "Edad")) ~ "continuous"),
      statistic = list(
        all_continuous()  ~ "{median} ({p25}\u2013{p75})",
        all_categorical() ~ "{n} ({p}%)"
      ),
      missing = "ifany"
    ) |>
    add_p(
      test = list(
        all_continuous()  ~ "kruskal.test",
        all_categorical() ~ "fisher.test"
      )
    ) |>
    add_overall() |>
    modify_header(label = "**Variable**") |>
    bold_p()
}

# 0.4 Write tables to Excel ----
add_gts_sheet <- function(wb, sheet_name, tbl) {
  addWorksheet(wb, sheet_name)
  df <- tibble::as_tibble(tbl, col_labels = TRUE)
  writeData(wb, sheet_name, df)
  setColWidths(wb, sheet_name, cols = 1:ncol(df), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

# 0.5 Age groups ----
assign_age_group <- function(df) {
  df |>
    mutate(
      Age_group = factor(
        case_when(
          is.na(Edad) ~ NA_character_,
          Edad <= 15 ~ "0-15 years",
          Edad <= 60 ~ "16-60 years",
          TRUE       ~ ">60 years"
        ),
        levels = c("0-15 years", "16-60 years", ">60 years")
      )
    )
}

table_one_to_df <- function(table_object) as.data.frame(table_object)

tableby_to_df <- function(table_object) as.data.frame(summary(table_object, digits = 2))

# 0.6 Neurologic variables by assessment time ----
neurologic_variables <- c(
  "Convulsiones", "Foco_motor", "Facial_motor", "Braquial_motor",
  "Crural_motor", "Foco_sensitivo", "Facial_sensitivo", "Braquial_sensitivo",
  "Crural_sensitivo", "Afasia", "Afasia_tipo", "Extrapiramidal", "Temblores",
  "Rigidez", "Marcha", "Cerebeloso", "Ataxia", "Dismetria", "Mareos",
  "Pares_craneales", "Hipogloso", "Espinal", "Neumogástrico", "Glosofaríngeo",
  "Acústico", "Facial_periferica", "MOE", "Trigémino", "Patético", "MOC",
  "Optico", "Olfatorio", "Meningeo", "Cognitivo", "Amnesia", "Demencia",
  "Psiquiatrico", "Ansiedad", "Depresion"
)

admission_neurologic_variables <- paste0(neurologic_variables, "_ingreso")
inpatient_neurologic_variables <- paste0(neurologic_variables, "_internacion")
discharge_neurologic_variables <- paste0(neurologic_variables, "_alta")
followup_neurologic_variables <- paste0(neurologic_variables, "_post_alta")

# B. Variables and outcomes ====================================

# Keep the source variable names and coded values to read the original study export.
cohort <- read.csv2(input_path, fileEncoding = Sys.getenv("WEE_ENCODING", "UTF-8"))
stopifnot("record_id" %in% names(cohort), !anyNA(cohort$record_id),
          !anyDuplicated(cohort$record_id))
stopifnot(all(c("Dias_FIS_UTI", "Dias_Ingreso_UTI", "Glasgow_minimo") %in% names(cohort)))

# B.1 Variable lists ----

# Demographic variables
demographic_variables <- c(
  "Ocupacion", "rural_motivo", "Edad", "Sexo", "Rural",
  "Motivo_Rural", "Equinos", "Provincia_Residencia"
)

demographic_factors <- c(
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

# Diagnostic methods
Diagnostico <- c(
  "IgM_suero", "PCR_LCR", "Neutralización", "IgM_LCR",
  "TAC", "RM_realizada", "RM_patológica"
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
  "TAC", "TAC_patologica", "TAC_secuela", "TAC_aguda",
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

# B.2 Data preparation ----

## B.2.1 Create composite diagnostic variable ----
cohort <- cohort %>%
  mutate(
    Neutralización = case_when(
      Neutralización_1era == "Reactivo" | Neutralización_2da == "Reactivo" ~ "Reactivo",
      Neutralización_1era == "No reactivo" &
        (Neutralización_2da == "No reactivo" | Neutralización_2da == "No realizado") ~ "No Reactivo",
      TRUE ~ NA_character_
    )
  )

## B.2.2 Handle low frequency categories in demographic variables ----
# Group categories with <10% frequency into "Otros"
cohort <- cohort %>%
  mutate(across(
    all_of(demographic_factors),
    ~ {
      prop <- prop.table(table(.))
      low_categories <- names(prop[prop < 0.1])
      x <- as.character(.)
      x[x %in% low_categories] <- "Otros"
      factor(x, levels = names(sort(table(x), decreasing = TRUE)))
    }
  ))

## B.2.3 Create comorbidity indicator variables ----
cohort <- cohort %>%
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

## B.2.4 Clean timeline variables (remove invalid values) ----
cohort <- cohort %>%
  mutate(
    Prodromo_0_10 = between(Dias_prodromo, 0, 10),
    Dias_internacion_2 = if_else(
      Dias_internacion >= 0 & Dias_internacion <= 10,
      Dias_internacion, NA_real_
    ),
    Dias_alta_2 = if_else(Dias_alta > 0, Dias_alta, NA_real_),
    Dias_UTI_2 = if_else(Dias_UTI > 0, Dias_UTI, NA_real_)
  )

## B.2.5 Admission Glasgow Coma Scale scores (3–8, 9–14 and 15). Other values are missing ----
cohort <- cohort %>%
  mutate(
    Glasgow_ingreso = case_when(
      as.numeric(as.character(Glasgow_ingreso)) %in% 3:8 ~ "<9",
      as.numeric(as.character(Glasgow_ingreso)) %in% 9:14 ~ "9-14",
      as.numeric(as.character(Glasgow_ingreso)) == 15 ~ "15",
      TRUE ~ NA_character_
    )
  )

## B.2.6 Create laboratory abnormality variables ----
cohort <- cohort %>%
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

## B.2.7 CSF analysis variables ----

csf_data <- cohort %>%
  ungroup() %>%
  tibble::as_tibble() %>%
  mutate(
    ID_fila = row_number(),

    # Correct data entry errors in CSF protein

    Proteinorraquia_mg.dl = if_else(
      Proteinorraquia_mg.dl >= 300,
      NA_real_,
      as.numeric(Proteinorraquia_mg.dl)
    ),

    # Availability of CSF data

    LCR_disponible = if_any(
      c(
        Proteinorraquia_mg.dl,
        Celularidad.ml,
        Linfocitos_LCR_ingreso,
        Relación_Glucorraquia_ingreso
      ),
      ~ !is.na(.x)
    ),

    # Lymphocytic predominance (≥60%)

    predominio_linfo = if_else(
      Linfocitos_LCR_ingreso >= 60, "Si", "No"
    ),

    # Elevated CSF protein (>60 mg/dL)

    Proteinorraquia = if_else(
      Proteinorraquia_mg.dl > 60, "Si", "No"
    ),

    # Pleocytosis (≥5 cells/mm³)

    Celularidad = if_else(
      Celularidad.ml >= 5, "Si", "No"
    ),

    # Absolute CSF glucose concentration (mg/dL)

    Glucorraquia_ingreso = case_when(
      Relación_Glucorraquia_ingreso > 10 ~
        as.numeric(Relación_Glucorraquia_ingreso),
      TRUE ~ NA_real_
    ),

    # CSF-to-serum glucose ratio

    Ratio_glucorraquia_ingreso = case_when(
      between(Relación_Glucorraquia_ingreso, 0, 1) ~
        as.numeric(Relación_Glucorraquia_ingreso),
      TRUE ~ NA_real_
    ),

    # Hypoglycorrhachia (<45 mg/dL and/or ratio ≤0.6)

    Hipoglucorraquia = case_when(
      Glucorraquia_ingreso < 45 |
        Ratio_glucorraquia_ingreso <= 0.6 ~ "Si",

      Glucorraquia_ingreso >= 45 |
        Ratio_glucorraquia_ingreso > 0.6 ~ "No",

      TRUE ~ NA_character_
    ),

    # Abnormal CSF findings

    LCR_patologico_ingreso = case_when(
      Proteinorraquia == "Si" |
        Hipoglucorraquia == "Si" |
        Celularidad == "Si" ~ "Si",

      Proteinorraquia == "No" &
        Hipoglucorraquia == "No" &
        Celularidad == "No" ~ "No",

      TRUE ~ NA_character_
    )
  )

## B.2.8 Create outcome analysis dataset with clean diagnostic variables ----
diagnostic_data_full <- cohort %>%
  mutate(
    across(
      c("IgM_suero", "PCR_LCR", "Neutralización", "IgM_LCR", "TAC", "RM_realizada"),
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
      TAC == "SI" ~ "TAC",
      TRUE ~ NA_character_
    )
  )

## B.2.9 Create mortality outcome analysis dataset ----
outcomes <- cohort %>%
  mutate(
    Grave = factor(Grave),
    Obito_analisis = factor(ifelse(Evolucion == "Óbito", "Si", "No")),
    Edad = as.numeric(as.character(Edad)),
    Dias_prodromo = as.numeric(as.character(Dias_prodromo)),
    Dias_internacion = as.numeric(as.character(Dias_internacion)),
    Globulos_Blancos_ingreso = as.numeric(Globulos_Blancos_ingreso),
    Glasgow_ingreso = as.factor(as.character(Glasgow_ingreso)),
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
      RM_realizada == "SI" | TAC == "SI" ~ "Si",
      RM_realizada == "NO" | TAC == "NO" ~ "No",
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

## B.2.10 Create severity analysis subsets ----
clinical_cohort <- cohort

neurologic_cohort <- cohort %>%
  filter(Neurologicos_ingreso == "Si")

sequelae_cohort <- cohort %>%
  filter(Evolucion == "Secuelas neurológicas")

survivors <- outcomes %>%
  filter(Obito_analisis == "No") %>%
  mutate(Evolucion = factor(Evolucion))

severe_cases <- outcomes %>%
  filter(Grave == "Si")

severe_cases <- severe_cases %>%
  mutate(Obito_EEO = if_else(is.na(Obito_EEO), "No", Obito_EEO))

# C. Full cohort tables ====================================

# C.1 DEMOGRAPHIC SUMMARY TABLE ----

demographics_table <- CreateTableOne(
  data      = cohort,
  vars      = demographic_variables,
  factorVars = demographic_factors
)

demographics_table <- print(
  demographics_table,
  showAllLevels = TRUE,
  missing       = TRUE,
  format        = list(big.mark = ","),
  padColnames   = TRUE,
  showSD        = TRUE
)

print(demographics_table)

# C.2 COMORBIDITIES TABLE ----

comorbidities_table <- CreateTableOne(
  data = cohort,
  vars = c(
    "Obesidad", "Diabetes", "HTA", "Ins_cardiaca", "Cirrosis", "EPOC",
    "Inmunocompromiso", "Desnutricion", "ERC", "Enf_neurologica",
    "Comorbilidad", "Comorbilidad_No_HTA"
  ),
  factorVars = c(
    "Obesidad", "Diabetes", "HTA", "Ins_cardiaca", "Cirrosis", "EPOC",
    "Inmunocompromiso", "Desnutricion", "ERC", "Enf_neurologica",
    "Comorbilidad", "Comorbilidad_No_HTA"
  )
)

comorbidities_table <- print(
  comorbidities_table,
  showAllLevels = TRUE,
  missing       = TRUE,
  format        = list(big.mark = ","),
  padColnames   = TRUE
)

print(comorbidities_table)

# C.3 TIMELINE (DAYS) ANALYSIS ----

timeline_table <- arsenal::tableby(
  Evolucion ~ Dias_prodromo + Dias_internacion_2 + Dias_alta_2,
  data        = cohort,
  cat.stats   = c("Nmiss", "countpct"),
  numeric.stats = c("Nmiss", "meansd", "medianq1q3", "range"),
  cat.simplify = FALSE,
  cat.droplevels = TRUE,
  test        = TRUE
)

print(summary(timeline_table, digits = 2))

# ICU days analysis (subset of patients in ICU)
icu_table <- arsenal::tableby(
  ~ UTI_dias + Dias_UTI_2,
  data = cohort %>% filter(UTI_total == "Si"),
  cat.stats    = c("Nmiss", "countpct"),
  numeric.stats = c("Nmiss", "meansd", "medianq1q3", "range"),
  cat.simplify = FALSE,
  cat.droplevels = TRUE,
  test         = TRUE
)

print(summary(icu_table, digits = 2))

# C.4 CLINICAL PRESENTATION AT ADMISSION ----

clinical_table <- CreateTableOne(
  data      = clinical_cohort,
  vars      = clinica_ingreso,
  factorVars = clinica_ingreso
)

clinical_table <- print(
  clinical_table,
  showAllLevels = TRUE,
  missing       = TRUE,
  format        = list(big.mark = ","),
  padColnames   = TRUE
)

print(clinical_table)

# C.5 NEUROLOGICAL SYMPTOMS (PATIENTS WITH NEUROLOGICAL INVOLVEMENT) ----

admission_neurology <- data.frame()
for (var_neuro in admission_neurologic_variables) {
  x_neuro <- neurologic_cohort[[var_neuro]]
  admission_neurology <- bind_rows(admission_neurology, data.frame(
    Variable = var_neuro,
    "Frequency (%)" = round(mean(x_neuro == "Si", na.rm = TRUE) * 100, 1),
    N_missing = sum(is.na(x_neuro)), check.names = FALSE))
}
admission_neurology <- admission_neurology %>%
  arrange(desc(`Frequency (%)`)) %>%
  filter(`Frequency (%)` != 0)

print(admission_neurology)

# C.6 DIAGNOSTIC METHODS ----

diagnostic_summary <- CreateTableOne(
  data = diagnostic_data_full,
  vars = c("Tecnica_diagnostica", "Tecnica_imagen")
)

diagnostic_summary <- print(
  diagnostic_summary, showAllLevels = TRUE, missing = TRUE,
  format = list(big.mark = ","), padColnames = TRUE, printToggle = FALSE
)
print(diagnostic_summary)

## C.6.1 Sampling dates and second neutralization samples ----
diagnostic_data_full <- diagnostic_data_full %>%
  mutate(
    across(c(FIS, Fecha_IgM_suero, Fecha_PCR_LCR, Fecha_IgM_LCR,
             Fecha_neutralizacion_1era, Fecha_neutralizacion_2da),
           ~ as.Date(as.character(.x), format = "%Y-%m-%d")),
    Dias_IgM_suero = as.numeric(Fecha_IgM_suero - FIS),
    Dias_PCR_LCR = as.numeric(Fecha_PCR_LCR - FIS),
    Dias_IgM_LCR = as.numeric(Fecha_IgM_LCR - FIS),
    Dias_Neut_1 = as.numeric(Fecha_neutralizacion_1era - FIS),
    Dias_Neut_2 = as.numeric(Fecha_neutralizacion_2da - FIS),
    Dias_entre_muestras = as.numeric(Fecha_neutralizacion_2da - Fecha_neutralizacion_1era),
    # Exclude second neutralization results collected less than seven days apart.
    Error_Neut_2 = Neutralización_2da %in% c("Reactivo","No reactivo") &
      !is.na(Dias_entre_muestras) & Dias_entre_muestras < 7
  )

diagnostic_data_full <- diagnostic_data_full %>%
  mutate(across(c(Neutralización_2da, Fecha_neutralizacion_2da, Dias_Neut_2, Dias_entre_muestras),
                ~ replace(.x, Error_Neut_2, NA)))

## C.6.2 Diagnostic tests in long format ----
tests_long <- diagnostic_data_full %>%
  transmute(
    Result_PCR_LCR = as.character(PCR_LCR),
    Result_IgM_LCR = as.character(IgM_LCR),
    Result_IgM_suero = as.character(IgM_suero),
    Result_Neut_1 = as.character(Neutralización_1era),
    Result_Neut_2 = as.character(Neutralización_2da),
    Dias_PCR_LCR, Dias_IgM_LCR, Dias_IgM_suero, Dias_Neut_1, Dias_Neut_2
  ) %>%
  pivot_longer(everything(), names_to = c(".value","Method"),
               names_pattern = "(Result|Dias)_(.*)") %>%
  mutate(Method = factor(Method,
    levels = c("PCR_LCR","IgM_LCR","IgM_suero","Neut_1","Neut_2"),
    labels = c("CSF RT-PCR","CSF IgM MAC-ELISA","Serum IgM MAC-ELISA",
               "Neutralization, first serum sample","Neutralization, second serum sample"))) %>%
  filter(Result %in% c("Reactivo","No reactivo"))

## C.6.3 Diagnostic test results and positivity ----

test_results <- tests_long %>%
  group_by(Method) %>%
  summarise(
    Tested = n(),
    Positive = sum(Result == "Reactivo"),
    Negative = sum(Result == "No reactivo"),
    Positivity = round(100 * Positive / Tested, 1),
    Available_dates = sum(!is.na(Dias) & Dias >= 0),
    .groups = "drop"
  )

print(test_results)

## C.6.4 Sampling intervals by diagnostic method and result ----

timed_tests <- tests_long %>%
  filter(
    !is.na(Dias),
    Dias >= 0
  ) %>%
  mutate(
    Result = case_when(
      Result == "Reactivo"    ~ "Positive",
      Result == "No reactivo" ~ "Negative"
    )
  )

sampling_intervals <- bind_rows(
  timed_tests %>% mutate(Result = "Overall"),
  timed_tests
) %>%
  mutate(
    Result = factor(
      Result,
      levels = c("Overall", "Positive", "Negative")
    )
  ) %>%
  group_by(Method, Result) %>%
  summarise(
    n       = n(),
    mean_days   = mean(Dias),
    sd      = sd(Dias),
    median_days = median(Dias),
    p25     = quantile(Dias, 0.25),
    p75     = quantile(Dias, 0.75),
    minimum  = min(Dias),
    maximum  = max(Dias),
    .groups = "drop"
  )

print(sampling_intervals, n = Inf)

## C.6.5 Availability of paired serum samples for neutralization ----

diagnostic_data_full <- diagnostic_data_full %>%
  mutate(
    Neut_1_disponible = Neutralización_1era %in%
      c("Reactivo", "No reactivo"),

    Neut_2_disponible = Neutralización_2da %in%
      c("Reactivo", "No reactivo"),

    Paired_serum_availability = case_when(
      Neut_1_disponible & Neut_2_disponible ~
        "Paired serum samples",

      Neut_1_disponible & !Neut_2_disponible ~
        "First sample only",

      !Neut_1_disponible & Neut_2_disponible ~
        "Second sample only",

      TRUE ~ "No available results"
    )
  )

paired_samples <- diagnostic_data_full %>%
  count(Paired_serum_availability) %>%
  mutate(
    Percentage = round(100 * n / sum(n), 1)
  )

print(paired_samples)

## C.6.6 Results of paired serum samples ----

neutralization_results <- diagnostic_data_full %>%
  filter(Neut_1_disponible, Neut_2_disponible) %>%
  count(
    Neutralización_1era,
    Neutralización_2da
  ) %>%
  mutate(
    Percentage = round(100 * n / sum(n), 1)
  )

print(neutralization_results)

# Interval between paired serum samples

paired_intervals <- diagnostic_data_full %>%
  filter(
    Neut_1_disponible,
    Neut_2_disponible,
    !is.na(Dias_entre_muestras),
    Dias_entre_muestras > 0
  ) %>%
  summarise(
    n       = n(),
    mean_days   = mean(Dias_entre_muestras),
    sd      = sd(Dias_entre_muestras),
    median_days = median(Dias_entre_muestras),
    p25     = quantile(Dias_entre_muestras, 0.25),
    p75     = quantile(Dias_entre_muestras, 0.75),
    minimum  = if (n() > 0) min(Dias_entre_muestras) else NA_real_,
    maximum  = if (n() > 0) max(Dias_entre_muestras) else NA_real_
  )

print(paired_intervals)

## C.6.7 Distribution of available positive diagnostic evidence ----

diagnostic_data_full <- diagnostic_data_full %>%
  mutate(
    PCR_LCR_pos = PCR_LCR %in% "Reactivo",

    IgM_LCR_pos = IgM_LCR %in% "Reactivo",

    IgM_suero_pos = IgM_suero %in% "Reactivo",

    Neut_1_pos = Neutralización_1era %in% "Reactivo",

    Neut_2_pos = Neutralización_2da %in% "Reactivo",

    Cambio_neutralizacion =
      Neutralización_1era %in% "No reactivo" &
      Neutralización_2da %in% "Reactivo",

    Solo_IgM_suero =
      IgM_suero_pos &
      !PCR_LCR_pos &
      !IgM_LCR_pos &
      !Neut_1_pos &
      !Neut_2_pos
  )

diagnostic_evidence <- diagnostic_data_full %>%
  summarise(
    Total_patients = n(),

    Positive_CSF_PCR = sum(PCR_LCR_pos),

    Positive_CSF_IgM = sum(IgM_LCR_pos),

    Positive_serum_IgM = sum(IgM_suero_pos),

    Positive_neutralization = sum(
      Neut_1_pos | Neut_2_pos
    ),

    Paired_neutralization_results = sum(
      Neut_1_disponible & Neut_2_disponible
    ),

    Negative_to_positive_neutralization = sum(
      Cambio_neutralizacion
    ),

    Serum_IgM_only = sum(Solo_IgM_suero)
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Diagnostic_evidence",
    values_to = "n"
  ) %>%
  mutate(
    Percentage = round(
      100 * n / nrow(diagnostic_data_full), 1
    )
  )

print(diagnostic_evidence)

## C.6.8 Individual combinations of diagnostic test results ----

test_combinations <- diagnostic_data_full %>%
  count(
    PCR_LCR,
    IgM_LCR,
    IgM_suero,
    Neutralización_1era,
    Neutralización_2da,
    sort = TRUE
  ) %>%
  mutate(
    Percentage = round(100 * n / sum(n), 1)
  )

print(test_combinations)

## C.6.9 Supplementary table for publication ----

supplementary_table <- sampling_intervals %>%
  transmute(
    `Diagnostic method` = Method,
    `Result` = Result,
    `No. patients` = n,

    `Mean (SD), d` = if_else(
      n > 1,
      sprintf("%.1f (%.1f)", mean_days, sd),
      sprintf("%.1f (NA)", mean_days)
    ),

    `Median (IQR), d` = sprintf(
      "%.1f (%.1f–%.1f)", median_days, p25, p75
    ),

    `Range, d` = sprintf(
      "%.0f–%.0f", minimum, maximum
    )
  )

print(supplementary_table, n = Inf)

## C.6.10 Export diagnostic tables ----

write.xlsx(
  list(
    "Supplementary table" = supplementary_table,
    "Diagnostic results" = test_results,
    "Sampling intervals" = sampling_intervals,
    "Paired samples" = paired_samples,
    "Neutralization results" = neutralization_results,
    "Paired sample intervals" = paired_intervals,
    "Diagnostic evidence" = diagnostic_evidence,
    "Diagnostic combinations" = test_combinations
  ),
  file = file.path(output_dir, "WEE_diagnostic_methods.xlsx"),
  overwrite = TRUE
)

# C.7 LABORATORY ABNORMALITIES ----

lab_table <- arsenal::tableby(
  ~ leucocitosis + leucocitosis_2 + plaquetopenia + Globulos_Blancos_ingreso +
    Plaquetas_ingreso + GOT_ingreso + GPT_ingreso + LDH_ingreso +
    Coagulograma_ingreso + transaminasas,
  data = cohort,
  cat.stats     = c("Nmiss", "countpct"),
  numeric.stats = c("Nmiss", "meansd", "median", "range"),
  cat.simplify  = FALSE,
  cat.droplevels = TRUE,
  test          = FALSE
)

print(summary(lab_table, digits = 2))

# C.8 CEREBROSPINAL FLUID (CSF) ANALYSIS ----

## C.8.1 Descriptive analysis of CSF findings ----

csf_table <- arsenal::tableby(
  ~ Proteinorraquia_mg.dl +
    Celularidad.ml +
    Glucorraquia_ingreso +
    Ratio_glucorraquia_ingreso +
    predominio_linfo +
    Proteinorraquia +
    Celularidad +
    Hipoglucorraquia +
    LCR_patologico_ingreso,

  data = csf_data %>%
    filter(LCR_disponible),

  cat.stats      = c("Nmiss", "countpct"),
  numeric.stats  = c("Nmiss", "meansd", "median", "range"),
  cat.simplify   = FALSE,
  cat.droplevels = TRUE,
  test           = FALSE
)

print(summary(csf_table, digits = 2))

## C.8.2 CSF findings in patients without pleocytosis or missing cell counts ----

csf_without_pleocytosis <- csf_data %>%
  filter(
    LCR_disponible,
    Celularidad == "No" | is.na(Celularidad)
  ) %>%
  select(
    ID_fila,
    Celularidad.ml,
    Celularidad,
    Proteinorraquia_mg.dl,
    Proteinorraquia,
    Glucorraquia_ingreso,
    Ratio_glucorraquia_ingreso,
    Hipoglucorraquia,
    LCR_patologico_ingreso
  )

## C.8.3 Combinations of abnormal CSF findings ----

csf_combinations <- csf_data %>%
  filter(LCR_disponible) %>%
  count(
    Celularidad,
    Proteinorraquia,
    Hipoglucorraquia,
    LCR_patologico_ingreso,
    sort = TRUE
  ) %>%
  mutate(
    Percentage = round(100 * n / sum(n), 1)
  )

print(csf_combinations, n = Inf, width = Inf)

## C.8.4 Frequency of abnormal CSF findings (n/N) ----

csf_counts <- csf_data %>%
  filter(LCR_disponible) %>%
  select(
    predominio_linfo,
    Proteinorraquia,
    Celularidad,
    Hipoglucorraquia,
    LCR_patologico_ingreso
  ) %>%
  tidyr::pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Result"
  ) %>%
  group_by(Variable) %>%
  summarise(
    n = sum(Result == "Si", na.rm = TRUE),
    N = sum(!is.na(Result)),
    Missing = sum(is.na(Result)),
    Percentage = if_else(
      N > 0,
      round(100 * n / N, 1),
      NA_real_
    ),
    .groups = "drop"
  ) %>%
  mutate(
    Result = sprintf("%d/%d (%.1f%%)", n, N, Percentage)
  )

print(csf_counts, n = Inf, width = Inf)

# C.9 SEVERITY MARKERS ----

severity_table <- arsenal::tableby(
  ~ Evolucion + Ins_renal + Clearence + Dialisis + ARM + UTI,
  data = cohort,
  cat.stats    = c("Nmiss", "countpct"),
  cat.simplify = FALSE,
  cat.droplevels = TRUE,
  test         = TRUE
)

print(summary(severity_table, digits = 2))

# C.10 SEQUELAE SUMMARY ----

sequelae_cohort <- sequelae_cohort %>%
  mutate(
    Dias_control = if_else(Dias_control < 0, Dias_control + 365, Dias_control),
    Dias_control = if_else(Dias_control > 365, Dias_control - 365, Dias_control)
  )

sequelae_table <- CreateTableOne(
  data = sequelae_cohort,
  vars = c(discharge_neurologic_variables, "Dias_control", "Neurologicos_alta", "Neurologicos_post_alta")
)

sequelae_table <- print(
  sequelae_table,
  showAllLevels = TRUE,
  missing       = TRUE,
  format        = list(big.mark = ","),
  padColnames   = TRUE,
  showSD        = TRUE
)

print(sequelae_table)

sequelae_cohort |>
  filter(Dias_control > 0) %>%
  dplyr::group_by(Neurologicos_post_alta) |>
  dplyr::summarise(
    n = dplyr::n(),
    median(Dias_control, na.rm = TRUE),
    min(Dias_control, na.rm = TRUE),
    max(Dias_control, na.rm = TRUE)
  )

sequelae_cohort |>
  filter(Dias_control > 0) %>%
  dplyr::summarise(
    n = dplyr::n(),
    median(Dias_control, na.rm = TRUE),
    min(Dias_control, na.rm = TRUE),
    max(Dias_control, na.rm = TRUE)
  )

# C.11 MORTALITY COMPARISON TABLE ----

mortality_table <- arsenal::tableby(
  Obito_analisis ~ Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total + TAC_patologica +
    TAC_aguda_2 + RM_patología_aguda_2 + Imagen_patologica_aguda +
    Imagen_realizada + IACS + leucocitosis_2 + plaquetopenia_2 +
    transaminasas + Proteinorraquia_2 + Celularidad.ml,
  data           = outcomes,
  cat.test       = "fe",
  cat.stats      = c("Nmiss", "countpct"),
  numeric.test   = "kwt",
  numeric.stats  = c("Nmiss", "meansd", "range", "median"),
  cat.simplify   = FALSE,
  cat.droplevels = FALSE,
  test           = TRUE,
  chisq.correct  = TRUE
)

print(summary(mortality_table, digits = 2))

# Comorbidities by mortality
mortality_comorbidities <- CreateTableOne(
  data   = outcomes,
  vars   = Comorbilidades,
  strata = "Obito_analisis"
)

mortality_comorbidities <- print(
  mortality_comorbidities,
  showAllLevels = TRUE,
  missing       = TRUE,
  format        = list(big.mark = ","),
  padColnames   = TRUE
)

print(mortality_comorbidities)

# C.12 EEO-ATTRIBUTABLE MORTALITY ----

attributable_mortality <- arsenal::tableby(
  Obito_EEO ~ Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Dias_internacion + Sexo + Comorbilidad + Comorbilidad_No_HTA +
    Neurologicos_ingreso + Meningeo_ingreso + Cognitivo_ingreso +
    Convulsiones_ingreso + Extrapiramidal_ingreso + Afasia_ingreso +
    Glasgow_ingreso + Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total +
    TAC_patologica + TAC_aguda_2 + RM_patología_aguda_2 +
    Imagen_patologica_aguda + Imagen_realizada,
  data           = outcomes,
  cat.test       = "fe",
  cat.stats      = c("Nmiss", "countpct"),
  numeric.test   = "kwt",
  numeric.stats  = c("Nmiss", "meansd", "range", "median"),
  cat.simplify   = FALSE,
  cat.droplevels = FALSE,
  test           = TRUE,
  chisq.correct  = TRUE
)

print(summary(attributable_mortality, digits = 2))

# C.13 SEVERE CASES ANALYSIS ----

severe_table <- arsenal::tableby(
  Grave ~ UTI_total + Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total + TAC_patologica +
    TAC_aguda_2 + RM_patología_aguda_2 + Imagen_patologica_aguda + IACS,
  data           = outcomes,
  cat.test       = "fe",
  cat.stats      = c("Nmiss", "countpct"),
  numeric.test   = "kwt",
  numeric.stats  = c("Nmiss", "meansd", "range"),
  cat.simplify   = FALSE,
  cat.droplevels = FALSE,
  test           = TRUE,
  chisq.correct  = TRUE
)

print(summary(severe_table, digits = 2))

# C.14 HOSPITAL-ACQUIRED INFECTIONS (IACS) IN SEVERE CASES ----

hai_table <- arsenal::tableby(
  Obito_analisis ~ UTI_dias + Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total + TAC_patologica +
    TAC_aguda_2 + RM_patología_aguda_2 + Imagen_patologica_aguda + IACS,
  data           = severe_cases,
  cat.test       = "fe",
  cat.stats      = c("Nmiss", "countpct"),
  numeric.test   = "kwt",
  numeric.stats  = c("Nmiss", "meansd", "range"),
  cat.simplify   = FALSE,
  cat.droplevels = FALSE,
  test           = TRUE,
  chisq.correct  = TRUE
)

print(summary(hai_table, digits = 2))

# C.15 EEO-ATTRIBUTABLE MORTALITY IN SEVERE CASES ----

severe_mortality <- arsenal::tableby(
  Obito_EEO ~ UTI_dias + Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total + TAC_patologica +
    TAC_aguda_2 + RM_patología_aguda_2 + Imagen_patologica_aguda + IACS,
  data           = severe_cases,
  cat.test       = "fe",
  cat.stats      = c("Nmiss", "countpct"),
  numeric.test   = "kwt",
  numeric.stats  = c("Nmiss", "meansd", "range"),
  cat.simplify   = FALSE,
  cat.droplevels = FALSE,
  test           = TRUE,
  chisq.correct  = TRUE
)

print(summary(severe_mortality, digits = 2))

# C.16 SEQUELAE COMPARISON (NON-FATAL CASES) ----

survivor_outcomes <- arsenal::tableby(
  Evolucion ~ Edad + Globulos_Blancos_ingreso + Dias_prodromo + Grave +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + TAC_patologica + TAC_aguda_2 +
    RM_patología_aguda_2 + Imagen_patologica_aguda,
  data           = survivors,
  cat.test       = "fe",
  cat.stats      = c("Nmiss", "countpct"),
  numeric.test   = "kwt",
  numeric.stats  = c("Nmiss", "meansd", "range"),
  cat.simplify   = FALSE,
  cat.droplevels = FALSE,
  test           = TRUE,
  chisq.correct  = TRUE
)

print(summary(survivor_outcomes, digits = 2))

# C.17 Comparisons by age group ----

cohort          <- assign_age_group(cohort)
clinical_cohort  <- assign_age_group(clinical_cohort)
neurologic_cohort    <- assign_age_group(neurologic_cohort)
csf_data               <- assign_age_group(csf_data)
outcomes             <- assign_age_group(outcomes)
sequelae_cohort  <- assign_age_group(sequelae_cohort)

print(table(cohort$Age_group))

wb_age <- createWorkbook()

## C.17.1 Demographics ----
t17_demo <- gts_bivar(
  cohort,
  by_var = "Age_group",
  vars   = "Sexo"
)
print(t17_demo)
add_gts_sheet(wb_age, "01_Demographics", t17_demo)

## C.17.2 Comorbidities ----
t17_comorbidities <- gts_bivar(
  cohort,
  by_var = "Age_group",
  vars   = c("Obesidad", "Diabetes", "HTA", "Ins_cardiaca", "Cirrosis",
             "EPOC", "Inmunocompromiso", "Desnutricion", "ERC",
             "Enf_neurologica", "Comorbilidad", "Comorbilidad_No_HTA")
)
print(t17_comorbidities)
add_gts_sheet(wb_age, "02_Comorbidities", t17_comorbidities)

## C.17.3 Clinical presentation ----
t17_clinical <- gts_bivar(
  clinical_cohort,
  by_var = "Age_group",
  vars   = c("Fiebre_ingreso", "Cefalea_ingreso", "Vomitos_ingreso",
             "Diarrea_ingreso", "Mioartralgias_ingreso", "Astenia_ingreso", "Dias_prodromo")
)
print(t17_clinical)
add_gts_sheet(wb_age, "03_Clinical", t17_clinical)

## C.17.4 Neurologic findings ----
t17_neuro <- gts_bivar(
  neurologic_cohort,
  by_var = "Age_group",
  vars   = c("Meningeo_ingreso", "Cognitivo_ingreso", "Convulsiones_ingreso",
             "Extrapiramidal_ingreso", "Afasia_ingreso")
)
print(t17_neuro)
add_gts_sheet(wb_age, "04_Neurologic", t17_neuro)

## C.17.5 Laboratory findings ----
cohort <- cohort |>
  mutate(
    LDH_ingreso    = factor(LDH_ingreso),
    leucocitosis_2 = factor(leucocitosis_2),
    plaquetopenia_2 = factor(plaquetopenia_2),
    transaminasas  = factor(transaminasas)
  )

t17_lab <- gts_bivar(
  cohort,
  by_var = "Age_group",
  vars   = c("Globulos_Blancos_ingreso", "Plaquetas_ingreso",
             "GOT_ingreso", "GPT_ingreso",
             "LDH_ingreso", "leucocitosis_2", "plaquetopenia_2", "transaminasas")
)
print(t17_lab)
add_gts_sheet(wb_age, "05_Laboratory", t17_lab)

## C.17.6 Cerebrospinal fluid ----
t17_csf <- gts_bivar(
  csf_data,
  by_var = "Age_group",
  vars   = c("Proteinorraquia_mg.dl", "Celularidad.ml", "LCR_patologico_ingreso")
)
print(t17_csf)
add_gts_sheet(wb_age, "06_CSF", t17_csf)

## C.17.7 Disease severity and outcomes ----
t17_severity <- gts_bivar(
  outcomes,
  by_var = "Age_group",
  vars   = c("Glasgow_ingreso", "Glasgow_menor_a_9", "Glasgow_menor_a_15",
             "ARM_total", "UTI_total", "IACS",
             "Obito_analisis", "Obito_EEO", "Grave", "Evolucion")
)
print(t17_severity)
add_gts_sheet(wb_age, "07_Severity_outcomes", t17_severity)

## C.17.8 Neuroimaging ----
t17_imaging <- gts_bivar(
  outcomes,
  by_var = "Age_group",
  vars   = c("TAC_patologica", "TAC_aguda_2", "RM_patología_aguda_2",
             "Imagen_patologica_aguda", "Imagen_realizada")
)
print(t17_imaging)
add_gts_sheet(wb_age, "08_Imaging", t17_imaging)

## C.17.9 Sequelae at discharge ----
vars_ok <- c(
  discharge_neurologic_variables,
  "Neurologicos_alta",
  "Neurologicos_post_alta"
)

vars_ok <- intersect(
  vars_ok,
  names(sequelae_cohort)
)

t17_sequelae <- gts_bivar(
  sequelae_cohort,
  by_var = "Age_group",
  vars   = vars_ok
)
print(t17_sequelae)
add_gts_sheet(wb_age, "09_Sequelae", t17_sequelae)

## C.17.10 Save workbook ----
saveWorkbook(
  wb_age,
  file.path(output_dir, "17_age_groups.xlsx"),
  overwrite = TRUE
)

# C.18 Comparisons by discharge outcome ----

wb_outcome <- createWorkbook()

## C.18.1 Demographics ----
t18_demo <- gts_bivar(
  outcomes,
  by_var = "Evolucion",
  vars   = c("Edad", "Sexo")
)
print(t18_demo)
add_gts_sheet(wb_outcome, "01_Demographics", t18_demo)

## C.18.2 Comorbidities ----
t18_comorbidities <- gts_bivar(
  outcomes,
  by_var = "Evolucion",
  vars   = c("Obesidad", "Diabetes", "HTA", "Ins_cardiaca", "Cirrosis",
             "EPOC", "Inmunocompromiso", "Desnutricion", "ERC",
             "Enf_neurologica", "Comorbilidad", "Comorbilidad_No_HTA")
)
print(t18_comorbidities)
add_gts_sheet(wb_outcome, "02_Comorbidities", t18_comorbidities)

## C.18.3 Clinical presentation ----

t18_clinical <- gts_bivar(
  clinical_cohort,
  by_var = "Evolucion",
  vars   = c("Fiebre_ingreso", "Cefalea_ingreso", "Vomitos_ingreso",
             "Diarrea_ingreso", "Mioartralgias_ingreso", "Astenia_ingreso")
)
print(t18_clinical)
add_gts_sheet(wb_outcome, "03_Clinical", t18_clinical)

## C.18.4 Neurologic findings ----

t18_neuro <- gts_bivar(
  neurologic_cohort,
  by_var = "Evolucion",
  vars   = c("Meningeo_ingreso", "Cognitivo_ingreso", "Convulsiones_ingreso",
             "Extrapiramidal_ingreso", "Afasia_ingreso")
)
print(t18_neuro)
add_gts_sheet(wb_outcome, "04_Neurologic", t18_neuro)

## C.18.5 Laboratory findings ----
t18_lab <- gts_bivar(
  outcomes,
  by_var = "Evolucion",
  vars   = c("Globulos_Blancos_ingreso", "Plaquetas_ingreso",
             "GOT_ingreso", "GPT_ingreso",
             "leucocitosis_2", "plaquetopenia_2", "transaminasas")
)
print(t18_lab)
add_gts_sheet(wb_outcome, "05_Laboratory", t18_lab)

## C.18.6 Cerebrospinal fluid ----

t18_csf <- gts_bivar(
  csf_data,
  by_var = "Evolucion",
  vars   = c("Proteinorraquia_mg.dl", "Celularidad.ml", "LCR_patologico_ingreso")
)
print(t18_csf)
add_gts_sheet(wb_outcome, "06_CSF", t18_csf)

## C.18.7 Disease severity ----
t18_severity <- gts_bivar(
  outcomes,
  by_var = "Evolucion",
  vars   = c("Glasgow_ingreso", "Glasgow_menor_a_9", "Glasgow_menor_a_15",
             "ARM_total", "UTI_total", "IACS", "Grave",
             "Imagen_patologica_aguda", "TAC_aguda_2", "RM_patología_aguda_2")
)
print(t18_severity)
add_gts_sheet(wb_outcome, "07_Severity", t18_severity)

## C.18.8 Sequelae at discharge among survivors ----
t18_sequelae <- sequelae_cohort |>
  select(all_of(c(vars_ok, "Dias_control"))) |>
  gtsummary::tbl_summary()
print(t18_sequelae)
add_gts_sheet(wb_outcome, "08_Sequelae", t18_sequelae)

## C.18.9 Save workbook ----
saveWorkbook(
  wb_outcome,
  file.path(output_dir, "18_discharge_outcome.xlsx"),
  overwrite = TRUE
)

# C.19 EXPORT TABLES TO CSV ----

# Demographics
write.csv(table_one_to_df(demographics_table),
          file.path(output_dir, "01_demographics_summary.csv"),
          row.names = TRUE, na = "")

# Comorbidities
write.csv(table_one_to_df(comorbidities_table),
          file.path(output_dir, "02_comorbidities_summary.csv"),
          row.names = TRUE, na = "")

# Neurological symptoms
write.csv(admission_neurology,
          file.path(output_dir, "03_neuro_symptoms_admission.csv"),
          row.names = FALSE, na = "")

# Diagnostic methods
write.csv(table_one_to_df(diagnostic_summary),
          file.path(output_dir, "04_diagnostic_methods.csv"),
          row.names = TRUE, na = "")

# Sequelae
write.csv(table_one_to_df(sequelae_table),
          file.path(output_dir, "05_neurological_sequelae.csv"),
          row.names = TRUE, na = "")

# Clinical presentation
write.csv(table_one_to_df(clinical_table),
          file.path(output_dir, "06_clinical_presentation_admission.csv"),
          row.names = TRUE, na = "")

# Comorbidities by mortality
write.csv(table_one_to_df(mortality_comorbidities),
          file.path(output_dir, "07_comorbidities_by_mortality.csv"),
          row.names = TRUE, na = "")

# Timeline
write.csv(tableby_to_df(timeline_table),
          file.path(output_dir, "08_timeline_analysis_days.csv"),
          row.names = TRUE, na = "")

# ICU days
write.csv(tableby_to_df(icu_table),
          file.path(output_dir, "09_icu_days_analysis.csv"),
          row.names = TRUE, na = "")

# Laboratory
write.csv(tableby_to_df(lab_table),
          file.path(output_dir, "10_laboratory_abnormalities.csv"),
          row.names = TRUE, na = "")

# CSF
write.csv(tableby_to_df(csf_table),
          file.path(output_dir, "11_csf_analysis.csv"),
          row.names = TRUE, na = "")

# Severity markers
write.csv(tableby_to_df(severity_table),
          file.path(output_dir, "12_severity_markers.csv"),
          row.names = TRUE, na = "")

# Mortality comparison
write.csv(tableby_to_df(mortality_table),
          file.path(output_dir, "13_mortality_comparison_all.csv"),
          row.names = TRUE, na = "")

# EEO-attributable mortality
write.csv(tableby_to_df(attributable_mortality),
          file.path(output_dir, "14_eeo_attributable_mortality.csv"),
          row.names = TRUE, na = "")

# Severe cases
write.csv(tableby_to_df(severe_table),
          file.path(output_dir, "15_severe_cases_analysis.csv"),
          row.names = TRUE, na = "")

# Hospital-acquired infections
write.csv(tableby_to_df(hai_table),
          file.path(output_dir, "16_hospital_acquired_infections.csv"),
          row.names = TRUE, na = "")

# EEO mortality in severe cases
write.csv(tableby_to_df(severe_mortality),
          file.path(output_dir, "17_eeo_mortality_severe_cases.csv"),
          row.names = TRUE, na = "")

# Sequelae comparison non-fatal
write.csv(tableby_to_df(survivor_outcomes),
          file.path(output_dir, "18_sequelae_comparison_nonfatal.csv"),
          row.names = TRUE, na = "")

# D. Age groups among patients aged >15 years ====================================

# D.1 Glasgow Coma Scale, ICU admission and CSF findings ----
stopifnot(!anyNA(outcomes$record_id), !anyDuplicated(outcomes$record_id),
          !anyNA(csf_data$record_id), !anyDuplicated(csf_data$record_id))

icu_timing <- outcomes %>% ungroup() %>%
  mutate(
    UTI_72hs = factor(case_when(
      UTI_ingreso == 1 ~ "Si",
      Dias_Ingreso_UTI %in% 0:3 ~ "Si",
      Dias_Ingreso_UTI > 3 ~ "No",
      UTI_total == "No" ~ "No",
      TRUE ~ NA_character_
    ), levels = c("No", "Si")),

    UTI_7dias = factor(case_when(
      UTI_ingreso == 1 ~ "Si",
      Dias_Ingreso_UTI %in% 0:7 ~ "Si",
      Dias_Ingreso_UTI > 7 ~ "No",
      UTI_total == "No" ~ "No",
      TRUE ~ NA_character_
    ), levels = c("No", "Si")),

    # Either positive component defines severe disease. Both must be negative to rule it out.
    Glasgow_UTI_72hs = factor(case_when(
      Glasgow_ingreso == "<9" | UTI_72hs == "Si" ~ "Si",
      Glasgow_ingreso %in% c("9-14", "15") &
        UTI_72hs == "No" ~ "No",
      TRUE ~ NA_character_
    ), levels = c("No", "Si"))
  )

vars_lcr_17 <- c("Proteinorraquia_mg.dl","Celularidad.ml","Glucorraquia_ingreso",
                 "Ratio_glucorraquia_ingreso","predominio_linfo","Proteinorraquia",
                 "Celularidad","Hipoglucorraquia","LCR_patologico_ingreso")
faltantes_lcr_17 <- setdiff(vars_lcr_17, names(csf_data))
vars_lcr_17 <- intersect(vars_lcr_17, names(csf_data))
if (!length(vars_lcr_17)) stop("No expected CSF variables were found.")

full_cohort <- icu_timing %>%
  select(-any_of(vars_lcr_17)) %>%
  left_join(csf_data %>% select(record_id, all_of(vars_lcr_17)), by="record_id") %>%
  mutate(
    Glasgow_9_ingreso = factor(case_when(
      Glasgow_ingreso == "<9" ~ "Si",
      Glasgow_ingreso %in% c("9-14","15") ~ "No",
      TRUE ~ NA_character_), levels=c("No","Si")),
    Glasgow_15_ingreso = factor(case_when(
      Glasgow_ingreso %in% c("<9","9-14") ~ "Si",
      Glasgow_ingreso == "15" ~ "No",
      TRUE ~ NA_character_), levels=c("No","Si")))

adult_data <- assign_age_group(cohort) %>%
  filter(as.numeric(as.character(Edad)) > 15) %>%
  mutate(Age_group = droplevels(as.factor(Age_group)))

adult_clinical <- assign_age_group(clinical_cohort) %>%
  filter(as.numeric(as.character(Edad)) > 15) %>%
  mutate(Age_group = droplevels(as.factor(Age_group)))

adult_neurologic <- adult_data
adult_csf <- assign_age_group(full_cohort) %>%
  filter(as.numeric(as.character(Edad)) > 15) %>%
  mutate(Age_group = droplevels(as.factor(Age_group)))

adult_outcomes <- assign_age_group(full_cohort) %>%
  filter(as.numeric(as.character(Edad)) > 15) %>%
  mutate(Age_group = droplevels(as.factor(Age_group)))

adult_sequelae_cases <- assign_age_group(sequelae_cohort) %>%
  filter(as.numeric(as.character(Edad)) > 15) %>%
  mutate(Age_group = droplevels(as.factor(Age_group)))

print(table(adult_data$Age_group, useNA = "ifany"))

# D.2 Comparisons by age group ----
wb_adult_age <- createWorkbook()

## D.2.1 Demographics ----
t17b_demo <- gts_bivar(
  adult_data,
  by_var = "Age_group",
  vars   = "Sexo"
)
print(t17b_demo)
add_gts_sheet(wb_adult_age, "01_Demographics", t17b_demo)

## D.2.2 Comorbidities ----
t17b_comorbidities <- gts_bivar(
  adult_data,
  by_var = "Age_group",
  vars   = c("Obesidad", "Diabetes", "HTA", "Ins_cardiaca", "Cirrosis",
             "EPOC", "Inmunocompromiso", "Desnutricion", "ERC",
             "Enf_neurologica", "Comorbilidad", "Comorbilidad_No_HTA")
)
print(t17b_comorbidities)
add_gts_sheet(wb_adult_age, "02_Comorbidities", t17b_comorbidities)

## D.2.3 Clinical presentation ----
t17b_clinical <- gts_bivar(
  adult_clinical,
  by_var = "Age_group",
  vars   = c("Fiebre_ingreso", "Cefalea_ingreso", "Vomitos_ingreso",
             "Diarrea_ingreso", "Mioartralgias_ingreso", "Astenia_ingreso", "Dias_prodromo")
)
print(t17b_clinical)
add_gts_sheet(wb_adult_age, "03_Clinical", t17b_clinical)

## D.2.4 Neurologic findings ----
t17b_neuro <- gts_bivar(
  adult_neurologic,
  by_var = "Age_group",
  vars   = c("Meningeo_ingreso", "Cognitivo_ingreso", "Convulsiones_ingreso",
             "Extrapiramidal_ingreso", "Afasia_ingreso")
)
print(t17b_neuro)
add_gts_sheet(wb_adult_age, "04_Neurologic", t17b_neuro)

## D.2.5 Laboratory findings ----
adult_data <- adult_data |>
  mutate(
    LDH_ingreso     = factor(LDH_ingreso),
    leucocitosis_2  = factor(leucocitosis_2),
    plaquetopenia_2 = factor(plaquetopenia_2),
    transaminasas   = factor(transaminasas)
  )

t17b_lab <- gts_bivar(
  adult_data,
  by_var = "Age_group",
  vars   = c("Globulos_Blancos_ingreso", "Plaquetas_ingreso",
             "GOT_ingreso", "GPT_ingreso",
             "LDH_ingreso", "leucocitosis_2", "plaquetopenia_2", "transaminasas")
)
print(t17b_lab)
add_gts_sheet(wb_adult_age, "05_Laboratory", t17b_lab)

## D.2.6 Cerebrospinal fluid ----
t17b_csf <- gts_bivar(
  adult_csf,
  by_var = "Age_group",
  vars   = vars_lcr_17
)
print(t17b_csf)
add_gts_sheet(wb_adult_age, "06_CSF", t17b_csf)

## D.2.7 Disease severity and outcomes ----
t17b_severity <- gts_bivar(
  adult_outcomes,
  by_var = "Age_group",
  vars   = c("Glasgow_ingreso", "Glasgow_9_ingreso", "Glasgow_15_ingreso",
             "Glasgow_UTI_72hs", "UTI_72hs", "UTI_7dias",
             "Dias_FIS_UTI", "Dias_Ingreso_UTI",
             "Glasgow_menor_a_9", "Glasgow_menor_a_15",
             "ARM_total", "UTI_total", "IACS",
             "Obito_analisis", "Obito_EEO", "Grave", "Evolucion")
)
print(t17b_severity)
add_gts_sheet(wb_adult_age, "07_Severity_outcomes", t17b_severity)

## D.2.8 Neuroimaging ----
t17b_imaging <- gts_bivar(
  adult_outcomes,
  by_var = "Age_group",
  vars   = c("TAC_patologica", "TAC_aguda_2", "RM_patología_aguda_2",
             "Imagen_patologica_aguda", "Imagen_realizada")
)
print(t17b_imaging)
add_gts_sheet(wb_adult_age, "08_Imaging", t17b_imaging)

## D.2.9 Sequelae at discharge ----
adult_vars <- c(
  discharge_neurologic_variables,
  "Neurologicos_alta",
  "Neurologicos_post_alta"
)

adult_vars <- intersect(
  adult_vars,
  names(adult_sequelae_cases)
)

t17b_sequelae <- gts_bivar(
  adult_sequelae_cases,
  by_var = "Age_group",
  vars   = adult_vars
)
print(t17b_sequelae)
add_gts_sheet(wb_adult_age, "09_Sequelae", t17b_sequelae)

## D.2.10 Save workbook ----
saveWorkbook(
  wb_adult_age,
  file.path(output_dir, "17_age_groups_adults.xlsx"),
  overwrite = TRUE
)

# E. Appendix Table 3 | Full cohort by age group ====================================

# E.1 Study population and summary statistics ----
# Only the two adult age groups are compared. Pediatric values are descriptive.

stopifnot(!anyNA(full_cohort$Edad), all(full_cohort$Edad >= 0),
          setequal(full_cohort$record_id, cohort$record_id))
age_ap3 <- full_cohort$Edad
groups_ap3 <- list(rep(TRUE, length(age_ap3)), age_ap3 <= 15,
                   age_ap3 > 15 & age_ap3 <= 60, age_ap3 > 60)
n_ap3 <- colSums(do.call(cbind, groups_ap3))
headers_ap3 <- paste0(c("Overall","0–15 years","16–60 years",">60 years")," (n=",n_ap3,")")

fields_ap3 <- c(
  "Demographics" = "",
  "Male sex" = "Sexo",
  "Clinical presentation" = "",
  "Fever at admission" = "Fiebre_ingreso",
  "Headache at admission" = "Cefalea_ingreso",
  "Neurologic findings at admission" = "",
  "Meningeal signs" = "Meningeo_ingreso",
  "Cognitive impairment" = "Cognitivo_ingreso",
  "Seizures" = "Convulsiones_ingreso",
  "Aphasia" = "Afasia_ingreso",
  "Laboratory and CSF findings" = "",
  "Platelet count, /mm³" = "Plaquetas_ingreso",
  "CSF protein, mg/dL" = "Proteinorraquia_mg.dl",
  "CSF cell count, cells/mm³" = "Celularidad.ml",
  "CSF glucose, mg/dL" = "Glucorraquia_ingreso",
  "CSF-to-serum glucose ratio" = "Ratio_glucorraquia_ingreso",
  "Lymphocytic predominance" = "predominio_linfo",
  "Elevated CSF protein" = "Proteinorraquia",
  "Pleocytosis" = "Celularidad",
  "Hypoglycorrhachia" = "Hipoglucorraquia",
  "Abnormal CSF findings" = "LCR_patologico_ingreso",
  "Severity and neuroimaging" = "",
  "GCS <9 at admission" = "Glasgow_9_ingreso",
  "GCS <15 at admission" = "Glasgow_15_ingreso",
  "Early severe disease†" = "Glasgow_UTI_72hs",
  "ICU admission on days 0–3" = "UTI_72hs",
  "ICU admission on days 0–7" = "UTI_7dias",
  "GCS <9 at any time" = "Glasgow_menor_a_9",
  "ICU admission" = "UTI_total",
  "Mechanical ventilation" = "ARM_total",
  "Acute neuroimaging abnormalities" = "Imagen_patologica_aguda",
  "Clinical outcome at discharge" = "Evolucion",
  "Death" = "Óbito",
  "No documented neurologic sequelae" = "Recuperación total",
  "Neurologic sequelae" = "Secuelas neurológicas"
)
continuous_ap3 <- c("Plaquetas_ingreso","Proteinorraquia_mg.dl","Celularidad.ml",
                   "Glucorraquia_ingreso","Ratio_glucorraquia_ingreso")
evol_ap3 <- as.character(full_cohort$Evolucion)
levels_ap3 <- c("Óbito","Recuperación total","Secuelas neurológicas")
stopifnot(all(na.omit(evol_ap3) %in% levels_ap3))
appendix_table_3 <- data.frame(Characteristic = names(fields_ap3),
                               matrix("", nrow = length(fields_ap3), ncol = 5))
names(appendix_table_3) <- c("Characteristic", headers_ap3, "p value*")
Control_ap3 <- data.frame()

for (i_ap3 in seq_along(fields_ap3)) {
  v_ap3 <- fields_ap3[[i_ap3]]
  if (v_ap3 == "") next
  is_continuous_ap3 <- v_ap3 %in% continuous_ap3
  if (v_ap3 %in% levels_ap3) {
    x_ap3 <- evol_ap3 == v_ap3
  } else if (v_ap3 == "Evolucion") {
    x_ap3 <- evol_ap3
  } else {
    if (!v_ap3 %in% names(full_cohort)) stop("Missing variable ", v_ap3)
    x_ap3 <- tolower(trimws(as.character(full_cohort[[v_ap3]])))
    x_ap3[x_ap3 %in% c("", "no realizado", "no realizada")] <- NA_character_
    if (is_continuous_ap3) {
      stopifnot(all(is.na(x_ap3) | is.finite(as.numeric(x_ap3))))
      x_ap3 <- as.numeric(x_ap3)
    } else {
      x_ap3[x_ap3 %in% c("1","sí")] <- "si"
      x_ap3[x_ap3 %in% "0"] <- "no"
      options_ap3 <- if (v_ap3 == "Sexo") c("femenino","masculino") else c("no","si")
      if (!all(na.omit(x_ap3) %in% options_ap3)) stop("Check the categories of ", v_ap3)
      x_ap3 <- x_ap3 == options_ap3[2]
    }
  }

  available_ap3 <- integer(4)
  for (j_ap3 in 1:4) {
    y_ap3 <- x_ap3[groups_ap3[[j_ap3]] & !is.na(x_ap3)]
    N_ap3 <- length(y_ap3)
    available_ap3[j_ap3] <- N_ap3
    if (v_ap3 == "Evolucion") next
    value_ap3 <- "—"
    if (N_ap3 > 0 && is_continuous_ap3) {
      lim_ap3 <- if (j_ap3 == 2) range(y_ap3) else quantile(y_ap3, c(.25,.75))
      value_ap3 <- paste0(round(median(y_ap3),2), " (", round(lim_ap3[1],2),
                          "–", round(lim_ap3[2],2), "), n=", N_ap3)
    } else if (N_ap3 > 0) {
      value_ap3 <- paste0(sum(y_ap3), "/", N_ap3)
      if (j_ap3 != 2) value_ap3 <- paste0(value_ap3, sprintf(" (%.1f)",100*mean(y_ap3)))
    }
    appendix_table_3[i_ap3, j_ap3+1] <- value_ap3
  }

  if (v_ap3 %in% levels_ap3) next
  ok_ap3 <- age_ap3 > 15 & !is.na(x_ap3)
  g_ap3 <- age_ap3[ok_ap3] > 60
  y_ap3 <- x_ap3[ok_ap3]
  p_ap3 <- NA_real_
  method_ap3 <- if (is_continuous_ap3) "Kruskal-Wallis" else "Fisher"
  if (length(unique(g_ap3)) == 2 && length(unique(y_ap3)) > 1) {
    p_ap3 <- if (is_continuous_ap3) kruskal.test(y_ap3, g_ap3)$p.value else
      fisher.test(table(g_ap3, y_ap3), workspace = 2000000)$p.value
    appendix_table_3[i_ap3,6] <- if (p_ap3 < .001) "<0.001" else sprintf("%.3f", p_ap3)
  }
  Control_ap3 <- rbind(Control_ap3, data.frame(
    Characteristic=names(fields_ap3)[i_ap3], Overall=available_ap3[1],
    Pediatric=available_ap3[2], Adult_16_60=available_ap3[3],
    Adult_over_60=available_ap3[4], Test=method_ap3, p_value=p_ap3))
}
print(appendix_table_3, row.names=FALSE)

# E.2 Export Appendix Table 3 ----
wb_ap3 <- openxlsx::createWorkbook()
sheet_ap3 <- "Appendix Table 3"
openxlsx::addWorksheet(wb_ap3,sheet_ap3,gridLines=FALSE)
openxlsx::writeData(wb_ap3,sheet_ap3,appendix_table_3,
  headerStyle=openxlsx::createStyle(fgFill="#164866",fontColour="white",textDecoration="bold"))
openxlsx::setColWidths(wb_ap3,sheet_ap3,cols=1:6,widths=c(43,35,35,35,35,13))
openxlsx::freezePane(wb_ap3,sheet_ap3,firstRow=TRUE,firstCol=TRUE)
openxlsx::addStyle(wb_ap3,sheet_ap3,openxlsx::createStyle(fgFill="#DCECF3",textDecoration="bold"),
  rows=which(appendix_table_3[[2]]=="")+1L,cols=1:6,gridExpand=TRUE)
notes_ap3 <- c(
  "* P values compare adults aged 16–60 and >60 years only. Pediatric data are descriptive.",
  "† Early severe disease was defined as GCS <9 at admission or ICU admission on hospital days 0–3, inclusive.",
  "Values are n/N (%) for available data, except pediatric counts (n/N). Continuous data are medians (IQR), with ranges in the pediatric group.",
  "Fisher’s exact test was used for categorical variables and the Kruskal–Wallis test for continuous variables. One global test compares the 3 discharge outcomes.",
  "Blank p values indicate no separate test or insufficient data. CSF, cerebrospinal fluid. GCS, Glasgow Coma Scale. ICU, intensive care unit. IQR, interquartile range.")
for (i_ap3 in seq_along(notes_ap3)) {
  row_ap3 <- nrow(appendix_table_3)+2L+i_ap3
  openxlsx::mergeCells(wb_ap3,sheet_ap3,cols=1:6,rows=row_ap3)
  openxlsx::writeData(wb_ap3,sheet_ap3,notes_ap3[i_ap3],startRow=row_ap3)
}
openxlsx::addWorksheet(wb_ap3,"Control")
openxlsx::writeData(wb_ap3,"Control",Control_ap3)
openxlsx::setColWidths(wb_ap3,"Control",cols=1:7,widths=c(42,15,15,18,18,22,22))
openxlsx::saveWorkbook(wb_ap3,file.path(output_dir,"17_Appendix_Table_3.xlsx"),overwrite=TRUE)

# F. Appendix Table 4 | Data availability ====================================

# F.1 Cohort and denominators ----
base_ap4 <- as.data.frame(full_cohort)
stopifnot(!anyNA(base_ap4$record_id), !anyDuplicated(base_ap4$record_id),
          setequal(base_ap4$record_id, cohort$record_id),
          !anyNA(diagnostic_data_full$record_id), !anyDuplicated(diagnostic_data_full$record_id))

unknown_ap4 <- c("", "na", "n/a", "sin dato", "sin datos", "sin registro",
                  "desconocido", "no consta", "no se sabe", "s/d", "ns/nc")
not_done_ap4 <- c("no realizado", "no realizada", "no se realizó", "no se realizo")
yes_ap4 <- c("si","sí","1","true")
responses_ap4 <- c(yes_ap4, "no","0","false")

# F.2 Variables and labels in publication order ----
fields_ap4 <- c(
  Edad = "Age",
  Sexo = "Sex",
  Comorbilidad = "Any comorbidity",
  Fiebre_ingreso = "Fever at admission",
  Cefalea_ingreso = "Headache at admission",
  Dias_prodromo = "Prodrome duration",
  Dias_internacion_2 = "Time from symptom onset to admission",
  Meningeo_ingreso = "Meningeal signs",
  Cognitivo_ingreso = "Cognitive impairment",
  Convulsiones_ingreso = "Seizures",
  Afasia_ingreso = "Aphasia",
  Extrapiramidal_ingreso = "Extrapyramidal signs",
  Glasgow_ingreso = "Glasgow Coma Scale score",
  Globulos_Blancos_ingreso = "Leukocyte count",
  Plaquetas_ingreso = "Platelet count",
  transaminasas = "Elevated aminotransferase levels",
  Imagen_patologica_aguda = "Acute neuroimaging abnormalities",
  Proteinorraquia_mg.dl = "CSF protein concentration",
  Celularidad.ml = "CSF cell count",
  predominio_linfo = "Lymphocytic predominance",
  Glucosa_LCR = "CSF glucose concentration or CSF-to-serum glucose ratio",
  LCR_patologico_ingreso = "Abnormal CSF findings",
  UTI_total = "ICU admission",
  ARM_total = "Mechanical ventilation",
  IACS = "Healthcare-associated infection",
  Dias_alta_2 = "Length of hospital stay",
  UTI_dias = "Length of ICU stay among ICU patients",
  Ingreso_UTI = "Timing of ICU admission among ICU patients",
  Glasgow_UTI_72hs = "Early severe disease",
  Evolucion = "In-hospital mortality",
  Tiempo_obito = "Time from symptom onset to death",
  Secuelas = "Neurologic sequelae at discharge among survivors",
  Seguimiento = "Postdischarge follow-up among survivors"
)

for (v_ap4 in intersect(c(names(fields_ap4), "Glucorraquia_ingreso", "Ratio_glucorraquia_ingreso",
                           "UTI_ingreso", "Neurologicos_post_alta"), names(base_ap4))) {
  if (is.numeric(base_ap4[[v_ap4]])) next
  x_ap4 <- tolower(trimws(as.character(base_ap4[[v_ap4]])))
  x_ap4[x_ap4 %in% c(unknown_ap4, not_done_ap4)] <- NA_character_
  base_ap4[[v_ap4]] <- x_ap4
}

uti_ap4 <- base_ap4$UTI_total %in% yes_ap4
deaths_ap4 <- base_ap4$Evolucion %in% c("óbito","obito")
survivors_ap4 <- base_ap4$Evolucion %in% c("recuperación total","recuperacion total",
                                       "secuelas neurológicas","secuelas neurologicas")

# F.3 Patient-level availability and eligible populations ----
base_ap4$Glucosa_LCR <- with(base_ap4, !is.na(Glucorraquia_ingreso) | !is.na(Ratio_glucorraquia_ingreso))
base_ap4$Ingreso_UTI <- with(base_ap4, UTI_ingreso %in% yes_ap4 | !is.na(Fecha_UTI_final))
base_ap4$Tiempo_obito <- with(base_ap4, as.Date(Fecha_Alta) >= as.Date(FIS))
base_ap4$Secuelas <- survivors_ap4
base_ap4$Seguimiento <- with(base_ap4,
  (!is.na(Fecha_Control) & (is.na(Fecha_Alta) | as.Date(Fecha_Control) >= as.Date(Fecha_Alta))) |
  (is.finite(Dias_control) & Dias_control >= 0) | Neurologicos_post_alta %in% responses_ap4)

availability_ap4 <- as.data.frame(!is.na(base_ap4[names(fields_ap4)]))
compuestos_ap4 <- c("Glucosa_LCR","Ingreso_UTI","Tiempo_obito","Secuelas","Seguimiento")
availability_ap4[compuestos_ap4] <- base_ap4[compuestos_ap4]
availability_ap4$Glasgow_UTI_72hs <- !is.na(full_cohort$Glasgow_UTI_72hs)
availability_ap4$Dias_prodromo <- is.finite(base_ap4$Dias_prodromo)
availability_ap4$Glasgow_ingreso <- base_ap4$Glasgow_ingreso %in% c("<9","9-14","9–14",3:15)
availability_ap4$UTI_total <- base_ap4$UTI_total %in% responses_ap4
availability_ap4$Evolucion <- deaths_ap4 | survivors_ap4
for (v_ap4 in c("Dias_internacion_2","Dias_alta_2","UTI_dias")) {
  dias_ap4 <- as.numeric(as.character(base_ap4[[v_ap4]]))
  availability_ap4[[v_ap4]] <- is.finite(dias_ap4) & (if (v_ap4 == "UTI_dias") dias_ap4 > 0 else dias_ap4 >= 0)
}
availability_ap4[is.na(availability_ap4)] <- FALSE

# NA excludes ineligible patients. FALSE marks missing data among eligible patients.
availability_ap4[!uti_ap4, c("UTI_dias","Ingreso_UTI")] <- NA
availability_ap4[!deaths_ap4, "Tiempo_obito"] <- NA
availability_ap4[!survivors_ap4, c("Secuelas","Seguimiento")] <- NA

N_ap4 <- colSums(!is.na(availability_ap4))
n_ap4 <- colSums(availability_ap4, na.rm = TRUE)
sources_ap4 <- names(availability_ap4)
sources_ap4[sources_ap4 == "Glucosa_LCR"] <- "Glucorraquia_ingreso OR Ratio_glucorraquia_ingreso"
sources_ap4[sources_ap4 == "Ingreso_UTI"] <- "UTI_ingreso or valid ICU date"
sources_ap4[sources_ap4 == "Glasgow_UTI_72hs"] <- "Admission GCS <9 or ICU admission on days 0–3"
sources_ap4[sources_ap4 == "Tiempo_obito"] <- "Fecha_Alta - FIS"
sources_ap4[sources_ap4 == "Secuelas"] <- "Evolucion"
sources_ap4[sources_ap4 == "Seguimiento"] <- "Fecha_Control, Dias_control or documented neurologic assessment"

Control_ap4 <- data.frame(
  Section = rep(c("Demographic and clinical characteristics","Neurologic findings at admission",
                  "Laboratory and imaging findings","Clinical course","Outcomes and follow-up"),
                c(7,6,9,7,4)),
  Variable = unname(fields_ap4),
  Eligible = N_ap4, Available = n_ap4, Unavailable = N_ap4 - n_ap4,
  Available_pct = ifelse(N_ap4 == 0, "—", sprintf("%d (%.1f)", n_ap4, 100*n_ap4/N_ap4)),
  Unavailable_pct = ifelse(N_ap4 == 0, "—", sprintf("%d (%.1f)", N_ap4-n_ap4, 100*(N_ap4-n_ap4)/N_ap4)),
  Source = sources_ap4, row.names = NULL
)
appendix_table_4 <- Control_ap4[c("Section","Variable","Eligible","Available_pct","Unavailable_pct")]
names(appendix_table_4) <- c("Section","Variable","Eligible patients, no.",
                             "Available, no. (%)","Unavailable, no. (%)")
print(appendix_table_4, row.names = FALSE)

# F.4 Diagnostic tests and missing results ----
tests_ap4 <- c("PCR_LCR","IgM_LCR","IgM_suero","Neutralización_1era","Neutralización_2da")
missing_ap4 <- setdiff(tests_ap4, names(diagnostic_data_full))
order_ap4 <- match(full_cohort$record_id, diagnostic_data_full$record_id)
tests_summary_ap4 <- data.frame()
for (v_ap4 in intersect(tests_ap4, names(diagnostic_data_full))) {
  x_ap4 <- tolower(trimws(as.character(diagnostic_data_full[[v_ap4]][order_ap4])))
  x_ap4[x_ap4 %in% unknown_ap4] <- NA_character_
  result_ap4 <- x_ap4 %in% c("reactivo","no reactivo")
  tests_summary_ap4 <- rbind(tests_summary_ap4, data.frame(
    Test = v_ap4, Result_available = sum(result_ap4),
    Not_performed = sum(x_ap4 %in% not_done_ap4), Unknown = sum(is.na(x_ap4)),
    Other = sum(!is.na(x_ap4) & !result_ap4 & !x_ap4 %in% not_done_ap4)))
}

# F.5 Export aggregate data without identifiers ----
file_ap4 <- file.path(output_dir,"WEE_Appendix_Table_4.xlsx")
wb_ap4 <- openxlsx::createWorkbook()
sheet_ap4 <- "Appendix Table 4"
openxlsx::addWorksheet(wb_ap4,sheet_ap4,gridLines=FALSE)
openxlsx::setColWidths(wb_ap4,sheet_ap4,cols=1:5,widths=c(35,54,23,22,24))
openxlsx::mergeCells(wb_ap4,sheet_ap4,cols=1:5,rows=1)
openxlsx::writeData(wb_ap4,sheet_ap4,"Appendix Table 4. Availability of clinical and laboratory data among hospitalized patients with western equine encephalitis, Argentina, 2023–2024")
openxlsx::writeData(wb_ap4,sheet_ap4,appendix_table_4,startRow=3,
  headerStyle=openxlsx::createStyle(fgFill="#173C5C",fontColour="white",textDecoration="bold"))
openxlsx::addStyle(wb_ap4,sheet_ap4,openxlsx::createStyle(wrapText=TRUE,valign="center"),
  rows=4:(nrow(appendix_table_4)+3),cols=1:5,gridExpand=TRUE)
openxlsx::setRowHeights(wb_ap4,sheet_ap4,rows=4:(nrow(appendix_table_4)+3),heights=33)
openxlsx::freezePane(wb_ap4,sheet_ap4,firstActiveRow=4)
notes_ap4 <- c(
 "Percentages use the eligible population for each variable. CSF, cerebrospinal fluid. ICU, intensive care unit.",
 "Unavailable includes unrecorded or unusable data and investigations not performed. Follow-up availability refers to documented assessments after discharge.",
 "Early severe disease was defined as a Glasgow Coma Scale score <9 at admission or ICU admission on hospital days 0–3.")
for (i_ap4 in seq_along(notes_ap4)) {
  row_ap4 <- nrow(appendix_table_4)+4+i_ap4
  openxlsx::mergeCells(wb_ap4,sheet_ap4,cols=1:5,rows=row_ap4)
  openxlsx::writeData(wb_ap4,sheet_ap4,notes_ap4[i_ap4],startRow=row_ap4)
}
aux_ap4 <- list(Control=Control_ap4)
if (nrow(tests_summary_ap4)) aux_ap4$Diagnostic_tests <- tests_summary_ap4
if (length(missing_ap4)) aux_ap4$Review <- data.frame(Missing_fields=missing_ap4)
for (h_ap4 in names(aux_ap4)) {
  openxlsx::addWorksheet(wb_ap4,h_ap4)
  openxlsx::writeData(wb_ap4,h_ap4,aux_ap4[[h_ap4]])
  openxlsx::setColWidths(wb_ap4,h_ap4,cols=seq_len(ncol(aux_ap4[[h_ap4]])),widths="auto")
}
openxlsx::saveWorkbook(wb_ap4,file_ap4,overwrite=TRUE)

# G. Discharge outcome, mortality and neurologic sequelae in adults ====================================

adult_cohort <- full_cohort %>% filter(Edad > 15) %>% droplevels()
vars_lcr_18 <- vars_lcr_17

# G.1 Discharge outcome in adults ----
wb_adult_outcomes <- createWorkbook()

## G.1.1 Demographics ----
t18b_demo <- gts_bivar(
  adult_cohort,
  by_var = "Evolucion",
  vars   = c("Edad", "Sexo")
)
print(t18b_demo)
add_gts_sheet(wb_adult_outcomes, "01_Demographics", t18b_demo)

## G.1.2 Comorbidities ----
t18b_comorbidities <- gts_bivar(
  adult_cohort,
  by_var = "Evolucion",
  vars   = c("Obesidad", "Diabetes", "HTA", "Ins_cardiaca", "Cirrosis",
             "EPOC", "Inmunocompromiso", "Desnutricion", "ERC",
             "Enf_neurologica", "Comorbilidad", "Comorbilidad_No_HTA")
)
print(t18b_comorbidities)
add_gts_sheet(wb_adult_outcomes, "02_Comorbidities", t18b_comorbidities)

## G.1.3 Clinical presentation ----

t18b_clinical <- gts_bivar(
  adult_cohort,
  by_var = "Evolucion",
  vars   = c("Fiebre_ingreso", "Cefalea_ingreso", "Vomitos_ingreso",
             "Diarrea_ingreso", "Dias_prodromo", "Mioartralgias_ingreso", "Astenia_ingreso")
)
print(t18b_clinical)
add_gts_sheet(wb_adult_outcomes, "03_Clinical", t18b_clinical)

## G.1.4 Neurologic findings ----

t18b_neuro <- gts_bivar(
  adult_cohort,
  by_var = "Evolucion",
  vars   = c("Neurologicos_ingreso", "Meningeo_ingreso", "Cognitivo_ingreso", "Convulsiones_ingreso",
             "Extrapiramidal_ingreso", "Afasia_ingreso")
)
print(t18b_neuro)
add_gts_sheet(wb_adult_outcomes, "04_Neurologic", t18b_neuro)

## G.1.5 Laboratory findings ----
t18b_lab <- gts_bivar(
  adult_cohort,
  by_var = "Evolucion",
  vars   = c("Globulos_Blancos_ingreso", "Plaquetas_ingreso",
             "GOT_ingreso", "GPT_ingreso",
             "leucocitosis_2", "plaquetopenia_2", "transaminasas")
)
print(t18b_lab)
add_gts_sheet(wb_adult_outcomes, "05_Laboratory", t18b_lab)

## G.1.6 Cerebrospinal fluid ----

t18b_csf <- gts_bivar(
  adult_cohort,
  by_var = "Evolucion",
  vars   = vars_lcr_18
)
print(t18b_csf)
add_gts_sheet(wb_adult_outcomes, "06_CSF", t18b_csf)

## G.1.7 Disease severity ----
t18b_severity <- gts_bivar(
  adult_cohort,
  by_var = "Evolucion",
  vars   = c("Glasgow_ingreso", "Glasgow_9_ingreso", "Glasgow_15_ingreso",
             "Glasgow_menor_a_9", "Glasgow_menor_a_15",
             "ARM_ingreso", "UTI_ingreso", "Ins_renal_ingreso", "Dialisis_ingreso",
             "UTI_72hs", "UTI_7dias", "Glasgow_UTI_72hs",
             "Dias_FIS_UTI", "Dias_Ingreso_UTI",
             "ARM_total", "UTI_total", "IACS", "Grave",
             "Imagen_patologica_aguda", "TAC_aguda_2", "RM_patología_aguda_2")
)
print(t18b_severity)
add_gts_sheet(wb_adult_outcomes, "07_Severity", t18b_severity)

## G.1.8 Sequelae at discharge among survivors ----
t18b_sequelae <- gts_bivar(
  adult_cohort %>% filter(Evolucion %in% c("Recuperación total","Secuelas neurológicas")) %>% droplevels(),
  by_var = "Evolucion",
  vars   = c(adult_vars ,
             "Dias_control")
)
print(t18b_sequelae)
add_gts_sheet(wb_adult_outcomes, "08_Sequelae", t18b_sequelae)

## G.1.9 Save workbook ----
saveWorkbook(
  wb_adult_outcomes,
  file.path(output_dir, "18_discharge_outcome_adults.xlsx"),
  overwrite = TRUE
)

# G.2 Mortality in adults ----

adult_mortality <- adult_cohort %>%
  mutate(Evolucion_2 = case_when(
    Evolucion == "Óbito" ~ "Óbito",
    Evolucion == "Recuperación total" ~ "Vivo",
    Evolucion == "Secuelas neurológicas" ~ "Vivo",
    TRUE ~ NA_character_
  )) %>% filter(!is.na(Evolucion_2))

wb_adult_mortality <- createWorkbook()

## G.2.1 Demographics ----
t18c_demo <- gts_bivar(
  adult_mortality,
  by_var = "Evolucion_2",
  vars   = c("Edad", "Sexo")
)
print(t18c_demo)
add_gts_sheet(wb_adult_mortality, "01_Demographics", t18c_demo)

## G.2.2 Comorbidities ----
t18c_comorbidities <- gts_bivar(
  adult_mortality,
  by_var = "Evolucion_2",
  vars   = c("Obesidad", "Diabetes", "HTA", "Ins_cardiaca", "Cirrosis",
             "EPOC", "Inmunocompromiso", "Desnutricion", "ERC",
             "Enf_neurologica", "Comorbilidad", "Comorbilidad_No_HTA")
)
print(t18c_comorbidities)
add_gts_sheet(wb_adult_mortality, "02_Comorbidities", t18c_comorbidities)

## G.2.3 Clinical presentation ----

t18c_clinical <- gts_bivar(
  adult_mortality,
  by_var = "Evolucion_2",
  vars   = c("Fiebre_ingreso", "Cefalea_ingreso", "Vomitos_ingreso",
             "Diarrea_ingreso", "Mioartralgias_ingreso", "Astenia_ingreso",
             "Dias_prodromo")
)
print(t18c_clinical)
add_gts_sheet(wb_adult_mortality, "03_Clinical", t18c_clinical)

## G.2.4 Neurologic findings ----

t18c_neuro <- gts_bivar(
  adult_mortality,
  by_var = "Evolucion_2",
  vars   = c("Neurologicos_ingreso", "Meningeo_ingreso", "Cognitivo_ingreso", "Convulsiones_ingreso",
             "Extrapiramidal_ingreso", "Afasia_ingreso")
)
print(t18c_neuro)
add_gts_sheet(wb_adult_mortality, "04_Neurologic", t18c_neuro)

## G.2.5 Laboratory findings ----
t18c_lab <- gts_bivar(
  adult_mortality,
  by_var = "Evolucion_2",
  vars   = c("Globulos_Blancos_ingreso", "Plaquetas_ingreso",
             "GOT_ingreso", "GPT_ingreso",
             "leucocitosis_2", "plaquetopenia_2", "transaminasas")
)
print(t18c_lab)
add_gts_sheet(wb_adult_mortality, "05_Laboratory", t18c_lab)

## G.2.6 Cerebrospinal fluid ----

t18c_csf <- gts_bivar(
  adult_mortality,
  by_var = "Evolucion_2",
  vars   = vars_lcr_18
)
print(t18c_csf)
add_gts_sheet(wb_adult_mortality, "06_CSF", t18c_csf)

## G.2.7 Disease severity ----
t18c_severity <- gts_bivar(
  adult_mortality,
  by_var = "Evolucion_2",
  vars   = c("Glasgow_ingreso", "Glasgow_9_ingreso", "Glasgow_15_ingreso",
             "Glasgow_menor_a_9", "Glasgow_menor_a_15",
             "ARM_ingreso", "UTI_ingreso", "Ins_renal_ingreso", "Dialisis_ingreso",
             "UTI_72hs", "UTI_7dias", "Glasgow_UTI_72hs",
             "Dias_FIS_UTI", "Dias_Ingreso_UTI",
             "ARM_total", "UTI_total", "IACS", "Grave",
             "Imagen_patologica_aguda", "TAC_aguda_2", "RM_patología_aguda_2")
)
print(t18c_severity)
add_gts_sheet(wb_adult_mortality, "07_Severity", t18c_severity)

## G.2.8 Sequelae at discharge among survivors ----
t18c_sequelae <- adult_mortality %>%
  filter(Evolucion_2=="Vivo") %>%
  select(all_of(c(adult_vars,"Dias_control"))) %>%
  gtsummary::tbl_summary()
print(t18c_sequelae)
add_gts_sheet(wb_adult_mortality, "08_Sequelae", t18c_sequelae)

## G.2.9 Save workbook ----
saveWorkbook(
  wb_adult_mortality,
  file.path(output_dir, "18_mortality_adults.xlsx"),
  overwrite = TRUE
)

# G.3 Sequelae in adult survivors ----

adult_sequelae <- adult_cohort %>%
  filter(Evolucion %in% c("Recuperación total","Secuelas neurológicas")) %>%
  droplevels()

wb_adult_sequelae <- createWorkbook()

## G.3.1 Demographics ----
t18d_demo <- gts_bivar(
  adult_sequelae,
  by_var = "Evolucion",
  vars   = c("Edad", "Sexo")
)
print(t18d_demo)
add_gts_sheet(wb_adult_sequelae, "01_Demographics", t18d_demo)

## G.3.2 Comorbidities ----
t18d_comorbidities <- gts_bivar(
  adult_sequelae,
  by_var = "Evolucion",
  vars   = c("Obesidad", "Diabetes", "HTA", "Ins_cardiaca", "Cirrosis",
             "EPOC", "Inmunocompromiso", "Desnutricion", "ERC",
             "Enf_neurologica", "Comorbilidad", "Comorbilidad_No_HTA")
)
print(t18d_comorbidities)
add_gts_sheet(wb_adult_sequelae, "02_Comorbidities", t18d_comorbidities)

## G.3.3 Clinical presentation ----

t18d_clinical <- gts_bivar(
  adult_sequelae,
  by_var = "Evolucion",
  vars   = c("Fiebre_ingreso", "Cefalea_ingreso", "Vomitos_ingreso",
             "Diarrea_ingreso", "Mioartralgias_ingreso", "Astenia_ingreso", "Dias_prodromo")
)
print(t18d_clinical)
add_gts_sheet(wb_adult_sequelae, "03_Clinical", t18d_clinical)

## G.3.4 Neurologic findings ----

t18d_neuro <- gts_bivar(
  adult_sequelae,
  by_var = "Evolucion",
  vars   = c("Neurologicos_ingreso", "Meningeo_ingreso", "Cognitivo_ingreso", "Convulsiones_ingreso",
             "Extrapiramidal_ingreso", "Afasia_ingreso")
)
print(t18d_neuro)
add_gts_sheet(wb_adult_sequelae, "04_Neurologic", t18d_neuro)

## G.3.5 Laboratory findings ----
t18d_lab <- gts_bivar(
  adult_sequelae,
  by_var = "Evolucion",
  vars   = c("Globulos_Blancos_ingreso", "Plaquetas_ingreso",
             "GOT_ingreso", "GPT_ingreso",
             "leucocitosis_2", "plaquetopenia_2", "transaminasas")
)
print(t18d_lab)
add_gts_sheet(wb_adult_sequelae, "05_Laboratory", t18d_lab)

## G.3.6 Cerebrospinal fluid ----

t18d_csf <- gts_bivar(
  adult_sequelae,
  by_var = "Evolucion",
  vars   = vars_lcr_18
)
print(t18d_csf)
add_gts_sheet(wb_adult_sequelae, "06_CSF", t18d_csf)

## G.3.7 Disease severity ----
t18d_severity <- gts_bivar(
  adult_sequelae,
  by_var = "Evolucion",
  vars   = c("Glasgow_ingreso", "Glasgow_9_ingreso", "Glasgow_15_ingreso",
             "Glasgow_menor_a_9", "Glasgow_menor_a_15",
             "ARM_ingreso", "UTI_ingreso", "Ins_renal_ingreso", "Dialisis_ingreso",
             "UTI_72hs", "UTI_7dias", "Glasgow_UTI_72hs",
             "Dias_FIS_UTI", "Dias_Ingreso_UTI",
             "ARM_total", "UTI_total", "IACS", "Grave",
             "Imagen_patologica_aguda", "TAC_aguda_2", "RM_patología_aguda_2")
)
print(t18d_severity)
add_gts_sheet(wb_adult_sequelae, "07_Severity", t18d_severity)

## G.3.8 Sequelae at discharge among survivors ----
t18d_sequelae <- gts_bivar(
  adult_sequelae,
  by_var = "Evolucion",
  vars   = c(adult_vars ,
             "Dias_control")
)
print(t18d_sequelae)
add_gts_sheet(wb_adult_sequelae, "08_Sequelae", t18d_sequelae)

## G.3.9 Save workbook ----
saveWorkbook(
  wb_adult_sequelae,
  file.path(output_dir, "18_sequelae_adults.xlsx"),
  overwrite = TRUE
)

# H. Firth logistic regression | Crude and adjusted odds ratios ====================================

# H.1 Prepare the regression datasets ----

adult_models <- adult_cohort %>%
  mutate(

    Edad_10 = Edad / 10,

    death = case_when(
      Evolucion == "Óbito" ~ 1,
      Evolucion %in% c("Recuperación total",
                       "Secuelas neurológicas") ~ 0,
      TRUE ~ NA_real_
    ),

    sequela = case_when(
      Evolucion == "Secuelas neurológicas" ~ 1,
      Evolucion == "Recuperación total" ~ 0,
      TRUE ~ NA_real_
    ),

    male = case_when(
      Sexo == "Masculino" ~ 1,
      Sexo == "Femenino" ~ 0,
      TRUE ~ NA_real_
    )
  )

adult_models <- adult_models %>%
  mutate(

    convulsiones = case_when(
      Convulsiones_ingreso == "Si" ~ 1,
      Convulsiones_ingreso == "No" ~ 0,
      TRUE ~ NA_real_
    ),

    proteina10 = Proteinorraquia_mg.dl / 10,

    glasgow_uti = case_when(
      Glasgow_UTI_72hs == "Si" ~ 1,
      Glasgow_UTI_72hs == "No" ~ 0,
      TRUE ~ NA_real_
    ),

    Imagen_patologica_aguda = case_when(
      Imagen_patologica_aguda == "Si" ~ 1,
      Imagen_patologica_aguda == "No" ~ 0,
      TRUE ~ NA_real_
    ),

    gcs9 = case_when(
      Glasgow_ingreso == "<9" ~ 1,
      Glasgow_ingreso %in% c("9-14", "15") ~ 0,
      TRUE ~ NA_real_
    ),

    # Both GCS indicators enter the same model. A score of 15 is the reference.
    gcs9_14 = case_when(
      Glasgow_ingreso == "9-14" ~ 1,
      Glasgow_ingreso %in% c("<9", "15") ~ 0,
      TRUE ~ NA_real_
    ),

    gcs15 = case_when(
      Glasgow_ingreso %in% c("<9", "9-14") ~ 1,
      Glasgow_ingreso == "15" ~ 0,
      TRUE ~ NA_real_
    )
  )

print(table(adult_models$Glasgow_ingreso, useNA = "always"))
print(table(adult_models$Evolucion, useNA = "always"))

gcs_terms <- c("gcs9", "gcs9_14")
gcs_labels <- c("Admission GCS <9 vs. 15", "Admission GCS 9-14 vs. 15")

# H.2 Mortality ----
## H.2.1 Age per decade ----
d1 <- adult_models %>%
  select(death, Edad_10, male) %>%
  drop_na()

m1_crude <- logistf(
  death ~ Edad_10,
  data = d1
)

m1_adj <- logistf(
  death ~ Edad_10 + male,
  data = d1
)

r1 <- data.frame(
  Variable = "Age, per 10-year increase",
  N = nrow(d1),
  Events = sum(d1$death),

  OR_crude = exp(coef(m1_crude)["Edad_10"]),
  LCL_crude = exp(m1_crude$ci.lower["Edad_10"]),
  UCL_crude = exp(m1_crude$ci.upper["Edad_10"]),
  p_crude = m1_crude$prob["Edad_10"],

  OR_adjusted = exp(coef(m1_adj)["Edad_10"]),
  LCL_adjusted = exp(m1_adj$ci.lower["Edad_10"]),
  UCL_adjusted = exp(m1_adj$ci.upper["Edad_10"]),
  p_adjusted = m1_adj$prob["Edad_10"]
)

## H.2.2 Sex ----
d2 <- adult_models %>%
  select(death, male, Edad_10) %>%
  drop_na()

m2_crude <- logistf(
  death ~ male,
  data = d2
)

m2_adj <- logistf(
  death ~ male + Edad_10,
  data = d2
)

r2 <- data.frame(
  Variable = "Male sex",
  N = nrow(d2),
  Events = sum(d2$death),

  OR_crude = exp(coef(m2_crude)["male"]),
  LCL_crude = exp(m2_crude$ci.lower["male"]),
  UCL_crude = exp(m2_crude$ci.upper["male"]),
  p_crude = m2_crude$prob["male"],

  OR_adjusted = exp(coef(m2_adj)["male"]),
  LCL_adjusted = exp(m2_adj$ci.lower["male"]),
  UCL_adjusted = exp(m2_adj$ci.upper["male"]),
  p_adjusted = m2_adj$prob["male"]
)

## H.2.3 Seizures at admission ----
d3 <- adult_models %>%
  select(death, convulsiones, Edad_10, male) %>%
  drop_na()

m3_crude <- logistf(
  death ~ convulsiones,
  data = d3
)

m3_adj <- logistf(
  death ~ convulsiones + Edad_10 + male,
  data = d3
)

r3 <- data.frame(
  Variable = "Seizures at admission",
  N = nrow(d3),
  Events = sum(d3$death),

  OR_crude = exp(coef(m3_crude)["convulsiones"]),
  LCL_crude = exp(m3_crude$ci.lower["convulsiones"]),
  UCL_crude = exp(m3_crude$ci.upper["convulsiones"]),
  p_crude = m3_crude$prob["convulsiones"],

  OR_adjusted = exp(coef(m3_adj)["convulsiones"]),
  LCL_adjusted = exp(m3_adj$ci.lower["convulsiones"]),
  UCL_adjusted = exp(m3_adj$ci.upper["convulsiones"]),
  p_adjusted = m3_adj$prob["convulsiones"]
)

## H.2.4 CSF protein per 10 mg/dL ----
d4 <- adult_models %>%
  select(death, proteina10, Edad_10, male) %>%
  drop_na()

m4_crude <- logistf(
  death ~ proteina10,
  data = d4
)

m4_adj <- logistf(
  death ~ proteina10 + Edad_10 + male,
  data = d4
)

r4 <- data.frame(
  Variable = "CSF protein, per 10 mg/dL",
  N = nrow(d4),
  Events = sum(d4$death),

  OR_crude = exp(coef(m4_crude)["proteina10"]),
  LCL_crude = exp(m4_crude$ci.lower["proteina10"]),
  UCL_crude = exp(m4_crude$ci.upper["proteina10"]),
  p_crude = m4_crude$prob["proteina10"],

  OR_adjusted = exp(coef(m4_adj)["proteina10"]),
  LCL_adjusted = exp(m4_adj$ci.lower["proteina10"]),
  UCL_adjusted = exp(m4_adj$ci.upper["proteina10"]),
  p_adjusted = m4_adj$prob["proteina10"]
)

## H.2.5 Early severe disease ----
d5 <- adult_models %>%
  select(death, glasgow_uti, Edad_10, male) %>%
  drop_na()

m5_crude <- logistf(
  death ~ glasgow_uti,
  data = d5
)

m5_adj <- logistf(
  death ~ glasgow_uti + Edad_10 + male,
  data = d5
)

r5 <- data.frame(
  Variable = "Admission GCS <9 or ICU admission days 0-3",
  N = nrow(d5),
  Events = sum(d5$death),

  OR_crude = exp(coef(m5_crude)["glasgow_uti"]),
  LCL_crude = exp(m5_crude$ci.lower["glasgow_uti"]),
  UCL_crude = exp(m5_crude$ci.upper["glasgow_uti"]),
  p_crude = m5_crude$prob["glasgow_uti"],

  OR_adjusted = exp(coef(m5_adj)["glasgow_uti"]),
  LCL_adjusted = exp(m5_adj$ci.lower["glasgow_uti"]),
  UCL_adjusted = exp(m5_adj$ci.upper["glasgow_uti"]),
  p_adjusted = m5_adj$prob["glasgow_uti"]
)

## H.2.6 Acute neuroimaging abnormalities ----
d6 <- adult_models %>%
  select(death, Imagen_patologica_aguda, Edad_10, male) %>%
  drop_na()

m6_crude <- logistf(
  death ~ Imagen_patologica_aguda,
  data = d6
)

m6_adj <- logistf(
  death ~ Imagen_patologica_aguda + Edad_10 + male,
  data = d6
)

r6 <- data.frame(
  Variable = "Acute CT or MRI abnormality",
  N = nrow(d6),
  Events = sum(d6$death),

  OR_crude = exp(coef(m6_crude)["Imagen_patologica_aguda"]),
  LCL_crude = exp(m6_crude$ci.lower["Imagen_patologica_aguda"]),
  UCL_crude = exp(m6_crude$ci.upper["Imagen_patologica_aguda"]),
  p_crude = m6_crude$prob["Imagen_patologica_aguda"],

  OR_adjusted = exp(coef(m6_adj)["Imagen_patologica_aguda"]),
  LCL_adjusted = exp(m6_adj$ci.lower["Imagen_patologica_aguda"]),
  UCL_adjusted = exp(m6_adj$ci.upper["Imagen_patologica_aguda"]),
  p_adjusted = m6_adj$prob["Imagen_patologica_aguda"]
)

## H.2.7 Prodrome duration ----
d_prod <- adult_models %>%
  select(
    death,
    Dias_prodromo,
    Edad_10,
    male
  ) %>%
  drop_na()

m_prod_crude <- logistf(
  death ~ Dias_prodromo,
  data = d_prod
)

m_prod_adj <- logistf(
  death ~ Dias_prodromo + Edad_10 + male,
  data = d_prod
)

r_prod <- data.frame(
  Variable = "Prodrome duration, per day",
  N = nrow(d_prod),
  Events = sum(d_prod$death),

  OR_crude = exp(coef(m_prod_crude)["Dias_prodromo"]),
  LCL_crude = exp(m_prod_crude$ci.lower["Dias_prodromo"]),
  UCL_crude = exp(m_prod_crude$ci.upper["Dias_prodromo"]),
  p_crude = m_prod_crude$prob["Dias_prodromo"],

  OR_adjusted = exp(coef(m_prod_adj)["Dias_prodromo"]),
  LCL_adjusted = exp(m_prod_adj$ci.lower["Dias_prodromo"]),
  UCL_adjusted = exp(m_prod_adj$ci.upper["Dias_prodromo"]),
  p_adjusted = m_prod_adj$prob["Dias_prodromo"]
)

## H.2.8 Admission GCS score (reference 15) ----
m_gcs_data <- adult_models %>%
  select(death, gcs9, gcs9_14, Edad_10, male) %>%
  drop_na()

m_gcs_crude <- logistf(death ~ gcs9 + gcs9_14, data = m_gcs_data)
m_gcs_adj <- logistf(death ~ gcs9 + gcs9_14 + Edad_10 + male, data = m_gcs_data)

r_gcs <- data.frame(
  Variable = gcs_labels,
  N = nrow(m_gcs_data),
  Events = sum(m_gcs_data$death),
  OR_crude = exp(coef(m_gcs_crude)[gcs_terms]),
  LCL_crude = exp(m_gcs_crude$ci.lower[gcs_terms]),
  UCL_crude = exp(m_gcs_crude$ci.upper[gcs_terms]),
  p_crude = m_gcs_crude$prob[gcs_terms],
  OR_adjusted = exp(coef(m_gcs_adj)[gcs_terms]),
  LCL_adjusted = exp(m_gcs_adj$ci.lower[gcs_terms]),
  UCL_adjusted = exp(m_gcs_adj$ci.upper[gcs_terms]),
  p_adjusted = m_gcs_adj$prob[gcs_terms],
  row.names = NULL
)

OR_death <- bind_rows(
  r1, r2, r3, r4, r_gcs, r5, r6, r_prod
)

# H.3 Neurologic sequelae in survivors ----
adult_survivors <- adult_models %>%
  filter(
    Evolucion %in% c(
      "Recuperación total",
      "Secuelas neurológicas"
    )
  )

## H.3.1 Age per decade ----
s1_data <- adult_survivors %>%
  select(sequela, Edad_10, male) %>%
  drop_na()

s1_crude <- logistf(
  sequela ~ Edad_10,
  data = s1_data
)

s1_adj <- logistf(
  sequela ~ Edad_10 + male,
  data = s1_data
)

s1 <- data.frame(
  Variable = "Age, per 10-year increase",
  N = nrow(s1_data),
  Events = sum(s1_data$sequela),

  OR_crude = exp(coef(s1_crude)["Edad_10"]),
  LCL_crude = exp(s1_crude$ci.lower["Edad_10"]),
  UCL_crude = exp(s1_crude$ci.upper["Edad_10"]),
  p_crude = s1_crude$prob["Edad_10"],

  OR_adjusted = exp(coef(s1_adj)["Edad_10"]),
  LCL_adjusted = exp(s1_adj$ci.lower["Edad_10"]),
  UCL_adjusted = exp(s1_adj$ci.upper["Edad_10"]),
  p_adjusted = s1_adj$prob["Edad_10"]
)

## H.3.2 Sex ----
s2_data <- adult_survivors %>%
  select(sequela, male, Edad_10) %>%
  drop_na()

s2_crude <- logistf(
  sequela ~ male,
  data = s2_data
)

s2_adj <- logistf(
  sequela ~ male + Edad_10,
  data = s2_data
)

s2 <- data.frame(
  Variable = "Male sex",
  N = nrow(s2_data),
  Events = sum(s2_data$sequela),

  OR_crude = exp(coef(s2_crude)["male"]),
  LCL_crude = exp(s2_crude$ci.lower["male"]),
  UCL_crude = exp(s2_crude$ci.upper["male"]),
  p_crude = s2_crude$prob["male"],

  OR_adjusted = exp(coef(s2_adj)["male"]),
  LCL_adjusted = exp(s2_adj$ci.lower["male"]),
  UCL_adjusted = exp(s2_adj$ci.upper["male"]),
  p_adjusted = s2_adj$prob["male"]
)

## H.3.3 Seizures at admission ----
s3_data <- adult_survivors %>%
  select(sequela, convulsiones, Edad_10, male) %>%
  drop_na()

s3_crude <- logistf(
  sequela ~ convulsiones,
  data = s3_data
)

s3_adj <- logistf(
  sequela ~ convulsiones + Edad_10 + male,
  data = s3_data
)

s3 <- data.frame(
  Variable = "Seizures at admission",
  N = nrow(s3_data),
  Events = sum(s3_data$sequela),

  OR_crude = exp(coef(s3_crude)["convulsiones"]),
  LCL_crude = exp(s3_crude$ci.lower["convulsiones"]),
  UCL_crude = exp(s3_crude$ci.upper["convulsiones"]),
  p_crude = s3_crude$prob["convulsiones"],

  OR_adjusted = exp(coef(s3_adj)["convulsiones"]),
  LCL_adjusted = exp(s3_adj$ci.lower["convulsiones"]),
  UCL_adjusted = exp(s3_adj$ci.upper["convulsiones"]),
  p_adjusted = s3_adj$prob["convulsiones"]
)

## H.3.4 CSF protein per 10 mg/dL ----
s4_data <- adult_survivors %>%
  select(sequela, proteina10, Edad_10, male) %>%
  drop_na()

s4_crude <- logistf(
  sequela ~ proteina10,
  data = s4_data
)

s4_adj <- logistf(
  sequela ~ proteina10 + Edad_10 + male,
  data = s4_data
)

s4 <- data.frame(
  Variable = "CSF protein, per 10 mg/dL",
  N = nrow(s4_data),
  Events = sum(s4_data$sequela),

  OR_crude = exp(coef(s4_crude)["proteina10"]),
  LCL_crude = exp(s4_crude$ci.lower["proteina10"]),
  UCL_crude = exp(s4_crude$ci.upper["proteina10"]),
  p_crude = s4_crude$prob["proteina10"],

  OR_adjusted = exp(coef(s4_adj)["proteina10"]),
  LCL_adjusted = exp(s4_adj$ci.lower["proteina10"]),
  UCL_adjusted = exp(s4_adj$ci.upper["proteina10"]),
  p_adjusted = s4_adj$prob["proteina10"]
)

## H.3.5 Early severe disease ----
s5_data <- adult_survivors %>%
  select(sequela, glasgow_uti, Edad_10, male) %>%
  drop_na()

s5_crude <- logistf(
  sequela ~ glasgow_uti,
  data = s5_data
)

s5_adj <- logistf(
  sequela ~ glasgow_uti + Edad_10 + male,
  data = s5_data
)

s5 <- data.frame(
  Variable = "Admission GCS <9 or ICU admission days 0-3",
  N = nrow(s5_data),
  Events = sum(s5_data$sequela),

  OR_crude = exp(coef(s5_crude)["glasgow_uti"]),
  LCL_crude = exp(s5_crude$ci.lower["glasgow_uti"]),
  UCL_crude = exp(s5_crude$ci.upper["glasgow_uti"]),
  p_crude = s5_crude$prob["glasgow_uti"],

  OR_adjusted = exp(coef(s5_adj)["glasgow_uti"]),
  LCL_adjusted = exp(s5_adj$ci.lower["glasgow_uti"]),
  UCL_adjusted = exp(s5_adj$ci.upper["glasgow_uti"]),
  p_adjusted = s5_adj$prob["glasgow_uti"]
)

## H.3.6 Acute neuroimaging abnormalities ----
s6_data <- adult_survivors %>%
  select(sequela, Imagen_patologica_aguda, Edad_10, male) %>%
  drop_na()

s6_crude <- logistf(
  sequela ~ Imagen_patologica_aguda,
  data = s6_data
)

s6_adj <- logistf(
  sequela ~ Imagen_patologica_aguda + Edad_10 + male,
  data = s6_data
)

s6 <- data.frame(
  Variable = "Acute CT or MRI abnormality",
  N = nrow(s6_data),
  Events = sum(s6_data$sequela),

  OR_crude = exp(coef(s6_crude)["Imagen_patologica_aguda"]),
  LCL_crude = exp(s6_crude$ci.lower["Imagen_patologica_aguda"]),
  UCL_crude = exp(s6_crude$ci.upper["Imagen_patologica_aguda"]),
  p_crude = s6_crude$prob["Imagen_patologica_aguda"],

  OR_adjusted = exp(coef(s6_adj)["Imagen_patologica_aguda"]),
  LCL_adjusted = exp(s6_adj$ci.lower["Imagen_patologica_aguda"]),
  UCL_adjusted = exp(s6_adj$ci.upper["Imagen_patologica_aguda"]),
  p_adjusted = s6_adj$prob["Imagen_patologica_aguda"]
)

## H.3.7 Prodrome duration ----
s_prod_data <- adult_survivors %>%
  select(
    sequela,
    Dias_prodromo,
    Edad_10,
    male
  ) %>%
  drop_na()

s_prod_crude <- logistf(
  sequela ~ Dias_prodromo,
  data = s_prod_data
)

s_prod_adj <- logistf(
  sequela ~ Dias_prodromo + Edad_10 + male,
  data = s_prod_data
)

s_prod <- data.frame(
  Variable = "Prodrome duration, per day",
  N = nrow(s_prod_data),
  Events = sum(s_prod_data$sequela),

  OR_crude = exp(coef(s_prod_crude)["Dias_prodromo"]),
  LCL_crude = exp(s_prod_crude$ci.lower["Dias_prodromo"]),
  UCL_crude = exp(s_prod_crude$ci.upper["Dias_prodromo"]),
  p_crude = s_prod_crude$prob["Dias_prodromo"],

  OR_adjusted = exp(coef(s_prod_adj)["Dias_prodromo"]),
  LCL_adjusted = exp(s_prod_adj$ci.lower["Dias_prodromo"]),
  UCL_adjusted = exp(s_prod_adj$ci.upper["Dias_prodromo"]),
  p_adjusted = s_prod_adj$prob["Dias_prodromo"]
)

## H.3.8 Admission GCS score (reference 15) ----
s_gcs_data <- adult_survivors %>%
  select(sequela, gcs9, gcs9_14, Edad_10, male) %>%
  drop_na()

s_gcs_crude <- logistf(sequela ~ gcs9 + gcs9_14, data = s_gcs_data)
s_gcs_adj <- logistf(sequela ~ gcs9 + gcs9_14 + Edad_10 + male, data = s_gcs_data)

s_gcs <- data.frame(
  Variable = gcs_labels,
  N = nrow(s_gcs_data),
  Events = sum(s_gcs_data$sequela),
  OR_crude = exp(coef(s_gcs_crude)[gcs_terms]),
  LCL_crude = exp(s_gcs_crude$ci.lower[gcs_terms]),
  UCL_crude = exp(s_gcs_crude$ci.upper[gcs_terms]),
  p_crude = s_gcs_crude$prob[gcs_terms],
  OR_adjusted = exp(coef(s_gcs_adj)[gcs_terms]),
  LCL_adjusted = exp(s_gcs_adj$ci.lower[gcs_terms]),
  UCL_adjusted = exp(s_gcs_adj$ci.upper[gcs_terms]),
  p_adjusted = s_gcs_adj$prob[gcs_terms],
  row.names = NULL
)

OR_sequela <- bind_rows(
  s1, s2, s3, s4, s_gcs, s5, s6, s_prod
)

# H.4 Format and export odds ratios ----
OR_death_pub <- OR_death %>%
  mutate(
    `Crude OR (95% CI)` =
      sprintf("%.2f (%.2f–%.2f)",
              OR_crude, LCL_crude, UCL_crude),

    `Crude p` =
      ifelse(p_crude < 0.001,
             "<0.001",
             sprintf("%.3f", p_crude)),

    `Adjusted OR (95% CI)` =
      sprintf("%.2f (%.2f–%.2f)",
              OR_adjusted,
              LCL_adjusted,
              UCL_adjusted),

    `Adjusted p` =
      ifelse(p_adjusted < 0.001,
             "<0.001",
             sprintf("%.3f", p_adjusted))
  ) %>%
  select(
    Variable,
    N,
    Events,
    `Crude OR (95% CI)`,
    `Crude p`,
    `Adjusted OR (95% CI)`,
    `Adjusted p`
  )

OR_sequela_pub <- OR_sequela %>%
  mutate(
    `Crude OR (95% CI)` =
      sprintf("%.2f (%.2f–%.2f)",
              OR_crude, LCL_crude, UCL_crude),

    `Crude p` =
      ifelse(p_crude < 0.001,
             "<0.001",
             sprintf("%.3f", p_crude)),

    `Adjusted OR (95% CI)` =
      sprintf("%.2f (%.2f–%.2f)",
              OR_adjusted,
              LCL_adjusted,
              UCL_adjusted),

    `Adjusted p` =
      ifelse(p_adjusted < 0.001,
             "<0.001",
             sprintf("%.3f", p_adjusted))
  ) %>%
  select(
    Variable,
    N,
    Events,
    `Crude OR (95% CI)`,
    `Crude p`,
    `Adjusted OR (95% CI)`,
    `Adjusted p`
  )

wb_or <- createWorkbook()

addWorksheet(wb_or, "Mortality")
writeDataTable(
  wb_or,
  "Mortality",
  OR_death_pub,
  tableStyle = "TableStyleMedium2"
)

addWorksheet(wb_or, "Neurological_sequelae")
writeDataTable(
  wb_or,
  "Neurological_sequelae",
  OR_sequela_pub,
  tableStyle = "TableStyleMedium2"
)

addWorksheet(wb_or, "Mortality_numeric")
writeDataTable(
  wb_or,
  "Mortality_numeric",
  OR_death
)

addWorksheet(wb_or, "Sequelae_numeric")
writeDataTable(
  wb_or,
  "Sequelae_numeric",
  OR_sequela
)

setColWidths(
  wb_or,
  "Mortality",
  cols = 1:7,
  widths = "auto"
)

setColWidths(
  wb_or,
  "Neurological_sequelae",
  cols = 1:7,
  widths = "auto"
)

saveWorkbook(
  wb_or,
  file.path(
    output_dir,
    "19_admission_OR_adults.xlsx"
  ),
  overwrite = TRUE
)

# I. Firth logistic regression diagnostics ====================================

# I.1 Data availability and zero cells ----
continuous_terms <- c("Edad_10", "proteina10", "Dias_prodromo")
binary_terms <- c("gcs9", "gcs9_14", "male", "convulsiones", "glasgow_uti", "Imagen_patologica_aguda")
stopifnot(setequal(adult_models$record_id[adult_models$death %in% 0], adult_survivors$record_id))
Cells <- Prodrome <- data.frame()
for (outcome in c("death", "sequela")) {
  diagnostic_data <- if (outcome == "death") adult_models else adult_survivors
  stopifnot(!anyNA(diagnostic_data$record_id), !anyDuplicated(diagnostic_data$record_id))
  for (field in c(outcome, continuous_terms, binary_terms)) {
    values <- diagnostic_data[[field]]
    stopifnot(is.numeric(values), !any(is.infinite(values)))
    if (!field %in% continuous_terms) stopifnot(all(na.omit(values) %in% 0:1))
  }
  y_diag <- diagnostic_data[[outcome]]
  for (field in binary_terms) {
    x_diag <- diagnostic_data[[field]]
    if (field == "gcs9") x_diag[diagnostic_data$gcs9_14 %in% 1] <- 2
    if (field == "gcs9_14") x_diag[diagnostic_data$gcs9 %in% 1] <- 2
    cell_table <- table(factor(x_diag, levels=0:1), factor(y_diag, levels=0:1))
    Cells <- rbind(Cells, data.frame(
      Outcome=outcome, Variable=field,
      X0_Y0=cell_table[1,1], X0_Y1=cell_table[1,2],
      X1_Y0=cell_table[2,1], X1_Y1=cell_table[2,2],
      Missing_Y1=sum(is.na(x_diag) & y_diag %in% 1),
      Missing_Y0=sum(is.na(x_diag) & y_diag %in% 0),
      Zero_cell=any(cell_table == 0)
    ))
  }
  days <- diagnostic_data$Dias_prodromo
  within_range <- diagnostic_data$Prodromo_0_10
  Prodrome <- rbind(Prodrome, data.frame(
    Outcome=outcome, N=nrow(diagnostic_data), Original=sum(!is.na(days)),
    Within_0_10=sum(within_range,na.rm=TRUE), Negative=sum(days < 0,na.rm=TRUE),
    Above_10=sum(days > 10,na.rm=TRUE), Missing=sum(is.na(days))))
}

# I.2 Fitted models and complete cases from section H ----
model_sets <- list(
  m1 = list(d1, m1_crude, m1_adj),
  m2 = list(d2, m2_crude, m2_adj),
  m3 = list(d3, m3_crude, m3_adj),
  m4 = list(d4, m4_crude, m4_adj),
  m5 = list(d5, m5_crude, m5_adj),
  m6 = list(d6, m6_crude, m6_adj),
  m_prod = list(d_prod, m_prod_crude, m_prod_adj),
  m_gcs = list(m_gcs_data, m_gcs_crude, m_gcs_adj),
  s1 = list(s1_data, s1_crude, s1_adj),
  s2 = list(s2_data, s2_crude, s2_adj),
  s3 = list(s3_data, s3_crude, s3_adj),
  s4 = list(s4_data, s4_crude, s4_adj),
  s5 = list(s5_data, s5_crude, s5_adj),
  s6 = list(s6_data, s6_crude, s6_adj),
  s_prod = list(s_prod_data, s_prod_crude, s_prod_adj),
  s_gcs = list(s_gcs_data, s_gcs_crude, s_gcs_adj)
)

# I.3 Coefficients, convergence, collinearity, linearity, influence and sensitivity analyses ----
Coefficients <- Convergence <- VIF <- data.frame()
Linearity <- Influence <- Sensitivity <- data.frame()
Warnings <- data.frame(Model=character(), Warning=character())

for (model_key in names(model_sets)) {
  complete_data <- as.data.frame(model_sets[[model_key]][[1]])
  fits <- model_sets[[model_key]][2:3]
  names(fits) <- c("Crude","Adjusted")
  outcome <- names(complete_data)[1]
  exposures <- names(coef(fits[[1]]))[-1]
  predictors <- names(coef(fits[[2]]))[-1]
  formula_adj <- reformulate(predictors, outcome)
  model_label <- paste(outcome, exposures[1], "Adjusted", sep="_")

  for (check in names(fits)) {
    fit_diag <- fits[[check]]
    beta_diag <- coef(fit_diag)
    name_model <- paste(outcome, exposures[1], check, sep="_")
    f_diag <- reformulate(names(beta_diag)[-1], outcome)
    Coefficients <- rbind(Coefficients, data.frame(
      Model=name_model, Formula=paste(deparse(f_diag), collapse=" "),
      N=nrow(complete_data), Events=sum(complete_data[[outcome]]),
      Term=names(beta_diag), Beta=as.numeric(beta_diag), OR=exp(unname(beta_diag)),
      CI95_lower=exp(unname(fit_diag$ci.lower)), CI95_upper=exp(unname(fit_diag$ci.upper)),
      p=unname(fit_diag$prob), row.names=NULL))
    Convergence <- rbind(Convergence, data.frame(
      Model=name_model, Iterations=paste(fit_diag$iter, collapse=" | "),
      Criteria=paste(signif(as.numeric(fit_diag$conv),5), collapse=" | "),
      Tolerances=paste(unlist(fit_diag$control[c("lconv","gconv","xconv")]),collapse=" | "),
      Profile=paste(signif(as.numeric(fit_diag$pl.conv),5),collapse=" | "),
      Finite_limits=all(is.finite(c(fit_diag$ci.lower,fit_diag$ci.upper)))))
  }

  for (variable in predictors) {
    aux_diag <- lm(reformulate(setdiff(predictors,variable),variable), data=complete_data)
    VIF <- rbind(VIF, data.frame(Model=model_label, Term=variable,
                                VIF=1/(1-summary(aux_diag)$r.squared)))
  }

  # Only supplementary fits require refitting. Keep the same complete cases.
  checks <- intersect(predictors, continuous_terms)
  if ("Dias_prodromo" %in% exposures) checks <- c(checks, "Crude", "Adjusted")
  checks <- c(checks, paste0("Omit_", seq_len(nrow(complete_data))))
  omitted_betas <- matrix(NA_real_, nrow(complete_data), length(exposures))

  # For prodrome duration, also fit the crude and adjusted models using days 0–10.
  for (check in checks) {
    d_diag <- complete_data
    f_diag <- formula_adj
    omit <- startsWith(check,"Omit_")
    name_model <- paste(model_key,check,sep="_")
    if (omit) {
      index <- as.integer(sub("Omit_","",check))
      d_diag <- complete_data[-index,,drop=FALSE]
    } else if (check %in% names(fits)) {
      d_diag <- complete_data[between(complete_data$Dias_prodromo, 0, 10),,drop=FALSE]
      if (check == "Crude") f_diag <- reformulate(exposures,outcome)
    } else {
      if (length(unique(d_diag[[check]])) < 3) {
        Warnings <- rbind(Warnings,data.frame(Model=name_model,Warning="Cannot assess curvature"))
        next
      }
      d_diag$squared <- as.numeric(scale(d_diag[[check]]))^2
      f_diag <- reformulate(c(predictors,"squared"),outcome)
    }

    design_matrix <- model.matrix(f_diag,d_diag)
    if (length(unique(d_diag[[outcome]])) < 2 || qr(design_matrix)$rank < ncol(design_matrix)) {
      Warnings <- rbind(Warnings,data.frame(Model=name_model,Warning="No outcome variation or rank deficiency"))
      next
    }
    fit_diag <- tryCatch(logistf(f_diag, data=d_diag, pl=!omit), error=identity, warning=identity)
    if (inherits(fit_diag,"warning")) {
      Warnings <- rbind(Warnings,data.frame(Model=name_model,Warning=conditionMessage(fit_diag)))
      fit_diag <- tryCatch(suppressWarnings(logistf(f_diag, data=d_diag, pl=!omit)),error=identity)
    }
    if (inherits(fit_diag,"error")) {
      Warnings <- rbind(Warnings,data.frame(Model=name_model,Warning=conditionMessage(fit_diag)))
      next
    }

    if (omit) {
      omitted_betas[index,] <- coef(fit_diag)[exposures]
    } else if (check %in% names(fits)) {
      for (scenario in c("All values","0 to 10 days")) {
        full_sample <- scenario == "All values"
        fit <- if (full_sample) fits[[check]] else fit_diag
        sample_data <- if (full_sample) complete_data else d_diag
        Sensitivity <- rbind(Sensitivity,data.frame(
          Outcome=outcome, Scenario=scenario,
          Model=if (check=="Crude") "Crude" else "Adjusted for age and sex",
          N=nrow(sample_data), Events=sum(sample_data[[outcome]]),
          OR_per_day=exp(coef(fit)[["Dias_prodromo"]]),
          CI95_lower=exp(fit$ci.lower[["Dias_prodromo"]]),
          CI95_upper=exp(fit$ci.upper[["Dias_prodromo"]]), p=fit$prob[["Dias_prodromo"]]))
      }
    } else {
      Linearity <- rbind(Linearity,data.frame(Model=model_label, Term=check,
                                               p_quadratic=fit_diag$prob[["squared"]]))
    }
  }

  for (j in seq_along(exposures)) {
    estimable <- omitted_betas[is.finite(omitted_betas[,j]),j]
    Influence <- rbind(Influence,data.frame(
      Model=paste(outcome,exposures[j],"Adjusted",sep="_"),
      OR=exp(coef(fits[[2]])[[exposures[j]]]),
      OR_min=if (length(estimable)) exp(min(estimable)) else NA_real_,
      OR_max=if (length(estimable)) exp(max(estimable)) else NA_real_,
      Nonestimable_omissions=nrow(complete_data)-length(estimable)))
  }
}

# I.4 Export model diagnostics ----
model_diagnostics <- list(
  Cells=Cells, Coefficients=Coefficients, Convergence=Convergence,
  VIF=VIF, Linearity=Linearity, Influence=Influence,
  Prodrome=Prodrome, Sensitivity=Sensitivity, Warnings=Warnings
)
print(VIF)
print(Linearity)
print(Influence)
print(Sensitivity)
diagnostic_file <- file.path(output_dir,"WEE_Firth_diagnostics.xlsx")
openxlsx::write.xlsx(model_diagnostics, file=diagnostic_file, overwrite=TRUE)
