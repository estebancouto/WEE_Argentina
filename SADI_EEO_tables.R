# ============================================================================
# EEO ANALYSIS - DESCRIPTIVE TABLES AND SUMMARIES
# This script generates all descriptive tables for the EEO study
# ============================================================================
# Run after SADI_EEO_analysis.R

# ============================================================================
# 1. DEMOGRAPHIC SUMMARY TABLE
# ============================================================================

# Create Table One for demographics
Tabla_demograficas <- CreateTableOne(
  data = EEO_analisis,
  vars = Demograficas,
  factorVars = Demograficas_factor
)

Tabla_demograficas <- print(
  Tabla_demograficas,
  showAllLevels = TRUE,
  missing = TRUE,
  format = list(big.mark = ","),
  padColnames = TRUE,
  showSD = TRUE
)

cat("DEMOGRAPHIC SUMMARY TABLE\n")
print(Tabla_demograficas)

# ============================================================================
# 2. COMORBIDITIES TABLE
# ============================================================================

Tabla_comorbilidades <- CreateTableOne(
  data = EEO_analisis,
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

Tabla_comorbilidades <- print(
  Tabla_comorbilidades,
  showAllLevels = TRUE,
  missing = TRUE,
  format = list(big.mark = ","),
  padColnames = TRUE
)

cat("\nCOMORBIDITIES SUMMARY TABLE\n")
print(Tabla_comorbilidades)

# ============================================================================
# 3. TIMELINE (DAYS) ANALYSIS
# ============================================================================

Tabla_timeline <- arsenal::tableby(
  Evolucion ~ Dias_prodromo_2 + Dias_internacion_2 + Dias_alta_2,
  data = EEO_analisis,
  cat.stats = c("Nmiss", "countpct"),
  cat.simplify = FALSE,
  cat.droplevels = TRUE,
  test = TRUE
)

cat("\nTIMELINE ANALYSIS\n")
print(summary(Tabla_timeline, digits = 2))

# ICU days analysis (subset of patients in ICU)
Tabla_UTI <- arsenal::tableby(
  ~ UTI_dias + Dias_UTI_2,
  data = EEO_analisis %>% filter(UTI_total == "Si"),
  cat.stats = c("Nmiss", "countpct"),
  cat.simplify = FALSE,
  cat.droplevels = TRUE,
  test = TRUE
)

cat("\nICU DAYS ANALYSIS (Patients in ICU only)\n")
print(summary(Tabla_UTI, digits = 2))

# ============================================================================
# 4. CLINICAL PRESENTATION AT ADMISSION
# ============================================================================

Tabla_clinica_ingreso <- CreateTableOne(
  data = EEO_analisis_clinica,
  vars = clinica_ingreso,
  factorVars = clinica_ingreso
)

Tabla_clinica_ingreso <- print(
  Tabla_clinica_ingreso,
  showAllLevels = TRUE,
  missing = TRUE,
  format = list(big.mark = ","),
  padColnames = TRUE
)

cat("\nCLINICAL PRESENTATION AT ADMISSION\n")
print(Tabla_clinica_ingreso)

# ============================================================================
# 5. NEUROLOGICAL SYMPTOMS (PATIENTS WITH NEUROLOGICAL INVOLVEMENT)
# ============================================================================

tabla_neuro_ingreso <- Sint_Neuro_ingreso %>%
  setNames(., .) %>%
  lapply(function(var) {
    x <- EEO_analisis_neuro[[var]]
    n <- sum(!is.na(x))
    nmiss <- sum(is.na(x))
    p_si <- round(mean(x == "Si", na.rm = TRUE) * 100, 1)
    data.frame(
      Variable = var,
      "Frequency (%)" = p_si,
      N_missing = nmiss,
      check.names = FALSE
    )
  }) %>%
  bind_rows() %>%
  arrange(desc(`Frequency (%)`)) %>%
  filter(`Frequency (%)` != 0)

cat("\nNEUROLOGICAL SYMPTOMS (N = ", nrow(EEO_analisis_neuro), ")\n")
print(tabla_neuro_ingreso)

# ============================================================================
# 6. DIAGNOSTIC METHODS
# ============================================================================

Tabla_Diagnostico <- CreateTableOne(
  data = EEO_diagnostico,
  vars = c("Tecnica_diagnostica", "Tecnica_imagen")
)

Tabla_Diagnostico <- print(
  Tabla_Diagnostico,
  showAllLevels = TRUE,
  missing = TRUE,
  format = list(big.mark = ","),
  padColnames = TRUE
)

cat("\nDIAGNOSTIC METHODS\n")
print(Tabla_Diagnostico)

# ============================================================================
# 7. LABORATORY ABNORMALITIES
# ============================================================================

Tabla_laboratorio <- arsenal::tableby(
  ~ leucocitosis + leucocitosis_2 + plaquetopenia + Globulos_Blancos_ingreso +
    Plaquetas_ingreso + GOT_ingreso + GPT_ingreso + LDH_ingreso +
    Coagulograma_ingreso + transaminasas,
  data = EEO_analisis,
  cat.stats = c("Nmiss", "countpct"),
  numeric.stats = c("Nmiss", "meansd", "median", "range"),
  cat.simplify = FALSE,
  cat.droplevels = TRUE,
  test = FALSE
)

cat("\nLABORATORY ABNORMALITIES\n")
print(summary(Tabla_laboratorio, digits = 2))

# ============================================================================
# 8. CEREBROSPINAL FLUID (CSF) ANALYSIS
# ============================================================================

Tabla_LCR <- arsenal::tableby(
  ~ Proteinorraquia_mg.dl + Celularidad.ml + predominio_linfo +
    Relacion_Gluco_ingreso + LCR_patologico_ingreso + Proteinorraquia +
    Celularidad,
  data = EEO_LCR,
  cat.stats = c("Nmiss", "countpct"),
  numeric.stats = c("Nmiss", "meansd", "median", "range"),
  cat.simplify = FALSE,
  cat.droplevels = TRUE,
  test = FALSE
)

cat("\nCSF ANALYSIS (Proteinuria < 300 mg/dL)\n")
print(summary(Tabla_LCR, digits = 2))

# ============================================================================
# 9. SEVERITY MARKERS
# ============================================================================

Tabla_gravedad <- arsenal::tableby(
  ~ Evolucion + Ins_renal + Clearence + Dialisis + ARM + UTI,
  data = EEO_analisis,
  cat.stats = c("Nmiss", "countpct"),
  cat.simplify = FALSE,
  cat.droplevels = TRUE,
  test = TRUE
)

cat("\nSEVERITY MARKERS\n")
print(summary(Tabla_gravedad, digits = 2))

# ============================================================================
# 10. SEQUELAE SUMMARY
# ============================================================================

Tabla_secuelas <- CreateTableOne(
  data = EEO_analisis_secuela,
  vars = Sint_Neuro_post_alta
)

Tabla_secuelas <- print(
  Tabla_secuelas,
  showAllLevels = TRUE,
  missing = TRUE,
  format = list(big.mark = ","),
  padColnames = TRUE,
  showSD = TRUE
)

cat("\nNEUROLOGICAL SEQUELAE\n")
print(Tabla_secuelas)

# ============================================================================
# 11. MORTALITY COMPARISON TABLE
# ============================================================================

# Overall mortality
Tabla_obito <- arsenal::tableby(
  Obito_analisis ~ Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total + TAC_patologica +
    TAC_aguda_2 + RM_patología_aguda_2 + Imagen_patologica_aguda +
    Imagen_realizada + IACS + leucocitosis_2 + plaquetopenia_2 +
    transaminasas + Proteinorraquia_2 + Celularidad.ml,
  data = EEO_obito,
  cat.test = "fe",
  cat.stats = c("Nmiss", "countpct"),
  numeric.test = "anova",
  numeric.stats = c("Nmiss", "meansd", "range", "median"),
  cat.simplify = FALSE,
  cat.droplevels = FALSE,
  test = TRUE,
  chisq.correct = TRUE
)

cat("\nMORTALITY COMPARISON (All patients)\n")
print(summary(Tabla_obito, digits = 2))

# Comorbidities by mortality
Tabla_comorbilidades_obito <- CreateTableOne(
  data = EEO_obito,
  vars = Comorbilidades,
  strata = "Obito_analisis"
)

Tabla_comorbilidades_obito <- print(
  Tabla_comorbilidades_obito,
  showAllLevels = TRUE,
  missing = TRUE,
  format = list(big.mark = ","),
  padColnames = TRUE
)

cat("\nCOMORBIDITIES BY MORTALITY\n")
print(Tabla_comorbilidades_obito)

# ============================================================================
# 12. EEO-ATTRIBUTABLE MORTALITY
# ============================================================================

Tabla_obito_atribuible <- arsenal::tableby(
  Obito_EEO ~ Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Dias_internacion + Sexo + Comorbilidad + Comorbilidad_No_HTA +
    Neurologicos_ingreso + Meningeo_ingreso + Cognitivo_ingreso +
    Convulsiones_ingreso + Extrapiramidal_ingreso + Afasia_ingreso +
    Glasgow_ingreso + Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total +
    TAC_patologica + TAC_aguda_2 + RM_patología_aguda_2 +
    Imagen_patologica_aguda + Imagen_realizada,
  data = EEO_obito,
  cat.test = "fe",
  cat.stats = c("Nmiss", "countpct"),
  numeric.test = "anova",
  numeric.stats = c("Nmiss", "meansd", "range", "median"),
  cat.simplify = FALSE,
  cat.droplevels = FALSE,
  test = TRUE,
  chisq.correct = TRUE
)

cat("\nEEO-ATTRIBUTABLE MORTALITY\n")
print(summary(Tabla_obito_atribuible, digits = 2))

# ============================================================================
# 13. SEVERE CASES ANALYSIS
# ============================================================================

Tabla_graves <- arsenal::tableby(
  Grave ~ UTI_total + Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total + TAC_patologica +
    TAC_aguda_2 + RM_patología_aguda_2 + Imagen_patologica_aguda + IACS,
  data = EEO_obito,
  cat.test = "fe",
  cat.stats = c("Nmiss", "countpct"),
  numeric.test = "anova",
  numeric.stats = c("Nmiss", "meansd", "range"),
  cat.simplify = FALSE,
  cat.droplevels = FALSE,
  test = TRUE,
  chisq.correct = TRUE
)

cat("\nSEVERE CASES ANALYSIS (ARM and/or Glasgow < 9)\n")
print(summary(Tabla_graves, digits = 2))

# ============================================================================
# 14. HOSPITAL-ACQUIRED INFECTIONS (IACS) IN SEVERE CASES
# ============================================================================

Tabla_IACS <- arsenal::tableby(
  Obito_analisis ~ UTI_dias + Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total + TAC_patologica +
    TAC_aguda_2 + RM_patología_aguda_2 + Imagen_patologica_aguda + IACS,
  data = EEO_IACS_Graves,
  cat.test = "fe",
  cat.stats = c("Nmiss", "countpct"),
  numeric.test = "anova",
  numeric.stats = c("Nmiss", "meansd", "range"),
  cat.simplify = FALSE,
  cat.droplevels = FALSE,
  test = TRUE,
  chisq.correct = TRUE
)

cat("\nHOSPITAL-ACQUIRED INFECTIONS IN SEVERE CASES\n")
print(summary(Tabla_IACS, digits = 2))

# ============================================================================
# 15. EEO-ATTRIBUTABLE MORTALITY IN SEVERE CASES
# ============================================================================

Tabla_obito_graves <- arsenal::tableby(
  Obito_EEO ~ UTI_dias + Edad + Globulos_Blancos_ingreso + Dias_prodromo +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + ARM_total + TAC_patologica +
    TAC_aguda_2 + RM_patología_aguda_2 + Imagen_patologica_aguda + IACS,
  data = EEO_IACS_Graves,
  cat.test = "fe",
  cat.stats = c("Nmiss", "countpct"),
  numeric.test = "anova",
  numeric.stats = c("Nmiss", "meansd", "range"),
  cat.simplify = FALSE,
  cat.droplevels = FALSE,
  test = TRUE,
  chisq.correct = TRUE
)

cat("\nEEO-ATTRIBUTABLE MORTALITY IN SEVERE CASES\n")
print(summary(Tabla_obito_graves, digits = 2))

# ============================================================================
# 16. SEQUELAE COMPARISON
# ============================================================================

Tabla_evolucion_no_obito <- arsenal::tableby(
  Evolucion ~ Edad + Globulos_Blancos_ingreso + Dias_prodromo + Grave +
    Sexo + Comorbilidad + Comorbilidad_No_HTA + Neurologicos_ingreso +
    Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15 + TAC_patologica + TAC_aguda_2 +
    RM_patología_aguda_2 + Imagen_patologica_aguda,
  data = EEO_secuela,
  cat.test = "fe",
  cat.stats = c("Nmiss", "countpct"),
  numeric.test = "anova",
  numeric.stats = c("Nmiss", "meansd", "range"),
  cat.simplify = FALSE,
  cat.droplevels = FALSE,
  test = TRUE,
  chisq.correct = TRUE
)

cat("\nSEQUELAE COMPARISON (Non-fatal cases)\n")
print(summary(Tabla_evolucion_no_obito, digits = 2))

cat("\n=== All descriptive tables completed ===\n")
