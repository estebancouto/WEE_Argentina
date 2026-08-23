# ============================================================================
# EEO ANALYSIS - CORRELATION AND LOGISTIC REGRESSION MODELS
# This script performs correlation analysis and GLM modeling for outcomes
# ============================================================================
# Run after SADI_EEO_analysis.R

library(dplyr)
library(gtsummary)
library(corrplot)

# ============================================================================
# 1. HELPER FUNCTION: CONVERT VARIABLES FOR MODELING
# ============================================================================

# Function to convert categorical (Si/No, Masculino/Femenino) to numeric (1/0)
convert_to_binary <- function(x) {
  x_char <- as.character(x)
  ifelse(
    x_char %in% c("Si", "SI", "Masculino", "M", "m"),
    1,
    ifelse(
      x_char %in% c("No", "NO", "Femenino", "F", "f"),
      0,
      NA
    )
  )
}

# ============================================================================
# 2. PREPARE DATA FOR MODELING
# ============================================================================

# Create binary-coded dataset for logistic regression
df_model <- EEO_obito %>%
  mutate(
    across(
      where(is.character),
      convert_to_binary
    ),
    across(
      where(is.factor),
      ~ convert_to_binary(as.character(.))
    ),
    # Create age categories
    mayores_de_60 = if_else(Edad >= 60, 1, 0),
    # Create outcome variables (ensure binary)
    Obito_bin = as.numeric(Obito_analisis == "Si"),
    Grave_bin = as.numeric(Grave == "Si"),
    # CSF variables already numeric
    Celularidad.ml = as.numeric(Celularidad.ml),
    Proteinorraquia_mg.dl = as.numeric(Proteinorraquia_mg.dl)
  )

# Create subset for severe cases
df_model_graves <- df_model %>%
  filter(Grave_bin == 1) %>%
  mutate(
    Obito_EEO_bin = as.numeric(Obito_EEO == "Si")
  )

# Create subset for non-fatal cases
df_model_secuela <- df_model %>%
  filter(Obito_bin == 0) %>%
  mutate(
    Secuela = if_else(
      Evolucion == "Secuelas neurológicas", 1, 0
    )
  )

cat("Data preparation for modeling completed.\n")
cat("Sample sizes:\n")
cat("- Overall:", nrow(df_model), "\n")
cat("- Severe cases:", nrow(df_model_graves), "\n")
cat("- Non-fatal cases:", nrow(df_model_secuela), "\n")

# ============================================================================
# 3. CORRELATION ANALYSIS
# ============================================================================

# Define variables for correlation analysis
vars_correlation <- c(
  "Edad", "Globulos_Blancos_ingreso", "Dias_prodromo", "Sexo",
  "Comorbilidad", "Neurologicos_ingreso", "Meningeo_ingreso",
  "Cognitivo_ingreso", "Convulsiones_ingreso", "Extrapiramidal_ingreso",
  "Glasgow_ingreso", "Afasia_ingreso", "Glasgow_menor_a_15", "ARM_total",
  "Imagen_patologica_aguda", "Obito_analisis"
)

# Define continuous and dichotomous variables
continuous_vars <- c(
  "Edad", "Globulos_Blancos_ingreso", "Dias_prodromo", "Glasgow_ingreso"
)
dichotomic_vars <- setdiff(vars_correlation, continuous_vars)

# Prepare correlation dataframe
df_corr <- EEO_obito %>%
  select(all_of(vars_correlation)) %>%
  mutate(
    across(all_of(continuous_vars), ~ as.numeric(as.character(.))),
    across(all_of(dichotomic_vars), convert_to_binary)
  )

# Compute correlation matrix (pairwise complete observations)
cor_matrix <- cor(df_corr, use = "pairwise.complete.obs", method = "pearson")

# Visualize correlation matrix
cat("\nGenerating correlation plot...\n")
corrplot(
  cor_matrix,
  method = "color",
  addCoef.col = "black",
  tl.cex = 0.8,
  number.cex = 0.7,
  tl.srt = 45,
  title = "Correlation Matrix - EEO Outcomes",
  mar = c(0, 0, 2, 0)
)

# ============================================================================
# 4. LOGISTIC REGRESSION MODELS - OVERALL MORTALITY
# ============================================================================

cat("\n=== LOGISTIC REGRESSION MODELS: OVERALL MORTALITY ===\n")

# Model 1: Demographics and comorbidities
model_obito_1 <- glm(
  Obito_bin ~ mayores_de_60 + Sexo + Comorbilidad + Diabetes,
  data = df_model,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 1: Demographics and Comorbidities\n")
print(
  tbl_regression(
    model_obito_1,
    exponentiate = TRUE,
    label = list(
      mayores_de_60 ~ "Age >= 60 years",
      Sexo ~ "Female",
      Comorbilidad ~ "Comorbidities",
      Diabetes ~ "Diabetes"
    )
  )
)

# Model 2: Neurological and clinical symptoms
model_obito_2 <- glm(
  Obito_bin ~ Neurologicos_ingreso + Meningeo_ingreso + Cognitivo_ingreso +
    Convulsiones_ingreso + Extrapiramidal_ingreso + Afasia_ingreso +
    Glasgow_menor_a_9 + Glasgow_menor_a_15,
  data = df_model,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 2: Neurological and Clinical Symptoms\n")
print(
  tbl_regression(
    model_obito_2,
    exponentiate = TRUE
  )
)

# Model 3: Complementary studies
model_obito_3 <- glm(
  Obito_bin ~ Imagen_patologica_aguda + leucocitosis_2 + plaquetopenia_2 +
    Celularidad.ml + Proteinorraquia_mg.dl,
  data = df_model,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 3: Complementary Studies (Imaging, Lab)\n")
print(
  tbl_regression(
    model_obito_3,
    exponentiate = TRUE
  )
)

# ============================================================================
# 5. LOGISTIC REGRESSION MODELS - SEVERITY
# ============================================================================

cat("\n=== LOGISTIC REGRESSION MODELS: SEVERITY (ARM and/or Glasgow <9) ===\n")

# Model 1: Demographics and comorbidities
model_grave_1 <- glm(
  Grave_bin ~ mayores_de_60 + Sexo + Comorbilidad + Diabetes,
  data = df_model,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 1: Demographics and Comorbidities\n")
print(
  tbl_regression(
    model_grave_1,
    exponentiate = TRUE
  )
)

# Model 2: Neurological and clinical symptoms
model_grave_2 <- glm(
  Grave_bin ~ Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_menor_a_15,
  data = df_model,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 2: Neurological and Clinical Symptoms\n")
print(
  tbl_regression(
    model_grave_2,
    exponentiate = TRUE
  )
)

# Model 3: Complementary studies
model_grave_3 <- glm(
  Grave_bin ~ Imagen_patologica_aguda + leucocitosis_2 + plaquetopenia_2 +
    Celularidad.ml + Proteinorraquia_mg.dl,
  data = df_model,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 3: Complementary Studies (Imaging, Lab)\n")
print(
  tbl_regression(
    model_grave_3,
    exponentiate = TRUE
  )
)

# ============================================================================
# 6. LOGISTIC REGRESSION MODELS - EEO-ATTRIBUTABLE MORTALITY IN SEVERE CASES
# ============================================================================

cat("\n=== LOGISTIC REGRESSION MODELS: EEO-ATTRIBUTABLE MORTALITY (SEVERE CASES) ===\n")

# Model 1: Demographics and comorbidities
model_obito_grave_1 <- glm(
  Obito_EEO_bin ~ mayores_de_60 + Sexo + Comorbilidad + Diabetes,
  data = df_model_graves,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 1: Demographics and Comorbidities (Severe cases)\n")
print(
  tbl_regression(
    model_obito_grave_1,
    exponentiate = TRUE
  )
)

# Model 2: Neurological and clinical symptoms
model_obito_grave_2 <- glm(
  Obito_EEO_bin ~ Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_menor_a_15,
  data = df_model_graves,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 2: Neurological and Clinical Symptoms (Severe cases)\n")
print(
  tbl_regression(
    model_obito_grave_2,
    exponentiate = TRUE
  )
)

# Model 3: Complementary studies
model_obito_grave_3 <- glm(
  Obito_EEO_bin ~ Imagen_patologica_aguda + leucocitosis_2 + plaquetopenia_2 +
    Celularidad.ml + Proteinorraquia_mg.dl,
  data = df_model_graves,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 3: Complementary Studies - Severe Cases\n")
print(
  tbl_regression(
    model_obito_grave_3,
    exponentiate = TRUE
  )
)

# ============================================================================
# 7. LOGISTIC REGRESSION MODELS - SEQUELAE (SURVIVORS)
# ============================================================================

cat("\n=== LOGISTIC REGRESSION MODELS: SEQUELAE (NON-FATAL CASES) ===\n")

# Model 1: Demographics and comorbidities
model_secuela_1 <- glm(
  Secuela ~ mayores_de_60 + Sexo + Comorbilidad + Diabetes,
  data = df_model_secuela,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 1: Demographics and Comorbidities\n")
print(
  tbl_regression(
    model_secuela_1,
    exponentiate = TRUE
  )
)

# Model 2: Neurological and clinical symptoms
model_secuela_2 <- glm(
  Secuela ~ Meningeo_ingreso + Cognitivo_ingreso + Convulsiones_ingreso +
    Extrapiramidal_ingreso + Afasia_ingreso + Glasgow_menor_a_9 +
    Glasgow_menor_a_15,
  data = df_model_secuela,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 2: Neurological and Clinical Symptoms\n")
print(
  tbl_regression(
    model_secuela_2,
    exponentiate = TRUE
  )
)

# Model 3: Complementary studies
model_secuela_3 <- glm(
  Secuela ~ Imagen_patologica_aguda + leucocitosis_2 + plaquetopenia_2 +
    Celularidad.ml + Proteinorraquia_mg.dl,
  data = df_model_secuela,
  family = binomial(link = "logit"),
  na.action = na.exclude
)

cat("\nModel 3: Complementary Studies\n")
print(
  tbl_regression(
    model_secuela_3,
    exponentiate = TRUE
  )
)

# ============================================================================
# 8. MODEL DIAGNOSTICS
# ============================================================================

cat("\n=== MODEL DIAGNOSTICS ===\n")

# Overall mortality model diagnostics
cat("\nModel Diagnostics - Overall Mortality (Model 2):\n")
cat("AIC:", AIC(model_obito_2), "\n")
cat("BIC:", BIC(model_obito_2), "\n")
cat("McFadden R-squared:", 1 - (logLik(model_obito_2) / logLik(glm(
  Obito_bin ~ 1, data = df_model, family = binomial
))), "\n\n")

# Severity model diagnostics
cat("Model Diagnostics - Severity (Model 2):\n")
cat("AIC:", AIC(model_grave_2), "\n")
cat("BIC:", BIC(model_grave_2), "\n")
cat("McFadden R-squared:", 1 - (logLik(model_grave_2) / logLik(glm(
  Grave_bin ~ 1, data = df_model, family = binomial
))), "\n\n")

# Sequelae model diagnostics
cat("Model Diagnostics - Sequelae (Model 2):\n")
cat("AIC:", AIC(model_secuela_2), "\n")
cat("BIC:", BIC(model_secuela_2), "\n")
cat("McFadden R-squared:", 1 - (logLik(model_secuela_2) / logLik(glm(
  Secuela ~ 1, data = df_model_secuela, family = binomial
))), "\n")

cat("\n=== Modeling analysis completed ===\n")
