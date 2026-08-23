# ============================================================================
# EEO ANALYSIS - VISUALIZATIONS AND PLOTS
# This script creates visualizations for the EEO study
# ============================================================================
# Run after SADI_EEO_analysis.R

library(dplyr)
library(ggplot2)
library(gridExtra)
library(tidyr)

# Set theme for plots
theme_set(theme_minimal() + theme(
  plot.title = element_text(hjust = 0.5, face = "bold", size = 12),
  axis.title = element_text(size = 10),
  legend.position = "bottom"
))

# ============================================================================
# 1. DEMOGRAPHIC VISUALIZATIONS
# ============================================================================

cat("Creating demographic visualizations...\n")

# Age distribution
p_age <- ggplot(EEO_analisis, aes(x = as.numeric(as.character(Edad)))) +
  geom_histogram(bins = 15, fill = "steelblue", color = "black", alpha = 0.7) +
  labs(
    title = "Age Distribution",
    x = "Age (years)",
    y = "Frequency"
  ) +
  theme(axis.title = element_text(size = 9))

# Sex distribution
p_sex <- ggplot(EEO_analisis, aes(x = Sexo, fill = Sexo)) +
  geom_bar(color = "black", alpha = 0.7) +
  labs(
    title = "Sex Distribution",
    x = "Sex",
    y = "Count"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

# Rural residence
p_rural <- ggplot(EEO_analisis, aes(x = Rural, fill = Rural)) +
  geom_bar(color = "black", alpha = 0.7) +
  labs(
    title = "Rural Exposure",
    x = "Rural Residence",
    y = "Count"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

# Occupation (top categories)
ocupacion_counts <- EEO_analisis %>%
  count(Ocupacion, sort = TRUE) %>%
  head(8)

p_ocupacion <- ggplot(ocupacion_counts, aes(x = reorder(Ocupacion, n), y = n)) +
  geom_bar(stat = "identity", fill = "coral", color = "black", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Top Occupations",
    x = "Occupation",
    y = "Count"
  ) +
  theme(axis.title = element_text(size = 9))

# Comorbidities prevalence
comorbilidad_data <- EEO_analisis %>%
  select(all_of(Comorbilidades)) %>%
  pivot_longer(everything(), names_to = "Condition", values_to = "Status") %>%
  filter(Status == "Si") %>%
  group_by(Condition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(Percentage = Count / nrow(EEO_analisis) * 100) %>%
  arrange(desc(Count))

p_comorbilidad <- ggplot(comorbilidad_data, aes(x = reorder(Condition, Percentage), y = Percentage)) +
  geom_bar(stat = "identity", fill = "lightblue", color = "black", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Comorbidity Prevalence",
    x = "Condition",
    y = "Percentage (%)"
  ) +
  theme(axis.title = element_text(size = 9))

# Combine demographic plots
demographic_plot <- gridExtra::grid.arrange(p_age, p_sex, p_rural, p_ocupacion, p_comorbilidad,
  ncol = 2,
  top = "Demographic Characteristics"
)

print(demographic_plot)

# ============================================================================
# 2. CLINICAL PRESENTATION VISUALIZATIONS
# ============================================================================

cat("Creating clinical presentation visualizations...\n")

# Clinical symptoms at admission
clinica_data <- EEO_analisis %>%
  select(all_of(clinica_ingreso)) %>%
  pivot_longer(everything(), names_to = "Symptom", values_to = "Status") %>%
  filter(Status == "Si") %>%
  mutate(Symptom = str_remove(Symptom, "_ingreso")) %>%
  group_by(Symptom) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(Percentage = Count / nrow(EEO_analisis) * 100) %>%
  arrange(desc(Percentage))

p_clinica <- ggplot(clinica_data, aes(x = reorder(Symptom, Percentage), y = Percentage)) +
  geom_bar(stat = "identity", fill = "mediumpurple", color = "black", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Clinical Symptoms at Admission",
    x = "Symptom",
    y = "Prevalence (%)"
  ) +
  theme(axis.title = element_text(size = 9))

print(p_clinica)

# Timeline analysis
timeline_data <- EEO_analisis %>%
  select(
    "Dias_prodromo_2", "Dias_internacion_2", "Dias_alta_2", "Dias_UTI_2"
  ) %>%
  pivot_longer(everything(), names_to = "Timeline", values_to = "Days") %>%
  filter(!is.na(Days)) %>%
  mutate(Timeline = str_remove(Timeline, "_2"))

p_timeline <- ggplot(timeline_data, aes(x = Timeline, y = Days, fill = Timeline)) +
  geom_boxplot(color = "black", alpha = 0.7) +
  geom_jitter(width = 0.2, alpha = 0.3) +
  labs(
    title = "Timeline Analysis (Days)",
    x = "Period",
    y = "Days"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

print(p_timeline)

# ============================================================================
# 3. LABORATORY ABNORMALITIES VISUALIZATIONS
# ============================================================================

cat("Creating laboratory visualizations...\n")

# Laboratory abnormalities
lab_data <- data.frame(
  Abnormality = c("Leucocytosis", "Leukopenia", "Thrombocytopenia (Mild)", "Thrombocytopenia (Moderate)", "Elevated Transaminases"),
  Count = c(
    sum(EEO_analisis$leucocitosis == "Leucocitosis", na.rm = TRUE),
    sum(EEO_analisis$leucocitosis == "Leucopenia", na.rm = TRUE),
    sum(EEO_analisis$plaquetopenia == "Leve", na.rm = TRUE),
    sum(EEO_analisis$plaquetopenia == "Moderada", na.rm = TRUE),
    sum(EEO_analisis$transaminasas == "Si", na.rm = TRUE)
  )
)

lab_data <- lab_data %>%
  mutate(Percentage = Count / nrow(EEO_analisis) * 100)

p_lab <- ggplot(lab_data, aes(x = reorder(Abnormality, Percentage), y = Percentage, fill = Abnormality)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Laboratory Abnormalities at Admission",
    x = "Abnormality",
    y = "Prevalence (%)"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

print(p_lab)

# White blood cell count distribution
p_wbc <- ggplot(
  EEO_analisis %>%
    mutate(WBC = as.numeric(Globulos_Blancos_ingreso)) %>%
    filter(!is.na(WBC)),
  aes(x = WBC)
) +
  geom_histogram(bins = 20, fill = "lightcoral", color = "black", alpha = 0.7) +
  geom_vline(xintercept = 12000, linetype = "dashed", color = "red", size = 1) +
  geom_vline(xintercept = 4000, linetype = "dashed", color = "blue", size = 1) +
  labs(
    title = "White Blood Cell Count Distribution",
    x = "WBC (cells/μL)",
    y = "Frequency",
    subtitle = "Red line: Normal upper limit; Blue line: Normal lower limit"
  ) +
  theme(axis.title = element_text(size = 9))

print(p_wbc)

# ============================================================================
# 4. OUTCOME VISUALIZATIONS
# ============================================================================

cat("Creating outcome visualizations...\n")

# Evolution outcomes
evolution_data <- EEO_analisis %>%
  count(Evolucion) %>%
  mutate(Percentage = n / sum(n) * 100)

p_evolucion <- ggplot(evolution_data, aes(x = reorder(Evolucion, -n), y = n, fill = Evolucion)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.7) +
  geom_text(aes(label = paste0(n, "\n", round(Percentage, 1), "%")), vjust = -0.3) +
  labs(
    title = "Patient Evolution Outcomes",
    x = "Outcome",
    y = "Count"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

print(p_evolucion)

# Mortality by demographic characteristics
mortality_age <- EEO_obito %>%
  mutate(
    Edad_bin = if_else(Edad >= 60, "≥60 years", "<60 years"),
    Obito = if_else(Obito_analisis == "Si", "Death", "Survival")
  ) %>%
  count(Edad_bin, Obito) %>%
  group_by(Edad_bin) %>%
  mutate(Percentage = n / sum(n) * 100)

p_mortality_age <- ggplot(mortality_age, aes(x = Edad_bin, y = Percentage, fill = Obito)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.7) +
  geom_text(aes(label = paste0(n, "\n", round(Percentage, 1), "%")), position = position_stack(vjust = 0.5), size = 3) +
  labs(
    title = "Mortality by Age Group",
    x = "Age Group",
    y = "Percentage (%)",
    fill = "Outcome"
  ) +
  theme(axis.title = element_text(size = 9))

print(p_mortality_age)

# Severity distribution
severity_data <- EEO_obito %>%
  mutate(Grave_status = if_else(Grave == "Si", "Severe", "Non-severe")) %>%
  count(Grave_status) %>%
  mutate(Percentage = n / sum(n) * 100)

p_severity <- ggplot(severity_data, aes(x = Grave_status, y = n, fill = Grave_status)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.7) +
  geom_text(aes(label = paste0(n, "\n", round(Percentage, 1), "%")), vjust = -0.3) +
  labs(
    title = "Case Severity Distribution",
    x = "Severity",
    y = "Count"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

print(p_severity)

# Mortality in severe cases
mortality_severe <- EEO_IACS_Graves %>%
  mutate(Obito = if_else(Obito_analisis == "Si", "Death", "Survival")) %>%
  count(Obito) %>%
  mutate(Percentage = n / sum(n) * 100)

p_mortality_severe <- ggplot(mortality_severe, aes(x = Obito, y = n, fill = Obito)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.7) +
  geom_text(aes(label = paste0(n, "\n", round(Percentage, 1), "%")), vjust = -0.3) +
  labs(
    title = "Mortality in Severe Cases",
    x = "Outcome",
    y = "Count"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

print(p_mortality_severe)

# ============================================================================
# 5. NEUROLOGICAL INVOLVEMENT VISUALIZATION
# ============================================================================

cat("Creating neurological involvement visualizations...\n")

# Neurological involvement frequency
neuro_prevalence <- EEO_analisis %>%
  summarise(
    "Any Neuro" = sum(Neurologicos_ingreso == "Si", na.rm = TRUE),
    "Meningeal Signs" = sum(Meningeo_ingreso == "Si", na.rm = TRUE),
    "Cognitive" = sum(Cognitivo_ingreso == "Si", na.rm = TRUE),
    "Convulsions" = sum(Convulsiones_ingreso == "Si", na.rm = TRUE),
    "Extrapyramidal" = sum(Extrapiramidal_ingreso == "Si", na.rm = TRUE),
    "Aphasia" = sum(Afasia_ingreso == "Si", na.rm = TRUE)
  ) %>%
  pivot_longer(everything(), names_to = "Feature", values_to = "Count") %>%
  mutate(Percentage = Count / nrow(EEO_analisis) * 100)

p_neuro <- ggplot(neuro_prevalence, aes(x = reorder(Feature, Percentage), y = Percentage, fill = Feature)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Neurological Manifestations at Admission",
    x = "Feature",
    y = "Prevalence (%)"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

print(p_neuro)

# Glasgow score distribution by outcome
glasgow_by_outcome <- EEO_obito %>%
  filter(!is.na(Glasgow_ingreso)) %>%
  mutate(Outcome = if_else(Obito_analisis == "Si", "Death", "Survival"))

p_glasgow <- ggplot(glasgow_by_outcome, aes(x = Outcome, y = Glasgow_ingreso, fill = Outcome)) +
  geom_boxplot(color = "black", alpha = 0.7) +
  geom_jitter(width = 0.2, alpha = 0.3) +
  labs(
    title = "Glasgow Coma Scale Score at Admission by Outcome",
    x = "Outcome",
    y = "Glasgow Score",
    subtitle = "Lower score indicates greater severity"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

print(p_glasgow)

# ============================================================================
# 6. IMAGING AND DIAGNOSTIC FINDINGS
# ============================================================================

cat("Creating imaging and diagnostic visualizations...\n")

# Imaging modality use
imaging_data <- data.frame(
  Modality = c("MRI Performed", "CT Performed", "No Imaging"),
  Count = c(
    sum(EEO_diagnostico$Tecnica_imagen == "RM", na.rm = TRUE),
    sum(EEO_diagnostico$Tecnica_imagen == "TAC", na.rm = TRUE),
    nrow(EEO_diagnostico) - sum(!is.na(EEO_diagnostico$Tecnica_imagen))
  )
)

imaging_data <- imaging_data %>%
  mutate(Percentage = Count / nrow(EEO_diagnostico) * 100)

p_imaging <- ggplot(imaging_data, aes(x = reorder(Modality, Count), y = Count, fill = Modality)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Neuroimaging Modality Use",
    x = "Modality",
    y = "Count"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

print(p_imaging)

# Diagnostic technique use
diagnostic_data <- EEO_diagnostico %>%
  filter(!is.na(Tecnica_diagnostica)) %>%
  count(Tecnica_diagnostica) %>%
  mutate(Percentage = n / nrow(EEO_diagnostico) * 100)

p_diagnostic <- ggplot(diagnostic_data, aes(x = reorder(Tecnica_diagnostica, n), y = n, fill = Tecnica_diagnostica)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Diagnostic Confirmation Technique",
    x = "Technique",
    y = "Count"
  ) +
  guides(fill = "none") +
  theme(axis.title = element_text(size = 9))

print(p_diagnostic)

cat("\n=== Visualization creation completed ===\n")
