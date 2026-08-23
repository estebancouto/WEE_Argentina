# ============================================================================
# EEO (Encefalitis Equina Occidental) - MAIN ANALYSIS SCRIPT
# Complete workflow for SADI study analysis
# ============================================================================
# Author: Esteban M. Couto
# Date: 2026-08-21
# Purpose: Execute complete EEO analysis pipeline
# ============================================================================

cat("\n")
cat("╔════════════════════════════════════════════════════════════════════╗\n")
cat("║   EEO (Encefalitis Equina Occidental) - SADI Study Analysis       ║\n")
cat("║                   Complete Analysis Pipeline                       ║\n")
cat("╚════════════════════════════════════════════════════════════════════╝\n")
cat("\n")

# Record start time
start_time <- Sys.time()

# ============================================================================
# STEP 1: DATA PREPARATION
# ============================================================================

cat("Step 1: Loading and preparing data...\n")
cat("──────────────────────────────────────────\n")

source("SADI_EEO_analysis.R", encoding = "UTF-8")

cat("\n")

# ============================================================================
# STEP 2: DESCRIPTIVE STATISTICS AND TABLES
# ============================================================================

cat("Step 2: Generating descriptive tables...\n")
cat("──────────────────────────────────────────\n")

source("SADI_EEO_tables.R", encoding = "UTF-8")

cat("\n")

# ============================================================================
# STEP 3: VISUALIZATIONS
# ============================================================================

cat("Step 3: Creating visualizations...\n")
cat("──────────────────────────────────────────\n")

source("SADI_EEO_visualizations.R", encoding = "UTF-8")

cat("\n")

# ============================================================================
# STEP 4: STATISTICAL MODELING
# ============================================================================

cat("Step 4: Performing statistical modeling...\n")
cat("──────────────────────────────────────────\n")

source("SADI_EEO_models.R", encoding = "UTF-8")

cat("\n")

# ============================================================================
# EXECUTION SUMMARY
# ============================================================================

end_time <- Sys.time()
total_time <- difftime(end_time, start_time, units = "mins")

cat("╔════════════════════════════════════════════════════════════════════╗\n")
cat("║                    ANALYSIS COMPLETED SUCCESSFULLY                 ║\n")
cat("╚════════════════════════════════════════════════════════════════════╝\n")
cat("\n")

cat("Summary Statistics:\n")
cat("──────────────────────────────────────────\n")
cat("Total Patients Analyzed:        ", nrow(EEO_analisis), "\n")
cat("Total Severe Cases:             ", sum(EEO_obito$Grave == "Si", na.rm = TRUE), "\n")
cat("Total Deaths (All causes):      ", sum(EEO_obito$Obito_analisis == "Si", na.rm = TRUE), "\n")
cat("EEO-Attributable Deaths:        ", sum(EEO_obito$Obito_EEO == "Si", na.rm = TRUE), "\n")
cat("Cases with Neurological Sx:     ", nrow(EEO_analisis_neuro), "\n")
cat("Cases with Sequelae:            ", nrow(EEO_analisis_secuela), "\n")
cat("\n")

cat("Analysis Time:                  ", round(total_time, 2), "minutes\n")
cat("Execution completed at:         ", format(end_time, "%Y-%m-%d %H:%M:%S"), "\n")
cat("\n")

cat("Output Files Generated:\n")
cat("──────────────────────────────────────────\n")
cat("✓ Data preparation and cleaning completed\n")
cat("✓ Demographic and clinical tables generated\n")
cat("✓ Visualizations created (displayed in Plots pane)\n")
cat("✓ Logistic regression models fitted\n")
cat("✓ Correlation analysis completed\n")
cat("\n")

cat("Key Variables Available in Environment:\n")
cat("──────────────────────────────────────────\n")
cat("Data frames:\n")
cat("  - EEO_analisis (main analysis dataset)\n")
cat("  - EEO_obito (outcomes analysis)\n")
cat("  - EEO_diagnostico (diagnostic analysis)\n")
cat("  - EEO_LCR (CSF analysis)\n")
cat("  - df_model (binary-encoded data for modeling)\n")
cat("  - df_corr (correlation analysis data)\n")
cat("\n")

cat("Models:\n")
cat("  - model_obito_1, model_obito_2, model_obito_3 (overall mortality)\n")
cat("  - model_grave_1, model_grave_2, model_grave_3 (severity)\n")
cat("  - model_obito_grave_1, model_obito_grave_2, model_obito_grave_3 (severe mortality)\n")
cat("  - model_secuela_1, model_secuela_2, model_secuela_3 (sequelae)\n")
cat("\n")

cat("Matrix:\n")
cat("  - cor_matrix (correlation matrix)\n")
cat("\n")

cat("Next Steps:\n")
cat("──────────────────────────────────────────\n")
cat("1. Review plots in the Plots pane\n")
cat("2. Examine model summaries for statistical significance\n")
cat("3. Check table outputs in the console above\n")
cat("4. Export tables to Word/Excel as needed using flextable functions\n")
cat("\n")

cat("═══════════════════════════════════════════════════════════════════════\n")
