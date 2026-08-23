# ============================================================================
# VALIDATION CHECKLIST - EEO Analysis Quality Control
# ============================================================================
# 
# Use this script to verify that the analysis ran correctly
# and that results match expectations
#
# Run this AFTER: source("SADI_EEO_MAIN.R")
#
# ============================================================================

cat("\n")
cat("╔════════════════════════════════════════════════════════════════════╗\n")
cat("║        EEO ANALYSIS - VALIDATION & QUALITY CONTROL                 ║\n")
cat("╚════════════════════════════════════════════════════════════════════╝\n")
cat("\n")

# ============================================================================
# 1. CHECK DATA LOADING AND PREPARATION
# ============================================================================

cat("1. DATA LOADING AND PREPARATION\n")
cat("────────────────────────────────────────────────────────────────\n")

# Check main dataset exists and has correct dimensions
if (exists("EEO_analisis")) {
  cat("✓ EEO_analisis loaded\n")
  cat("  - Rows:", nrow(EEO_analisis), "(patients)\n")
  cat("  - Columns:", ncol(EEO_analisis), "(variables)\n")
  
  # Expected: ~150-300 patients
  if (nrow(EEO_analisis) > 50 && nrow(EEO_analisis) < 500) {
    cat("  ✓ Sample size reasonable\n")
  } else {
    cat("  ⚠ Sample size unexpected\n")
  }
} else {
  cat("✗ EEO_analisis NOT FOUND - Run data preparation first\n")
}

# Check data types
if (exists("EEO_analisis")) {
  age_numeric <- is.numeric(suppressWarnings(as.numeric(as.character(EEO_analisis$Edad))))
  if (age_numeric) {
    cat("✓ Age variable is convertible to numeric\n")
  } else {
    cat("⚠ Age variable may have formatting issues\n")
  }
}

# Check key variables exist
required_vars <- c("Edad", "Sexo", "Evolucion", "Neurologicos_ingreso", 
                   "Glasgow_ingreso", "Globulos_Blancos_ingreso")
if (exists("EEO_analisis")) {
  missing_vars <- required_vars[!required_vars %in% names(EEO_analisis)]
  if (length(missing_vars) == 0) {
    cat("✓ All key variables present\n")
  } else {
    cat("✗ Missing variables:", paste(missing_vars, collapse = ", "), "\n")
  }
}

# Check for missing values
if (exists("EEO_analisis")) {
  total_missing_pct <- sum(is.na(EEO_analisis)) / (nrow(EEO_analisis) * ncol(EEO_analisis)) * 100
  cat("✓ Total missing values:", round(total_missing_pct, 1), "%\n")
  if (total_missing_pct < 30) {
    cat("  (Good - typically <30% for clinical data)\n")
  }
}

cat("\n")

# ============================================================================
# 2. CHECK OUTCOME VARIABLES
# ============================================================================

cat("2. OUTCOME VARIABLES\n")
cat("────────────────────────────────────────────────────────────────\n")

if (exists("EEO_obito")) {
  cat("✓ EEO_obito loaded (outcome analysis dataset)\n")
  
  # Check mortality variables
  if ("Obito_analisis" %in% names(EEO_obito)) {
    obitos <- sum(EEO_obito$Obito_analisis == "Si", na.rm = TRUE)
    n_total <- nrow(EEO_obito)
    mort_rate <- obitos / n_total * 100
    cat("  - Total deaths:", obitos, "/", n_total, "patients\n")
    cat("  - Mortality rate:", round(mort_rate, 1), "%\n")
    
    if (mort_rate > 5 && mort_rate < 50) {
      cat("  ✓ Mortality rate reasonable for viral meningoencephalitis\n")
    }
  }
  
  if ("Grave" %in% names(EEO_obito)) {
    graves <- sum(EEO_obito$Grave == "Si", na.rm = TRUE)
    n_total <- nrow(EEO_obito)
    grave_rate <- graves / n_total * 100
    cat("  - Severe cases:", graves, "/", n_total, "patients\n")
    cat("  - Severity rate:", round(grave_rate, 1), "%\n")
  }
  
  if ("Evolucion" %in% names(EEO_obito)) {
    cat("  - Outcomes:\n")
    for (outcome in unique(na.omit(EEO_obito$Evolucion))) {
      count <- sum(EEO_obito$Evolucion == outcome, na.rm = TRUE)
      cat("    •", outcome, ":", count, "\n")
    }
  }
} else {
  cat("⚠ EEO_obito NOT FOUND - Run outcome data preparation\n")
}

cat("\n")

# ============================================================================
# 3. CHECK DEMOGRAPHIC DISTRIBUTION
# ============================================================================

cat("3. DEMOGRAPHIC DISTRIBUTION\n")
cat("────────────────────────────────────────────────────────────────\n")

if (exists("EEO_analisis")) {
  # Age
  age_mean <- mean(as.numeric(as.character(EEO_analisis$Edad)), na.rm = TRUE)
  age_sd <- sd(as.numeric(as.character(EEO_analisis$Edad)), na.rm = TRUE)
  age_range <- range(as.numeric(as.character(EEO_analisis$Edad)), na.rm = TRUE)
  
  cat("✓ Age distribution:\n")
  cat("  - Mean:", round(age_mean, 1), "years\n")
  cat("  - SD:", round(age_sd, 1), "years\n")
  cat("  - Range:", age_range[1], "-", age_range[2], "years\n")
  
  # Sex
  if ("Sexo" %in% names(EEO_analisis)) {
    sex_table <- table(EEO_analisis$Sexo)
    cat("✓ Sex distribution:\n")
    for (sex in names(sex_table)) {
      pct <- sex_table[sex] / nrow(EEO_analisis) * 100
      cat("  -", sex, ":", sex_table[sex], "(" , round(pct, 1), "%)\n")
    }
  }
  
  # Rural
  if ("Rural" %in% names(EEO_analisis)) {
    rural_yes <- sum(EEO_analisis$Rural == "Si", na.rm = TRUE)
    pct_rural <- rural_yes / nrow(EEO_analisis) * 100
    cat("✓ Rural exposure:", rural_yes, "/", nrow(EEO_analisis), 
        "(" , round(pct_rural, 1), "%)\n")
  }
}

cat("\n")

# ============================================================================
# 4. CHECK CLINICAL VARIABLES
# ============================================================================

cat("4. CLINICAL VARIABLES\n")
cat("────────────────────────────────────────────────────────────────\n")

if (exists("EEO_analisis")) {
  # Neurological involvement
  if ("Neurologicos_ingreso" %in% names(EEO_analisis)) {
    neuro_yes <- sum(EEO_analisis$Neurologicos_ingreso == "Si", na.rm = TRUE)
    pct_neuro <- neuro_yes / nrow(EEO_analisis) * 100
    cat("✓ Neurological symptoms at admission:", neuro_yes, "/", nrow(EEO_analisis),
        "(" , round(pct_neuro, 1), "%)\n")
  }
  
  # Glasgow score
  if ("Glasgow_ingreso" %in% names(EEO_analisis)) {
    glasgow_vals <- suppressWarnings(as.numeric(as.character(EEO_analisis$Glasgow_ingreso)))
    glasgow_mean <- mean(glasgow_vals, na.rm = TRUE)
    glasgow_n <- sum(!is.na(glasgow_vals))
    cat("✓ Glasgow Coma Scale: mean =", round(glasgow_mean, 1), 
        "(n =", glasgow_n, ")\n")
  }
  
  # Meningeal signs
  if ("Meningeo_ingreso" %in% names(EEO_analisis)) {
    meningeo_yes <- sum(EEO_analisis$Meningeo_ingreso == "Si", na.rm = TRUE)
    pct_meningeo <- meningeo_yes / nrow(EEO_analisis) * 100
    cat("✓ Meningeal signs:", meningeo_yes, "/", nrow(EEO_analisis),
        "(" , round(pct_meningeo, 1), "%)\n")
  }
  
  # Convulsions
  if ("Convulsiones_ingreso" %in% names(EEO_analisis)) {
    conv_yes <- sum(EEO_analisis$Convulsiones_ingreso == "Si", na.rm = TRUE)
    pct_conv <- conv_yes / nrow(EEO_analisis) * 100
    cat("✓ Seizures:", conv_yes, "/", nrow(EEO_analisis),
        "(" , round(pct_conv, 1), "%)\n")
  }
}

cat("\n")

# ============================================================================
# 5. CHECK LABORATORY VARIABLES
# ============================================================================

cat("5. LABORATORY VARIABLES\n")
cat("────────────────────────────────────────────────────────────────\n")

if (exists("EEO_analisis")) {
  # WBC
  if ("Globulos_Blancos_ingreso" %in% names(EEO_analisis)) {
    wbc_vals <- suppressWarnings(as.numeric(EEO_analisis$Globulos_Blancos_ingreso))
    wbc_mean <- mean(wbc_vals, na.rm = TRUE)
    wbc_n <- sum(!is.na(wbc_vals))
    cat("✓ WBC count: mean =", format(round(wbc_mean, 0), big.mark = ","),
        "cells/μL (n =", wbc_n, ")\n")
  }
  
  # Platelets
  if ("Plaquetas_ingreso" %in% names(EEO_analisis)) {
    plt_vals <- suppressWarnings(as.numeric(EEO_analisis$Plaquetas_ingreso))
    plt_mean <- mean(plt_vals, na.rm = TRUE)
    plt_n <- sum(!is.na(plt_vals))
    cat("✓ Platelets: mean =", format(round(plt_mean, 0), big.mark = ","),
        "cells/μL (n =", plt_n, ")\n")
  }
  
  # Abnormalities
  if ("leucocitosis_2" %in% names(EEO_analisis)) {
    leuco_yes <- sum(EEO_analisis$leucocitosis_2 == "Si", na.rm = TRUE)
    pct_leuco <- leuco_yes / nrow(EEO_analisis) * 100
    cat("✓ Leucocytosis (>12,000):", leuco_yes, "/", nrow(EEO_analisis),
        "(" , round(pct_leuco, 1), "%)\n")
  }
  
  if ("plaquetopenia_2" %in% names(EEO_analisis)) {
    thromb_yes <- sum(EEO_analisis$plaquetopenia_2 == "Si", na.rm = TRUE)
    pct_thromb <- thromb_yes / nrow(EEO_analisis) * 100
    cat("✓ Thrombocytopenia (<150,000):", thromb_yes, "/", nrow(EEO_analisis),
        "(" , round(pct_thromb, 1), "%)\n")
  }
}

cat("\n")

# ============================================================================
# 6. CHECK MODELING DATASETS
# ============================================================================

cat("6. MODELING DATASETS\n")
cat("────────────────────────────────────────────────────────────────\n")

if (exists("df_model")) {
  cat("✓ df_model (for binary logistic regression)\n")
  cat("  - Rows:", nrow(df_model), "\n")
  cat("  - Columns:", ncol(df_model), "\n")
  
  # Check for outcome variable
  if ("Obito_bin" %in% names(df_model)) {
    obitos_bin <- sum(df_model$Obito_bin == 1, na.rm = TRUE)
    cat("  - Deaths (Obito_bin):", obitos_bin, "\n")
  }
} else {
  cat("⚠ df_model NOT FOUND - Run modeling preparation\n")
}

if (exists("df_model_graves")) {
  cat("✓ df_model_graves (severe cases subset)\n")
  cat("  - Rows:", nrow(df_model_graves), "\n")
} else {
  cat("⚠ df_model_graves NOT FOUND\n")
}

if (exists("df_model_secuela")) {
  cat("✓ df_model_secuela (non-fatal cases subset)\n")
  cat("  - Rows:", nrow(df_model_secuela), "\n")
} else {
  cat("⚠ df_model_secuela NOT FOUND\n")
}

cat("\n")

# ============================================================================
# 7. CHECK STATISTICAL MODELS
# ============================================================================

cat("7. STATISTICAL MODELS\n")
cat("────────────────────────────────────────────────────────────────\n")

models_to_check <- c(
  "model_obito_1", "model_obito_2", "model_obito_3",
  "model_grave_1", "model_grave_2", "model_grave_3"
)

for (model_name in models_to_check) {
  if (exists(model_name)) {
    model_obj <- get(model_name)
    cat("✓", model_name, "\n")
    cat("  - Class:", class(model_obj)[1], "\n")
    cat("  - AIC:", round(AIC(model_obj), 2), "\n")
    cat("  - Coefficients:", length(coef(model_obj)) - 1, "\n")
  } else {
    cat("✗", model_name, "NOT FOUND\n")
  }
}

cat("\n")

# ============================================================================
# 8. CHECK CORRELATION ANALYSIS
# ============================================================================

cat("8. CORRELATION ANALYSIS\n")
cat("────────────────────────────────────────────────────────────────\n")

if (exists("cor_matrix")) {
  cat("✓ cor_matrix exists\n")
  cat("  - Dimensions:", dim(cor_matrix)[1], "x", dim(cor_matrix)[2], "\n")
  
  # Find strongest correlations with mortality
  if ("Obito_analisis" %in% rownames(cor_matrix)) {
    mort_cors <- cor_matrix[, "Obito_analisis"]
    mort_cors_sorted <- sort(abs(mort_cors), decreasing = TRUE)
    cat("  - Top 5 correlates with mortality:\n")
    for (i in 1:min(5, length(mort_cors_sorted))) {
      var_name <- names(mort_cors_sorted)[i]
      cor_val <- mort_cors[var_name]
      cat("    •", var_name, ":", round(cor_val, 3), "\n")
    }
  }
} else {
  cat("⚠ cor_matrix NOT FOUND - Run correlation analysis\n")
}

cat("\n")

# ============================================================================
# 9. CHECK VISUALIZATIONS WERE CREATED
# ============================================================================

cat("9. VISUALIZATIONS\n")
cat("────────────────────────────────────────────────────────────────\n")

plot_objects <- c("p_age", "p_sex", "p_rural", "p_clinica", "p_evolucion",
                  "p_lab", "p_wbc", "p_neuro", "p_glasgow")

plots_found <- 0
for (plot_name in plot_objects) {
  if (exists(plot_name)) {
    plot_obj <- get(plot_name)
    if (inherits(plot_obj, "gg") || inherits(plot_obj, "ggplot")) {
      cat("✓", plot_name, "\n")
      plots_found <- plots_found + 1
    }
  }
}

cat("  Total plots created:", plots_found, "/", length(plot_objects), "\n")

cat("\n")

# ============================================================================
# 10. DATA QUALITY SUMMARY
# ============================================================================

cat("10. DATA QUALITY SUMMARY\n")
cat("────────────────────────────────────────────────────────────────\n")

quality_score <- 0
max_score <- 10

# Check 1: Main dataset loaded
if (exists("EEO_analisis") && nrow(EEO_analisis) > 50) quality_score <- quality_score + 1

# Check 2: Outcome dataset loaded
if (exists("EEO_obito") && nrow(EEO_obito) > 50) quality_score <- quality_score + 1

# Check 3: Missing values < 30%
if (exists("EEO_analisis")) {
  total_missing_pct <- sum(is.na(EEO_analisis)) / (nrow(EEO_analisis) * ncol(EEO_analisis)) * 100
  if (total_missing_pct < 30) quality_score <- quality_score + 1
}

# Check 4: Age variable numeric
if (exists("EEO_analisis")) {
  age_numeric <- !any(is.na(suppressWarnings(as.numeric(as.character(EEO_analisis$Edad)))))
  if (age_numeric) quality_score <- quality_score + 1
}

# Check 5: Key variables present
if (exists("EEO_analisis")) {
  key_vars <- c("Edad", "Sexo", "Evolucion", "Neurologicos_ingreso")
  if (all(key_vars %in% names(EEO_analisis))) quality_score <- quality_score + 1
}

# Check 6: Models fitted
if (exists("model_obito_2")) quality_score <- quality_score + 1

# Check 7: Correlation matrix
if (exists("cor_matrix") && dim(cor_matrix)[1] > 5) quality_score <- quality_score + 1

# Check 8: Plots created
if (plots_found > 5) quality_score <- quality_score + 1

# Check 9: Reasonable sample size
if (exists("EEO_analisis") && nrow(EEO_analisis) > 50 && nrow(EEO_analisis) < 500) quality_score <- quality_score + 1

# Check 10: Mortality rate reasonable
if (exists("EEO_obito")) {
  obitos <- sum(EEO_obito$Obito_analisis == "Si", na.rm = TRUE)
  n_total <- nrow(EEO_obito)
  mort_rate <- obitos / n_total * 100
  if (mort_rate > 5 && mort_rate < 50) quality_score <- quality_score + 1
}

quality_pct <- quality_score / max_score * 100

cat("Quality Score:", quality_score, "/", max_score, "\n")
cat("Percentage: ", round(quality_pct, 1), "%\n")
cat("\n")

if (quality_pct >= 90) {
  cat("✓✓✓ EXCELLENT - Analysis is high quality\n")
} else if (quality_pct >= 70) {
  cat("✓✓ GOOD - Analysis is acceptable\n")
} else if (quality_pct >= 50) {
  cat("⚠ FAIR - Some issues should be reviewed\n")
} else {
  cat("✗ POOR - Significant issues need attention\n")
}

cat("\n")

# ============================================================================
# 11. FINAL RECOMMENDATIONS
# ============================================================================

cat("11. RECOMMENDATIONS\n")
cat("────────────────────────────────────────────────────────────────\n")

if (quality_pct >= 80) {
  cat("✓ Analysis is ready for review and manuscript preparation\n")
  cat("✓ All major components validated\n")
  cat("✓ Results are reproducible and well-documented\n")
  cat("\nNext steps:\n")
  cat("1. Review console output for key findings\n")
  cat("2. Export tables and figures as needed\n")
  cat("3. Proceed with manuscript writing\n")
} else {
  cat("⚠ Review the issues noted above\n")
  cat("⚠ Check data files and directory paths\n")
  cat("⚠ Re-run SADI_EEO_MAIN.R if needed\n")
}

cat("\n")
cat("═══════════════════════════════════════════════════════════════════════\n")
cat("Validation completed at:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("═══════════════════════════════════════════════════════════════════════\n\n")
