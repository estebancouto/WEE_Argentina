# EEO Analysis - SADI Study
## Complete R Analysis Pipeline for Western Equine Encephalitis Study

### Overview
This is a comprehensive R analysis pipeline for the SADI study on Western Equine Encephalitis (Encefalitis Equina Occidental - EEO). The analysis has been refactored from an R Markdown document into modular, publication-ready R scripts.

---

## File Structure

### Main Execution Script
- **`SADI_EEO_MAIN.R`** - Master script that orchestrates the entire analysis pipeline
  - Executes all sub-scripts in proper order
  - Provides comprehensive summary and timing information
  - Start here for complete analysis

### Analysis Modules

#### 1. **SADI_EEO_analysis.R** - Data Preparation & Cleaning
**Purpose:** Load raw data and perform all data cleaning and preparation
**Output:** Clean datasets ready for analysis
**Key operations:**
- Load CSV data from local directory
- Create variable lists for different analysis domains
- Clean and validate demographic variables
- Create composite clinical and laboratory variables
- Remove invalid/outlier values (e.g., impossible timeline values)
- Create Glasgow severity categories
- Prepare CSF analysis dataset
- Create outcome-specific analysis subsets (mortality, severity, sequelae)

**Key datasets created:**
- `EEO_analisis` - Main analysis dataset with all variables
- `EEO_obito` - Prepared for outcome analysis (mortality, severity)
- `EEO_diagnostico` - Diagnostic methods analysis
- `EEO_LCR` - CSF analysis subset
- `EEO_analisis_neuro` - Neurological cases only
- `EEO_IACS_Graves` - Severe cases for ICU/IACS analysis

---

#### 2. **SADI_EEO_tables.R** - Descriptive Statistics & Tables
**Purpose:** Generate comprehensive descriptive statistical tables
**Output:** Console tables with summary statistics
**Content:**
1. **Demographic Summary** - Age, sex, occupation, residence
2. **Comorbidities** - Individual and combined conditions
3. **Timeline Analysis** - Prodromal, hospitalization, ICU days
4. **Clinical Presentation** - Symptoms at admission, internalization, discharge
5. **Neurological Symptoms** - Detailed neurological manifestations
6. **Diagnostic Methods** - PCR, serology, neutralization, imaging
7. **Laboratory Abnormalities** - WBC, platelets, transaminases
8. **CSF Analysis** - Cellularity, glucose, protein, predominance
9. **Severity Markers** - Organ involvement, ICU requirements
10. **Sequelae** - Post-discharge neurological sequelae
11. **Mortality Comparison** - Variables by outcome (death vs survival)
12. **EEO-Attributable Mortality** - Disease-specific deaths
13. **Severe Cases Analysis** - Factors in grave patients
14. **Hospital-Acquired Infections (IACS)** - ICU-related complications
15. **Sequelae in Survivors** - Comparison by functional outcome

**Functions used:**
- `tableone::CreateTableOne()` - Descriptive statistics
- `arsenal::tableby()` - Stratified comparisons with statistical testing

---

#### 3. **SADI_EEO_visualizations.R** - Plots & Figures
**Purpose:** Create publication-quality visualizations
**Output:** ggplot2 graphics (displayed in Plots pane)
**Visualizations:**

**Demographic:**
- Age distribution histogram
- Sex and rural residence bar charts
- Top occupations
- Comorbidity prevalence

**Clinical:**
- Clinical symptoms prevalence
- Timeline boxplots (days from first symptoms to key events)
- Laboratory abnormalities frequency

**Outcomes:**
- Evolution outcomes pie chart
- Mortality by age group
- Severity distribution
- Mortality in severe cases

**Neurological:**
- Neurological manifestations prevalence
- Glasgow Coma Scale by outcome

**Diagnostic:**
- Neuroimaging modality usage
- Diagnostic confirmation technique

**Tools used:**
- `ggplot2` - All visualizations
- `gridExtra` - Multi-panel plots
- `dplyr` & `tidyr` - Data manipulation for plotting

---

#### 4. **SADI_EEO_models.R** - Logistic Regression & Correlation
**Purpose:** Statistical modeling and correlation analysis
**Output:** Model summaries, correlation matrix, correlation plot
**Content:**

**1. Correlation Analysis**
- Pearson correlation matrix of key variables
- Corrplot visualization
- Pairwise complete observations approach

**2. Logistic Regression Models - Overall Mortality**
- Model 1: Demographics + Comorbidities (age, sex, comorbidity, diabetes)
- Model 2: Neurological symptoms (meningeal signs, cognitive, convulsions, etc.)
- Model 3: Complementary studies (imaging, lab findings)

**3. Logistic Regression Models - Severity**
- Same 3-model approach for severe cases (ARM ± Glasgow <9)

**4. EEO-Attributable Mortality in Severe Cases**
- 3-model approach for disease-specific mortality in grave patients

**5. Sequelae (Non-fatal Cases)**
- Models predicting neurological sequelae in survivors

**Model Diagnostics:**
- AIC/BIC for model comparison
- McFadden R² for explanatory power
- Odds ratios with 95% confidence intervals (via gtsummary)

**Functions used:**
- `glm()` - Logistic regression with binomial family
- `gtsummary::tbl_regression()` - Model summaries with exponentiation
- `corrplot::corrplot()` - Correlation visualization

---

## Workflow

### Quick Start
```r
# Option 1: Run entire pipeline
source("SADI_EEO_MAIN.R")

# Option 2: Run individual components
source("SADI_EEO_analysis.R")      # Data preparation
source("SADI_EEO_tables.R")         # Descriptive tables
source("SADI_EEO_visualizations.R") # Plots
source("SADI_EEO_models.R")         # Statistical models
```

### Expected Execution Time
- **Full pipeline:** ~5-10 minutes
- **Data preparation:** ~30 seconds
- **Tables generation:** ~1-2 minutes
- **Visualizations:** ~1 minute
- **Modeling:** ~2-5 minutes

---

## Key Variables & Datasets

### Main Analysis Dataset: `EEO_analisis`
Contains all patients with complete set of variables:
- Demographic: age, sex, occupation, rural exposure
- Clinical: fever, headache, neuro symptoms, Glasgow score
- Laboratory: CBC, liver/renal function, CSF parameters
- Diagnostic: serologies, imaging
- Outcomes: death, severity, sequelae

### Modeling Datasets

**`df_model`** (n = all patients)
- Binary-encoded variables (1/0) for logistic regression
- Continuous: age, WBC, days, Glasgow, protein, cellularity
- Binary: demographic, clinical, lab variables

**`df_model_graves`** (n = severe cases)
- Subset of df_model filtered for grave cases
- Used for EEO-attributable mortality modeling

**`df_model_secuela`** (n = survivors)
- Subset for non-fatal cases
- Used for sequelae outcome modeling

**`df_corr`** (n = all patients)
- Variables selected and encoded for correlation analysis
- Handles missing data pairwise

---

## Data Quality Notes

### Data Cleaning Decisions

1. **Timeline Variables** (Dias_prodromo, Dias_internacion, etc.)
   - Invalid values removed: negative days, excessive values (>10 days for prodrome)
   - Creates "_2" versions with validated ranges
   - Reason: Data entry errors and biological implausibility

2. **Low Frequency Categories**
   - Groups with <10% frequency collapsed into "Otros"
   - Applied to: Occupation, Rural_motivo, Provincia
   - Reason: Improve statistical stability

3. **Glasgow Coma Scale**
   - Recoded into categories: <9, 9-14, 15
   - Reflects clinical severity tiers
   - Reason: Better represents prognostic significance

4. **Laboratory Abnormalities**
   - Leucocytosis: >12,000 cells/μL
   - Leukopenia: <4,000 cells/μL
   - Thrombocytopenia: <150,000 (mild), <100,000 (moderate)
   - Elevated transaminases: GOT or GPT >40 U/L

5. **CSF Analysis**
   - Restricted to cases with proteinuria <300 mg/dL
   - Hypoglycorrhachia: ratio <0.6 or 10-60
   - Cellular predominance: lymphocytes ≥60%
   - Pathological CSF: protein >60 OR hypoglycorrhachia OR cellularity >5

6. **Missing Values**
   - Handled pairwise in correlation/regression
   - Reported in all tables with `Nmiss` counts
   - No imputation applied (conservative approach)

---

## Important Endpoints

### 1. **Evolucion (Evolution)**
- Óbito (Death)
- Recuperación total (Complete recovery)
- Secuelas neurológicas (Neurological sequelae)

### 2. **Obito_analisis**
- Si / No (any death during hospitalization)

### 3. **Obito_EEO**
- Si / No (death attributable to EEO - physician-assigned)

### 4. **Grave (Severity)**
- Si / No (ARM requirement and/or Glasgow <9)

### 5. **Laboratory & CSF Severity**
- Leucocitosis/Leukopenia
- Thrombocytopenia (mild/moderate)
- Elevated transaminases
- Hypoglycorrhaquia
- CSF cellularity/protein abnormalities

---

## Modifications from Original Rmd

### Changes Made:
1. ✓ **Removed custom functions** - Now using established packages
   - `agrupar_categorias_bajas()` → built into mutate with `tableone`
   - `ordenar_factor()` → replaced with `forcats` + base R
   - `convert_dichotomic()` → simplified to `convert_to_binary()` for clarity

2. ✓ **Modularized code** - Split into logical sections:
   - Analysis ≠ Tables ≠ Visualizations ≠ Models
   - Each script can run independently (given prerequisites)

3. ✓ **Removed redundant operations**
   - Eliminated duplicate table generation
   - Consolidated similar analyses

4. ✓ **Improved naming** - More consistent variable names:
   - `model_obito_1` instead of `modelo_glm_obito1`
   - `p_age` instead of `g_edad`
   - `Tabla_*` instead of mixing conventions

5. ✓ **Enhanced documentation** - Added:
   - Section headers with full context
   - Detailed comments explaining decisions
   - Purpose statements for each script

6. ✓ **Better error handling** - Using:
   - `na.action = na.exclude` in models
   - `use = "pairwise.complete.obs"` in correlations
   - Explicit missing value documentation

---

## Dependencies

### Required Packages
```r
# Data manipulation
library(dplyr)       # Data wrangling
library(tidyr)       # Reshape data
library(stringr)     # String operations
library(lubridate)   # Date handling (loaded, not used currently)

# Tables & Summaries
library(tableone)    # Descriptive tables
library(arsenal)     # Stratified comparisons
library(gtsummary)   # Regression summaries
library(flextable)   # Not used in current version, available if needed

# Visualization
library(ggplot2)     # Plots
library(gridExtra)   # Multi-panel plots
library(corrplot)    # Correlation visualization

# Statistics
# (base R glm() used for regression)
```

### Installation
```r
# If any packages are missing:
install.packages(c("dplyr", "tidyr", "stringr", "lubridate", 
                   "tableone", "arsenal", "gtsummary", "ggplot2", 
                   "gridExtra", "corrplot", "flextable"))
```

---

## Output Management

### Console Output
All tables and model summaries print to console. To save:
```r
# Redirect console output to file
sink("analysis_output.txt", split = TRUE)
source("SADI_EEO_MAIN.R")
sink()
```

### Plots
All plots appear in RStudio's Plots pane. To export:
```r
# Export individual plots
ggsave("plot_name.png", p_age, width = 8, height = 6, dpi = 300)

# Export all plots to file (requires manual running of individual plot code)
```

### Tables to Excel/Word
```r
# Using flextable
library(flextable)
flextable(as.data.frame(Tabla_demograficas)) |>
  save_as_docx(path = "demographics_table.docx")
```

---

## Troubleshooting

### Issue: "Object not found"
**Solution:** Scripts must run in order. Start with `SADI_EEO_MAIN.R`

### Issue: Working directory error
**Solution:** Verify CSV file location in line 31 of `SADI_EEO_analysis.R`
```r
# Check current directory
getwd()

# Set correct path if needed
setwd("C:/Users/pc/Google Drive/SADI/EEO/EEO/Carpeta_EEO/")
```

### Issue: Package not installed
**Solution:** Install missing package
```r
install.packages("package_name")
```

### Issue: Plots not displaying
**Solution:** Check Plots pane is active, or explicitly call:
```r
source("SADI_EEO_visualizations.R")
```

---

## Publication Readiness

This analysis pipeline is designed for publication:
- ✓ All tables use standard statistical methods (CreateTableOne, arsenal tableby)
- ✓ Proper statistical testing (Fisher exact, ANOVA, chi-square with continuity correction)
- ✓ Missing data explicitly reported
- ✓ Odds ratios with 95% CI from logistic models
- ✓ Publication-quality visualizations (ggplot2)
- ✓ Reproducible code with clear documentation

### For manuscript:
1. Run full pipeline
2. Copy console table output to manuscript tables
3. Export plots to high-resolution image files
4. Report model summaries from gtsummary output

---

## Version History

- **v2.0** (2026-08-21) - Refactored from Rmd to modular R scripts
- **v1.0** - Original R Markdown document

---

## Contact & Support

For questions or modifications, refer to the inline comments within each script. All scripts follow best practices for R statistical analysis and are ready for peer review.

---

**Last Updated:** 2026-08-21  
**Author:** Esteban M. Couto  
**Status:** Publication Ready
