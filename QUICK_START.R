# ============================================================================
# QUICK START GUIDE - EEO Analysis
# ============================================================================
# 
# This file shows you the most common ways to use the refactored analysis
# Choose the option that best fits your needs
#
# ============================================================================

# ============================================================================
# OPTION 1: RUN COMPLETE ANALYSIS (RECOMMENDED)
# ============================================================================
# This executes everything: data prep, tables, visualizations, and models
# Takes ~5-10 minutes total
# Output: All results in console + plots in Plots pane

source("SADI_EEO_MAIN.R")

# ============================================================================
# OPTION 2: RUN ONLY DATA PREPARATION
# ============================================================================
# Use this if you want to prepare data and then analyze it yourself

source("SADI_EEO_analysis.R")

# Now you have clean datasets available:
# - EEO_analisis (main dataset with all variables)
# - EEO_obito (for outcome analysis)
# - EEO_diagnostico (for diagnostic analysis)
# - df_corr (for correlation analysis)
# - And more...

# Example: Create your own table
table_custom <- tableone::CreateTableOne(
  data = EEO_analisis,
  vars = c("Edad", "Sexo", "Neurologicos_ingreso"),
  factorVars = c("Sexo", "Neurologicos_ingreso")
)
print(table_custom, showAllLevels = TRUE, missing = TRUE)

# ============================================================================
# OPTION 3: RUN ONLY DESCRIPTIVE TABLES
# ============================================================================
# Use this if you want all the summaries without visualizations

source("SADI_EEO_analysis.R")      # First prepare data
source("SADI_EEO_tables.R")         # Then generate tables

# All tables are printed to console
# Copy the output to your manuscript as needed

# ============================================================================
# OPTION 4: RUN ONLY VISUALIZATIONS
# ============================================================================
# Use this if you want just the plots

source("SADI_EEO_analysis.R")           # First prepare data
source("SADI_EEO_visualizations.R")     # Then create plots

# Check RStudio's Plots pane for all visualizations
# To export a plot, click "Export" in the Plots pane

# ============================================================================
# OPTION 5: RUN ONLY STATISTICAL MODELS
# ============================================================================
# Use this for logistic regression and correlation analysis

source("SADI_EEO_analysis.R")      # First prepare data
source("SADI_EEO_models.R")        # Then fit models

# Models available:
# - model_obito_1, model_obito_2, model_obito_3 (overall mortality)
# - model_grave_1, model_grave_2, model_grave_3 (severity)
# - And others...

# Example: Examine one model in detail
summary(model_obito_2)

# Example: Compare two models
anova(model_obito_1, model_obito_2, test = "Chisq")

# ============================================================================
# OPTION 6: CUSTOM ANALYSIS WITH CLEAN DATA
# ============================================================================
# Prepare data once, then do your own analysis

source("SADI_EEO_analysis.R")

# Now use the clean datasets as needed
# Example 1: Filter and summarize
EEO_analisis %>%
  filter(Edad > 60) %>%
  summarise(
    n_patients = n(),
    mean_age = mean(Edad, na.rm = TRUE),
    mortality_rate = sum(Evolucion == "Óbito", na.rm = TRUE) / n() * 100
  )

# Example 2: Create a custom table
df_custom <- EEO_analisis %>%
  filter(Neurologicos_ingreso == "Si") %>%
  select(Edad, Sexo, Glasgow_ingreso, Convulsiones_ingreso) %>%
  na.omit()

# Example 3: Make a custom plot
library(ggplot2)
ggplot(EEO_analisis, aes(x = Edad, fill = Evolucion)) +
  geom_histogram(bins = 15) +
  theme_minimal() +
  labs(title = "Age Distribution by Outcome",
       x = "Age (years)", y = "Count")

# ============================================================================
# USEFUL COMMANDS ONCE DATA IS LOADED
# ============================================================================

# Check main dataset structure
str(EEO_analisis)

# See sample of data
head(EEO_analisis)

# Get summary statistics
summary(EEO_analisis)

# Count missing values
colSums(is.na(EEO_analisis))

# View unique values in a column
unique(EEO_analisis$Evolucion)
table(EEO_analisis$Evolucion)

# ============================================================================
# EXPORTING RESULTS
# ============================================================================

# Export a table to Excel
library(flextable)
flextable(as.data.frame(Tabla_demograficas)) %>%
  save_as_docx(path = "demographics_table.docx")

# Export a plot
library(ggplot2)
ggsave("myplot.png", p_age, width = 8, height = 6, dpi = 300)

# Save console output to text file
sink("analysis_results.txt")
source("SADI_EEO_MAIN.R")
sink()

# Save an object for later use
save(EEO_analisis, file = "EEO_analisis.RData")

# Load saved object
load("EEO_analisis.RData")

# ============================================================================
# TROUBLESHOOTING
# ============================================================================

# Problem: "Object not found" error
# Solution: Run SADI_EEO_analysis.R first

# Problem: "CSV file not found" error  
# Solution: Check working directory and CSV path
getwd()
setwd("C:/Users/pc/Google Drive/SADI/EEO/EEO/Carpeta_EEO/")
file.exists("Base_EEO_Corte1.csv")  # Should return TRUE

# Problem: Package not installed
# Solution: Install it
install.packages("package_name")

# Problem: Plots not showing
# Solution: Check that Plots pane is visible in RStudio
# If needed, explicitly view plots:
print(p_age)

# ============================================================================
# FILE STRUCTURE SUMMARY
# ============================================================================
#
# SADI_EEO_MAIN.R
#   ├─ SADI_EEO_analysis.R (Data preparation)
#   ├─ SADI_EEO_tables.R (Descriptive tables)
#   ├─ SADI_EEO_visualizations.R (Plots)
#   └─ SADI_EEO_models.R (Statistical modeling)
#
# README_SADI_EEO.md (Complete documentation)
# CAMBIOS_REALIZADOS.md (Summary of changes from Rmd)
# QUICK_START.R (This file)
#
# ============================================================================

# ============================================================================
# RECOMMENDED WORKFLOW FOR MANUSCRIPT PREPARATION
# ============================================================================

# Step 1: Run complete analysis
source("SADI_EEO_MAIN.R")

# Step 2: Review console output (all tables)
# [Look at console, take notes on key findings]

# Step 3: Review plots
# [Check Plots pane, export as needed]

# Step 4: Review model results
# [Examine model summaries, note significant findings]

# Step 5: Create custom analyses as needed
# [Use clean datasets for supplementary analyses]

# Step 6: Export tables and figures
# [Use commands above to save to files]

# Step 7: Write manuscript using results

# ============================================================================
# COMMONLY ACCESSED DATA OBJECTS AFTER RUNNING MAIN.R
# ============================================================================

# Main analysis dataset
EEO_analisis  # n = total patients

# Outcome analysis dataset  
EEO_obito     # n = total patients, with outcome variables

# Subsets
EEO_analisis_neuro     # Patients with neurological symptoms
EEO_analisis_secuela   # Patients with sequelae
EEO_IACS_Graves        # Severe cases

# For modeling
df_model              # Binary-encoded data for all analyses
df_model_graves       # Binary-encoded data for severe cases only
df_model_secuela      # Binary-encoded data for non-fatal cases

# Correlation analysis
df_corr              # Variables prepared for correlation
cor_matrix           # Pearson correlation matrix

# ============================================================================
# END OF QUICK START GUIDE
# ============================================================================
