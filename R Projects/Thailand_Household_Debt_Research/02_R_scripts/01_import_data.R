
# ==========================================
# Thailand Household Debt Research
# 01 - Import Data and Data Audit
# ==========================================

library(readxl)

# Import baseline data
data <- read_excel(
  "01_Raw_Data/Thailand_Household_Debt_ARDL_Master_Reissued_2026Q2.xlsx",
  sheet = "Baseline_50Q"
)

# Check dataset dimensions and variables
dim(data)
names(data)

# Inspect observations and variable types
head(data)
str(data)

# Check missing values in all columns
colSums(is.na(data))

# Check missing values in main variables
main_vars <- c(
  "Ln_Real_GDP",
  "Household_Debt_GDP_pct",
  "Household_NPL_pct"
)

colSums(is.na(data[main_vars]))

# Check duplicate quarters
sum(duplicated(data$Quarter))

# Summary statistics for main variables
summary(data[main_vars])
