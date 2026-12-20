
# ==========================================
# Step 4: ADF Unit Root Test
# Thailand Household Debt Research
# ==========================================

# Load baseline data
source("02_R_Scripts/01_import_data.R")

library(urca)

# Define main variables
gdp <- data$Ln_Real_GDP
debt <- data$Household_Debt_GDP_pct
npl <- data$Household_NPL_pct

# Check observations
length(gdp)
length(debt)
length(npl)

# ADF Test: Log Real GDP
adf_gdp <- ur.df(
  gdp,
  type = "trend",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_gdp)

# ADF Test: First Difference of Log Real GDP
dgdp <- diff(gdp)

adf_dgdp <- ur.df(
  dgdp,
  type = "drift",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_dgdp)

library(forecast)

# Create quarterly GDP time series
gdp_ts <- ts(
  data$Ln_Real_GDP,
  start = c(2013, 1),
  frequency = 4
)

# Seasonal adjustment using STL
gdp_sa <- seasadj(stl(gdp_ts, s.window = "periodic"))

# Check first observations
head(gdp_sa)

# ADF: Seasonally Adjusted Log Real GDP (Level)
adf_gdp_sa <- ur.df(
  as.numeric(gdp_sa),
  type = "trend",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_gdp_sa)

# ADF: First Difference of Seasonally Adjusted GDP
adf_dgdp_sa <- ur.df(
  diff(as.numeric(gdp_sa)),
  type = "drift",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_dgdp_sa)

summary(adf_gdp_sa)

# ADF: Household Debt/GDP (Level)
adf_debt <- ur.df(
  debt,
  type = "trend",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_debt)

# ADF: Household Debt/GDP (First Difference)
adf_ddebt <- ur.df(
  diff(debt),
  type = "drift",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_ddebt)

summary(adf_debt)

# ADF: Household Debt/GDP (Second Difference)
adf_d2debt <- ur.df(
  diff(debt, differences = 2),
  type = "drift",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_d2debt)

# Robustness check: First Difference of Debt/GDP
for (k in 0:4) {
  cat("\nADF First Difference, lag =", k, "\n")
  test <- ur.df(
    diff(debt),
    type = "drift",
    lags = k,
    selectlags = "Fixed"
  )
  print(c(
    ADF = test@teststat[1],
    CV_5pct = test@cval[1, "5pct"]
  ))
}

# KPSS test: Household Debt/GDP

library(urca)

# Level: trend stationarity
kpss_debt <- ur.kpss(
  debt,
  type = "tau",
  lags = "short"
)
summary(kpss_debt)

# First Difference: level stationarity
kpss_ddebt <- ur.kpss(
  diff(debt),
  type = "mu",
  lags = "short"
)
summary(kpss_ddebt)

summary(kpss_debt)

# ADF: Household NPL at Level
adf_npl <- ur.df(
  npl,
  type = "trend",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_npl)

# ADF: Household NPL at First Difference
adf_dnpl <- ur.df(
  diff(npl),
  type = "drift",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_dnpl)

summary(adf_npl)

# KPSS: NPL at Level
kpss_npl <- ur.kpss(
  npl,
  type = "tau",
  lags = "short"
)
summary(kpss_npl)

# KPSS: NPL at First Difference
kpss_dnpl <- ur.kpss(
  diff(npl),
  type = "mu",
  lags = "short"
)
summary(kpss_dnpl)

summary(kpss_npl)

for (k in 0:4) {
  test <- ur.df(
    diff(npl),
    type = "drift",
    lags = k,
    selectlags = "Fixed"
  )
  
  cat("Lag =", k,
      "| ADF =", round(test@teststat[1], 4),
      "| CV 5% =", test@cval[1, "5pct"], "\n")
}

adf_dnpl_aic <- ur.df(
  diff(npl),
  type = "drift",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_dnpl_aic)
adf_dnpl_aic@lags

adf_dnpl_bic <- ur.df(
  diff(npl),
  type = "drift",
  lags = 4,
  selectlags = "BIC"
)

summary(adf_dnpl_bic)
adf_dnpl_bic@lags

summary(adf_dnpl_bic)

kpss_dnpl <- ur.kpss(
  diff(npl),
  type = "mu",
  lags = "short"
)

summary(kpss_dnpl)

# ADF: Second Difference of Household Debt/GDP
adf_d2debt_bic <- ur.df(
  diff(debt, differences = 2),
  type = "drift",
  lags = 4,
  selectlags = "BIC"
)

summary(adf_d2debt_bic)

adf_ddebt_bic <- ur.df(
  diff(debt),
  type = "drift",
  lags = 4,
  selectlags = "BIC"
)

summary(adf_ddebt_bic)

kpss_ddebt <- ur.kpss(
  diff(debt),
  type = "mu",
  lags = "short"
)

summary(kpss_ddebt)

for (k in 0:4) {
  test <- ur.df(
    diff(debt),
    type = "drift",
    lags = k,
    selectlags = "Fixed"
  )
  
  cat("Lag =", k,
      "| ADF =", round(test@teststat[1], 4),
      "| CV 5% =", test@cval[1, "5pct"], "\n")
}

library(lmtest)

adf_check <- ur.df(
  diff(debt),
  type = "drift",
  lags = 0,
  selectlags = "Fixed"
)

bgtest(adf_check@testreg, order = 4)

# ========================================
# FINAL UNIT ROOT SUMMARY
# ========================================

# GDP (seasonally adjusted log)
cat("\n===== REAL GDP =====\n")
cat("ADF Level:\n")
print(adf_gdp_sa@teststat)
cat("ADF First Difference:\n")
print(adf_dgdp_sa@teststat)

# Household Debt/GDP
cat("\n===== HOUSEHOLD DEBT/GDP =====\n")
cat("ADF Level:\n")
print(adf_debt@teststat)
cat("ADF First Difference:\n")
print(adf_ddebt@teststat)
cat("KPSS Level:\n")
print(kpss_debt@teststat)
cat("KPSS First Difference:\n")
print(kpss_ddebt@teststat)

# Household NPL
cat("\n===== HOUSEHOLD NPL =====\n")
cat("ADF Level:\n")
print(adf_npl@teststat)
cat("ADF First Difference:\n")
print(adf_dnpl@teststat)
cat("KPSS Level:\n")
print(kpss_npl@teststat)
cat("KPSS First Difference:\n")
print(kpss_dnpl@teststat)


library(urca)

pp_dnpl <- ur.pp(
  diff(as.numeric(npl)),
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

summary(pp_dnpl)


pp_ddebt <- ur.pp(
  diff(as.numeric(debt)),
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

summary(pp_ddebt)

names(data)


# 04_ardl_models.R
# Data preparation for ARDL models

source("02_R_Scripts/01_import_data.R")

ardl_data <- data.frame(
  Quarter = data$Quarter,
  GDP_Growth = data$Real_GDP_YoY_pct,
  Debt_GDP = data$Household_Debt_GDP_pct,
  NPL = data$Household_NPL_pct
)

# Check missing values
colSums(is.na(ardl_data))

# Check sample size
nrow(ardl_data)

# Descriptive statistics
summary(ardl_data)

# Inspect first and last observations
head(ardl_data)
tail(ardl_data)


# Check missing values
colSums(is.na(ardl_data))

# Unit root tests for GDP growth
library(urca)

growth <- ardl_data$GDP_Growth

# ADF: GDP growth in levels
adf_growth <- ur.df(
  growth,
  type = "drift",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_growth)

# KPSS: GDP growth in levels
kpss_growth <- ur.kpss(
  growth,
  type = "mu",
  lags = "short"
)

summary(kpss_growth)

# PP: GDP growth in levels
pp_growth <- ur.pp(
  growth,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

summary(pp_growth)


# Check missing values
colSums(is.na(ardl_data))

# Unit root tests for GDP growth
library(urca)

growth <- ardl_data$GDP_Growth

# ADF: GDP growth in levels
adf_growth <- ur.df(
  growth,
  type = "drift",
  lags = 4,
  selectlags = "AIC"
)

summary(adf_growth)

# KPSS: GDP growth in levels
kpss_growth <- ur.kpss(
  growth,
  type = "mu",
  lags = "short"
)

summary(kpss_growth)

# PP: GDP growth in levels
pp_growth <- ur.pp(
  growth,
  type = "Z-tau",
  model = "constant",
  lags = "short"
)

summary(pp_growth)


# Verify the estimation dataset
nrow(ardl_data)
colSums(is.na(ardl_data))

# Check whether key variables are numeric
sapply(
  ardl_data[, c("GDP_Growth", "Debt_GDP", "NPL")],
  class
)

# Check the observation range
range(ardl_data$Quarter)


# ==========================================
# ARDL estimation: Model Q, N and QN
# ==========================================

# Install only once if necessary
if (!requireNamespace("ARDL", quietly = TRUE)) {
  install.packages("ARDL")
}

library(ARDL)

# Common estimation sample
# Reserve the first 2 quarters for lag construction
ardl_sample <- ardl_data[3:50, ]

# Model Q: Debt quantity
auto_q <- auto_ardl(
  GDP_Growth ~ Debt_GDP,
  data = ardl_sample,
  max_order = c(2, 2),
  selection = "AIC"
)

# Model N: Debt quality
auto_n <- auto_ardl(
  GDP_Growth ~ NPL,
  data = ardl_sample,
  max_order = c(2, 2),
  selection = "AIC"
)

# Model QN: Quantity and quality
auto_qn <- auto_ardl(
  GDP_Growth ~ Debt_GDP + NPL,
  data = ardl_sample,
  max_order = c(2, 2, 2),
  selection = "AIC"
)

# Selected lag orders
auto_q$best_order
auto_n$best_order
auto_qn$best_order

# Estimation results
summary(auto_q$best_model)
summary(auto_n$best_model)
summary(auto_qn$best_model)


# Load package
library(ARDL)

# Use all 50 observations
# The ARDL function will construct the lags

# Model Q: Debt quantity
auto_q <- auto_ardl(
  GDP_Growth ~ Debt_GDP,
  data = ardl_data,
  max_order = c(2, 2),
  selection = "AIC",
  starting_order = c(2, 2)
)

# Model N: Debt quality
auto_n <- auto_ardl(
  GDP_Growth ~ NPL,
  data = ardl_data,
  max_order = c(2, 2),
  selection = "AIC",
  starting_order = c(2, 2)
)

# Model QN: Quantity and quality
auto_qn <- auto_ardl(
  GDP_Growth ~ Debt_GDP + NPL,
  data = ardl_data,
  max_order = c(2, 2, 2),
  selection = "AIC",
  starting_order = c(2, 2, 2)
)

# Display selected lag orders
auto_q$best_order
auto_n$best_order
auto_qn$best_order

# Check actual sample sizes
nobs(auto_q$best_model)
nobs(auto_n$best_model)
nobs(auto_qn$best_model)


install.packages("car", dependencies = FALSE)

install.packages(
  "car",
  type = "binary",
  dependencies = NA
)
library(car)
library(ARDL)

packageVersion("car")
packageVersion("ARDL")


# ==========================================
# Model Q: Household Debt Quantity
# ==========================================

auto_q <- ARDL::auto_ardl(
  GDP_Growth ~ Debt_GDP,
  data = ardl_data,
  max_order = c(2, 2),
  selection = "AIC",
  grid = TRUE
)

# Selected lag order
auto_q$best_order

# Actual sample size
nobs(auto_q$best_model)

# Estimation results
summary(auto_q$best_model)

# ==========================================
# Model N: Household NPL
# ==========================================

auto_n <- ARDL::auto_ardl(
  GDP_Growth ~ NPL,
  data = ardl_data,
  max_order = c(2, 2),
  selection = "AIC",
  grid = TRUE
)

# ==========================================
# Model QN: Debt quantity and quality
# ==========================================

auto_qn <- ARDL::auto_ardl(
  GDP_Growth ~ Debt_GDP + NPL,
  data = ardl_data,
  max_order = c(2, 2, 2),
  selection = "AIC",
  grid = TRUE
)


# ==========================================
# ARDL Residual Diagnostics
# Model Q, N, QN
# ==========================================

library(lmtest)

models <- list(
  Q = auto_q$best_model,
  N = auto_n$best_model,
  QN = auto_qn$best_model
)

# Compare selected lag orders
auto_q$best_order
auto_n$best_order
auto_qn$best_order

# Check sample sizes
nobs(auto_q$best_model)
nobs(auto_n$best_model)
nobs(auto_qn$best_model)

# Estimation results
summary(auto_n$best_model)
summary(auto_qn$best_model)

for (model_name in names(models)) {
  
  cat("\n==========================\n")
  cat("MODEL:", model_name, "\n")
  cat("==========================\n")
  
  model <- models[[model_name]]
  
  # Breusch-Godfrey: Serial correlation
  cat("\nBreusch-Godfrey Test (4 lags)\n")
  print(bgtest(model, order = 4))
  
  # Breusch-Pagan: Heteroskedasticity
  cat("\nBreusch-Pagan Test\n")
  print(bptest(model))
  
  # Information criteria
  cat("\nAIC and BIC\n")
  print(AIC(model))
  print(BIC(model))
}


# ==========================================
# ARDL Residual Diagnostics
# Model Q, N, QN
# ==========================================

library(lmtest)

# Step 1: Create model list
models <- list(
  Q = auto_q$best_model,
  N = auto_n$best_model,
  QN = auto_qn$best_model
)

# Step 2: Run diagnostic tests
for (model_name in names(models)) {
  
  cat("\n==========================\n")
  cat("MODEL:", model_name, "\n")
  cat("==========================\n")
  
  model <- models[[model_name]]
  
  # Serial correlation
  cat("\nBreusch-Godfrey Test (4 lags)\n")
  print(bgtest(model, order = 4))
  
  # Heteroskedasticity
  cat("\nBreusch-Pagan Test\n")
  print(bptest(model))
  
  # Model information criteria
  cat("\nAIC and BIC\n")
  print(AIC(model))
  print(BIC(model))
}


# ==========================================
# Structural Stability: CUSUM Test
# ==========================================

if (!requireNamespace("strucchange", quietly = TRUE)) {
  install.packages("strucchange")
}

library(strucchange)

# CUSUM based on OLS residuals
cusum_q <- efp(
  formula(auto_q$best_model),
  data = model.frame(auto_q$best_model),
  type = "OLS-CUSUM"
)

cusum_n <- efp(
  formula(auto_n$best_model),
  data = model.frame(auto_n$best_model),
  type = "OLS-CUSUM"
)

cusum_qn <- efp(
  formula(auto_qn$best_model),
  data = model.frame(auto_qn$best_model),
  type = "OLS-CUSUM"
)

# Formal stability tests
sctest(cusum_q)
sctest(cusum_n)
sctest(cusum_qn)

# Visual inspection
plot(cusum_q)
plot(cusum_n)
plot(cusum_qn)


install.packages(
  "strucchange",
  type = "binary"
)

library(strucchange)
packageVersion("strucchange")


# ==========================================
# Structural Stability: OLS-CUSUM
# ==========================================

library(strucchange)

check_cusum <- function(model) {
  
  # Extract the exact estimation sample
  X <- model.matrix(model)
  y <- as.numeric(model.response(model.frame(model)))
  
  # Construct a clean regression dataset
  test_data <- data.frame(
    y = y,
    X[, -1, drop = FALSE],
    check.names = TRUE
  )
  
  # OLS-CUSUM
  cusum <- efp(
    y ~ .,
    data = test_data,
    type = "OLS-CUSUM"
  )
  
  print(sctest(cusum))
  plot(cusum)
  
  return(cusum)
}

# Test all three models
cusum_q  <- check_cusum(auto_q$best_model)
cusum_n  <- check_cusum(auto_n$best_model)
cusum_qn <- check_cusum(auto_qn$best_model)


# ==========================================
# 05_covid_robustness.R
# COVID-19 Robustness Check
# ==========================================

library(ARDL)
library(lmtest)

# Step 1: Check existing objects
stopifnot(
  exists("ardl_data"),
  exists("auto_qn"),
  nrow(ardl_data) == 50
)

# Step 2: Create COVID dummy
ardl_covid <- ardl_data

ardl_covid$COVID <- as.integer(
  ardl_covid$Quarter >= "2020Q1" &
    ardl_covid$Quarter <= "2021Q4"
)

# Verify COVID period
table(ardl_covid$COVID)

ardl_covid[
  ardl_covid$COVID == 1,
  c("Quarter", "COVID")
]

# Step 3: Baseline Model QN
model_qn_base <- auto_qn$best_model

# Step 4: Add COVID dummy
# Keep the original lag order (1,2,1)
model_qn_covid <- ARDL::ardl(
  GDP_Growth ~ Debt_GDP + NPL + COVID,
  data = ardl_covid,
  order = c(1, 2, 1, 0)
)

# Step 5: Compare sample sizes
nobs(model_qn_base)
nobs(model_qn_covid)

# Step 6: Compare coefficients
summary(model_qn_base)
summary(model_qn_covid)

# Step 7: Compare model fit
comparison <- data.frame(
  Model = c("Baseline QN", "QN + COVID"),
  N = c(
    nobs(model_qn_base),
    nobs(model_qn_covid)
  ),
  AIC = c(
    AIC(model_qn_base),
    AIC(model_qn_covid)
  ),
  BIC = c(
    BIC(model_qn_base),
    BIC(model_qn_covid)
  ),
  Adjusted_R2 = c(
    summary(model_qn_base)$adj.r.squared,
    summary(model_qn_covid)$adj.r.squared
  )
)

print(comparison)

# Step 8: Residual diagnostics
bgtest(model_qn_covid, order = 4)
bptest(model_qn_covid)


# ==========================================
# Joint Significance Tests
# Baseline Model QN
# ==========================================

library(car)

# Check exact coefficient names
names(coef(model_qn_base))

# Joint test: Debt/GDP
car::linearHypothesis(
  model_qn_base,
  c(
    "Debt_GDP = 0",
    "L(Debt_GDP, 1) = 0",
    "L(Debt_GDP, 2) = 0"
  )
)

# Joint test: NPL
car::linearHypothesis(
  model_qn_base,
  c(
    "NPL = 0",
    "L(NPL, 1) = 0"
  )
)

# ==========================================
# Sum of distributed lag coefficients
# Model QN
# ==========================================

library(car)

# Debt/GDP: test whether sum of coefficients = 0
car::linearHypothesis(
  model_qn_base,
  "Debt_GDP + L(Debt_GDP, 1) + L(Debt_GDP, 2) = 0"
)

# NPL: test whether sum of coefficients = 0
car::linearHypothesis(
  model_qn_base,
  "NPL + L(NPL, 1) = 0"
)

# Calculate coefficient sums
b <- coef(model_qn_base)

debt_sum <- sum(b[c(
  "Debt_GDP",
  "L(Debt_GDP, 1)",
  "L(Debt_GDP, 2)"
)])

npl_sum <- sum(b[c(
  "NPL",
  "L(NPL, 1)"
)])

cat("Debt/GDP coefficient sum:", debt_sum, "\n")
cat("NPL coefficient sum:", npl_sum, "\n")


# ==========================================
# Sum of distributed lag coefficients
# Model QN
# ==========================================

library(car)

# Debt/GDP: test whether sum of coefficients = 0
car::linearHypothesis(
  model_qn_base,
  "Debt_GDP + L(Debt_GDP, 1) + L(Debt_GDP, 2) = 0"
)

# NPL: test whether sum of coefficients = 0
car::linearHypothesis(
  model_qn_base,
  "NPL + L(NPL, 1) = 0"
)

# Calculate coefficient sums
b <- coef(model_qn_base)

debt_sum <- sum(b[c(
  "Debt_GDP",
  "L(Debt_GDP, 1)",
  "L(Debt_GDP, 2)"
)])

npl_sum <- sum(b[c(
  "NPL",
  "L(NPL, 1)"
)])

cat("Debt/GDP coefficient sum:", debt_sum, "\n")
cat("NPL coefficient sum:", npl_sum, "\n")


# ==========================================
# 06_model_specification.R
# Ramsey RESET Test
# ==========================================

library(lmtest)

# Confirm fitted models are available
stopifnot(
  exists("auto_q"),
  exists("auto_n"),
  exists("auto_qn")
)

# Extract fitted ARDL models
model_q  <- auto_q$best_model
model_n  <- auto_n$best_model
model_qn <- auto_qn$best_model

# RESET test using fitted values
# powers = 2:3

reset_q <- resettest(
  model_q,
  power = 2:3,
  type = "fitted"
)

reset_n <- resettest(
  model_n,
  power = 2:3,
  type = "fitted"
)

reset_qn <- resettest(
  model_qn,
  power = 2:3,
  type = "fitted"
)

# Display results
cat("\nMODEL Q\n")
print(reset_q)

cat("\nMODEL N\n")
print(reset_n)

cat("\nMODEL QN\n")
print(reset_qn)


# ==========================================
# RESET Test: Baseline vs COVID Model
# ==========================================

library(lmtest)

# Baseline QN
reset_qn_base <- resettest(
  model_qn_base,
  power = 2:3,
  type = "fitted"
)

# QN with COVID dummy
reset_qn_covid <- resettest(
  model_qn_covid,
  power = 2:3,
  type = "fitted"
)

# Compare results
print(reset_qn_base)
print(reset_qn_covid)


# ==========================================
# 07_lag_sensitivity.R
# Quarterly Lag Sensitivity
# ==========================================

library(ARDL)
library(lmtest)

# Step 1: Select lag orders up to 4 quarters
auto_qn_lag4 <- ARDL::auto_ardl(
  GDP_Growth ~ Debt_GDP + NPL,
  data = ardl_data,
  max_order = c(4, 4, 4),
  selection = "AIC",
  grid = TRUE
  
  # ==========================================
  # 08_covid_sample_sensitivity.R
  # COVID-period sensitivity analysis
  # ==========================================
  
  library(lmtest)
  
  # Create explicit lagged variables on full timeline
  lag1 <- function(x) c(NA, head(x, -1))
  lag2 <- function(x) c(NA, NA, head(x, -2))
  
  df <- data.frame(
    Quarter = ardl_data$Quarter,
    GDP_Growth = ardl_data$GDP_Growth,
    GDP_L1 = lag1(ardl_data$GDP_Growth),
    Debt_GDP = ardl_data$Debt_GDP,
    Debt_L1 = lag1(ardl_data$Debt_GDP),
    Debt_L2 = lag2(ardl_data$Debt_GDP),
    NPL = ardl_data$NPL,
    NPL_L1 = lag1(ardl_data$NPL)
  )
  
  # Same baseline specification
  formula_qn <- GDP_Growth ~
    GDP_L1 + Debt_GDP + Debt_L1 +
    Debt_L2 + NPL + NPL_L1
  
  # Full sample
  df_full <- na.omit(df)
  
  model_full_lm <- lm(
    formula_qn,
    data = df_full
  )
  
  # Verify equivalence with ARDL baseline
  print(
    all.equal(
      unname(coef(model_full_lm)),
      unname(coef(model_qn_base)),
      tolerance = 1e-6
    )
  )
  
  # Exclude 2020Q1 to 2021Q4 observations
  # Lags remain based on the original timeline
  df_excovid <- subset(
    df_full,
    !(Quarter >= "2020Q1" &
        Quarter <= "2021Q4")
  )
  
  model_excovid <- lm(
    formula_qn,
    data = df_excovid
  )
  
  # Compare sample sizes
  nobs(model_full_lm)
  nobs(model_excovid)
  
  # Compare estimates
  summary(model_excovid)
  
  # RESET
  resettest(
    model_excovid,
    power = 2:3,
    type = "fitted"
  )
  
  # Heteroskedasticity
  bptest(model_excovid)
  
)

# Step 2: Selected lag order
cat("Selected ARDL order:\n")
print(auto_qn_lag4$best_order)

# Step 3: Estimated coefficients
model_qn_lag4 <- auto_qn_lag4$best_model
summary(model_qn_lag4)

# Step 4: Sample size
nobs(model_qn_lag4)

# Step 5: RESET test
reset_qn_lag4 <- lmtest::resettest(
  model_qn_lag4,
  power = 2:3,
  type = "fitted"
)

print(reset_qn_lag4)

# Step 6: Serial correlation
lmtest::bgtest(
  model_qn_lag4,
  order = 4
)

# Step 7: Heteroskedasticity
lmtest::bptest(model_qn_lag4)


# ==========================================
# 09_covid_interactions.R
# COVID structural-change sensitivity
# ==========================================

library(lmtest)
library(car)

# Use the existing full-sample lagged dataset
df_interact <- df_full

# COVID period
df_interact$COVID <- as.integer(
  df_interact$Quarter >= "2020Q1" &
    df_interact$Quarter <= "2021Q4"
)

# Interactions with current debt variables
df_interact$Debt_COVID <-
  df_interact$Debt_GDP * df_interact$COVID

df_interact$NPL_COVID <-
  df_interact$NPL * df_interact$COVID

# Baseline plus COVID and interactions
model_interact <- lm(
  GDP_Growth ~ GDP_L1 +
    Debt_GDP + Debt_L1 + Debt_L2 +
    NPL + NPL_L1 +
    COVID + Debt_COVID + NPL_COVID,
  data = df_interact
)

summary(model_interact)

# Joint test of the two interaction terms
car::linearHypothesis(
  model_interact,
  c(
    "Debt_COVID = 0",
    "NPL_COVID = 0"
  )
)

# Specification test
lmtest::resettest(
  model_interact,
  power = 2:3,
  type = "fitted"
)

# Heteroskedasticity test
lmtest::bptest(model_interact)

# ==========================================
# 10_robust_inference.R
# HC3 Robust Joint Hypothesis Test
# ==========================================

library(car)
library(sandwich)
library(lmtest)

# Step 1: HC3 robust covariance
vcov_hc3 <- sandwich::vcovHC(
  model_interact,
  type = "HC3"
)


# ==========================================
# 11_variable_structure.R
# Inspect variables and data definitions
# ==========================================

# Dataset structure
str(data)

# Column names
names(data)

# First and last observations
head(data, 5)
tail(data, 5)

# NPL source and splice information
table(data$NPL_Series_Source, useNA = "ifany")
table(data$NPL_Splice_Flag, useNA = "ifany")

# Debt/GDP and GDP Growth correlation
cor(
  data$Household_Debt_GDP_pct,
  data$Real_GDP_YoY_pct,
  use = "complete.obs"
)


# Step 2: Robust coefficient tests
lmtest::coeftest(
  model_interact,
  vcov. = vcov_hc3
)

# Step 3: Robust joint test
car::linearHypothesis(
  model_interact,
  c(
    "Debt_COVID = 0",
    "NPL_COVID = 0"
  ),
  vcov. = vcov_hc3,
  test = "F"
)

capture.output(
  for (nm in names(unit_root_tests)) {
    cat("\n==========", nm, "==========\n")
    show(summary(unit_root_tests[[nm]]))
  },
  file = "research_outputs/unit_root_test_details.txt"
)




