
# ==========================================
# Thailand Household Debt Research
# 02 - Exploratory Data Analysis
# ==========================================

# Load data from script 01
source("02_R_Scripts/01_import_data.R")

library(ggplot2)

# Create quarterly time index
data$Time <- seq_len(nrow(data))

# Set common quarter labels
quarter_breaks <- seq(1, nrow(data), by = 4)
quarter_labels <- data$Quarter[quarter_breaks]

# ==========================================
# Graph 1: Log Real GDP
# ==========================================

p_gdp <- ggplot(
  data,
  aes(x = Time, y = Ln_Real_GDP)
) +
  geom_line(color = "steelblue", linewidth = 1) +
  scale_x_continuous(
    breaks = quarter_breaks,
    labels = quarter_labels
  ) +
  labs(
    title = "Thailand: Log Real GDP",
    subtitle = "2013Q1-2025Q2",
    x = "Quarter",
    y = "Log Real GDP"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_gdp)

ggsave(
  "05_Results/01_log_real_gdp.png",
  plot = p_gdp,
  width = 10,
  height = 6,
  dpi = 300
)

# ==========================================
# Graph 2: Household Debt / GDP
# ==========================================

p_debt <- ggplot(
  data,
  aes(x = Time, y = Household_Debt_GDP_pct)
) +
  geom_line(color = "steelblue", linewidth = 1) +
  scale_x_continuous(
    breaks = quarter_breaks,
    labels = quarter_labels
  ) +
  labs(
    title = "Thailand: Household Debt to GDP",
    subtitle = "2013Q1-2025Q2",
    x = "Quarter",
    y = "Household Debt / GDP (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_debt)

ggsave(
  "05_Results/02_household_debt_gdp.png",
  plot = p_debt,
  width = 10,
  height = 6,
  dpi = 300
)

# ==========================================
# Graph 3: Household NPL
# ==========================================

p_npl <- ggplot(
  data,
  aes(x = Time, y = Household_NPL_pct)
) +
  geom_line(color = "firebrick", linewidth = 1) +
  scale_x_continuous(
    breaks = quarter_breaks,
    labels = quarter_labels
  ) +
  labs(
    title = "Thailand: Household NPL Ratio",
    subtitle = "2013Q1-2025Q2",
    x = "Quarter",
    y = "Household NPL (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_npl)

ggsave(
  "05_Results/03_household_npl.png",
  plot = p_npl,
  width = 10,
  height = 6,
  dpi = 300
)
