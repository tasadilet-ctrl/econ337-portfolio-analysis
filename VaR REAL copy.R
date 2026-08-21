# install.packages(c("readxl", "dplyr", "ggplot2", "scales", "PerformanceAnalytics", "xts"))

library(readxl)
library(dplyr)
library(ggplot2)
library(scales)
library(PerformanceAnalytics)
library(xts)

# =========================
# 1) Read portfolio returns
# =========================
file <- "Markowitz and CAPM.xlsx"

raw <- read_excel(file, sheet = "Markowitz", skip = 3, col_names = FALSE)

returns <- raw %>%
  transmute(
    Date   = as.Date(...1),
    r_NVDA = as.numeric(...6),
    r_WMT  = as.numeric(...7),
    r_PFE  = as.numeric(...8)
  ) %>%
  na.omit()

# Portfolio weights
weights <- c(
  NVDA = 0.411799603990412,
  WMT  = 0.588200395659877,
  PFE  = 0
)

weights <- weights / sum(weights)

# Portfolio log daily return
R <- as.matrix(returns[, c("r_NVDA", "r_WMT", "r_PFE")])
port_ret <- as.numeric(R %*% weights)

returns$port_ret <- port_ret

# =========================
# 2) Risk-free rate
# =========================
# Given annual risk-free rate:
rf_annual <- 0.0363

# Convert annual effective rate to daily effective rate
rf_daily <- (1 + rf_annual)^(1/252) - 1
rf_daily

# =========================
# 3) Sortino Ratio
# =========================
# Manual calculation using MAR = daily risk-free rate
MAR <- rf_daily

mean_ret_daily <- mean(port_ret, na.rm = TRUE)
mean_ret_daily

downside_dev <- sqrt(mean(pmin(port_ret - MAR, 0)^2, na.rm = TRUE))
downside_dev

sortino_daily <- (mean_ret_daily - MAR) / downside_dev
sortino_annual <- sortino_daily * sqrt(252)
sortino_annual

# =========================
# 4) Historical VaR 99% and ES 99%
# =========================
alpha <- 0.01

# VaR cutoff in return space (negative threshold)
q_var_99 <- unname(quantile(port_ret, probs = alpha, na.rm = TRUE))

# Report VaR as positive loss magnitude
VaR_99_hist <- -q_var_99
VaR_99_hist

# Expected Shortfall: average of returns worse than or equal to VaR cutoff
ES_99_hist <- -mean(port_ret[port_ret <= q_var_99], na.rm = TRUE)
ES_99_hist

# =========================
# 5) Optional dollar values
# =========================
V0 <- 200000   # change if needed

VaR_99_hist_amt <- V0 * VaR_99_hist
ES_99_hist_amt  <- V0 * ES_99_hist

# =========================
# 6) Presentable summary table
# =========================
results_table <- data.frame(
  Measure = c(
    "Daily Sortino Ratio",
    "Annualized Sortino Ratio",
    "Historical VaR (99%)",
    "Historical ES (99%)",
    "Historical VaR (99%) in $",
    "Historical ES (99%) in $"
  ),
  Value = c(
    round(sortino_daily, 6),
    round(sortino_annual, 6),
    round(VaR_99_hist, 6),
    round(ES_99_hist, 6),
    round(VaR_99_hist_amt, 2),
    round(ES_99_hist_amt, 2)
  )
)

print(results_table, row.names = FALSE)

# =========================
# 7) Nicely formatted console output
# =========================
cat("Portfolio Risk Summary\n")
cat("----------------------\n")
cat("Risk-free rate (annual): ", round(rf_annual * 100, 2), "%\n", sep = "")
cat("Risk-free rate (daily):  ", round(rf_daily * 100, 4), "%\n\n", sep = "")

cat("Sortino Ratio (daily):      ", round(sortino_daily, 6), "\n", sep = "")
cat("Sortino Ratio (annualized): ", round(sortino_annual, 6), "\n\n", sep = "")

cat("Historical VaR 99%: ", round(VaR_99_hist, 6),
    "  (", percent(VaR_99_hist, accuracy = 0.01), ")\n", sep = "")
cat("Historical ES 99%:  ", round(ES_99_hist, 6),
    "  (", percent(ES_99_hist, accuracy = 0.01), ")\n\n", sep = "")

cat("Historical VaR 99% in $: ", round(VaR_99_hist_amt, 2), "\n", sep = "")
cat("Historical ES 99% in $:  ", round(ES_99_hist_amt, 2), "\n", sep = "")

# =========================
# 8) Distribution plot with VaR and ES
# =========================
plot_df <- data.frame(port_ret = port_ret)

risk_lines <- data.frame(
  Metric = c("VaR 99%", "ES 99%"),
  x = c(-VaR_99_hist, -ES_99_hist),
  label = c(
    paste0("VaR 99% = ", percent(VaR_99_hist, accuracy = 0.01)),
    paste0("ES 99% = ", percent(ES_99_hist, accuracy = 0.01))
  )
)

ggplot(plot_df, aes(x = port_ret)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 50, fill = "grey80", color = "white") +
  geom_density(linewidth = 1) +
  geom_vline(data = risk_lines,
             aes(xintercept = x, linetype = Metric),
             linewidth = 1) +
  geom_text(
    data = risk_lines,
    aes(x = x, y = 3, label = label),
    angle = 90, vjust = -0.4, hjust = 0,
    size = 3.5, inherit.aes = FALSE
  ) +
  scale_x_continuous(labels = percent_format(accuracy = 0.1)) +
  labs(
    title = "Portfolio Return Distribution with 99% VaR and ES",
    x = "Daily portfolio log return",
    y = "Density",
    linetype = "Risk measure"
  ) +
  theme_minimal()

# =========================
# 9) Optional package-based verification
# =========================
cat("\nPackage check:\n")
print(VaR(port_xts, p = 0.99, method = "historical"))
print(ES(port_xts, p = 0.99, method = "historical"))
print(sortino_pa)