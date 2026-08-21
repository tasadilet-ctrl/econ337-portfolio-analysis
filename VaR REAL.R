# install.packages(c("readxl", "dplyr", "ggplot2", "scales",
#                    "rugarch", "xts", "PerformanceAnalytics"))

library(readxl)
library(dplyr)
library(ggplot2)
library(scales)
library(rugarch)
library(xts)
library(PerformanceAnalytics)

file <- "Markowitz and CAPM.xlsx"


# The log daily returns are in columns F:H.
# skip = 3 means Excel row 4 becomes the first imported row.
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
  PFE  = 0.0
)

# Normalize in case of tiny rounding issues
weights <- weights / sum(weights)

# Portfolio log return series
R <- as.matrix(returns[, c("r_NVDA", "r_WMT", "r_PFE")])
port_ret <- as.numeric(R %*% weights)

returns$port_ret <- port_ret


# 1) Historical VaR 95%
# -----------------------------
alpha <- 0.05

# 5th percentile of returns
q_hist <- unname(quantile(port_ret, probs = alpha, na.rm = TRUE))

# VaR reported as a positive loss number
VaR_hist_95 <- -q_hist


# 2) Parametric VaR 95% (Normal)
# -----------------------------
mu_hat    <- mean(port_ret, na.rm = TRUE)
sigma_hat <- sd(port_ret, na.rm = TRUE)

q_param <- qnorm(alpha, mean = mu_hat, sd = sigma_hat)
VaR_param_95 <- -q_param

# -----------------------------
# 3) GARCH VaR 95%
# -----------------------------
# rugarch is more stable if returns are in percent
port_ret_pct <- port_ret * 100

spec <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "norm"
)

fit <- ugarchfit(spec = spec, data = port_ret_pct, solver = "hybrid")

# 1-day-ahead conditional forecast
fcst <- ugarchforecast(fit, n.ahead = 1)

mu_garch    <- as.numeric(fitted(fcst)[1])   # in percent
sigma_garch <- as.numeric(sigma(fcst)[1])    # in percent

# 5% left-tail forecast return
q_garch_pct <- qnorm(alpha, mean = mu_garch, sd = sigma_garch)

# Convert back to decimal return units
q_garch <- q_garch_pct / 100
VaR_garch_95 <- -q_garch


V0 <- 200000

VaR_hist_95_amt   <- V0 * VaR_hist_95
VaR_param_95_amt  <- V0 * VaR_param_95
VaR_garch_95_amt  <- V0 * VaR_garch_95

# -----------------------------
# Print results
cat("Historical VaR 95% (return):", round(VaR_hist_95, 6), "\n")
cat("Parametric VaR 95% (return):", round(VaR_param_95, 6), "\n")
cat("GARCH VaR 95% (return):     ", round(VaR_garch_95, 6), "\n\n")

cat("Historical VaR 95% ($):", round(VaR_hist_95_amt, 2), "\n")
cat("Parametric VaR 95% ($):", round(VaR_param_95_amt, 2), "\n")
cat("GARCH VaR 95% ($):     ", round(VaR_garch_95_amt, 2), "\n\n")

# -----------------------------
# 4) Plot the returns distribution with VaR cutoffs

# Quantora benchmark VaR (reported as positive loss)
quantora_garch_var <- 0.05641147

plot_df <- data.frame(port_ret = port_ret)

var_lines <- data.frame(
  method = c("Historical 95%", "Parametric 95%", "GARCH 95%", "Quantora GARCH VaR"),
  cutoff = c(q_hist, q_param, q_garch, -quantora_garch_var),
  label  = c(
    paste0("Hist: ", percent(VaR_hist_95, accuracy = 0.01)),
    paste0("Param: ", percent(VaR_param_95, accuracy = 0.01)),
    paste0("GARCH: ", percent(VaR_garch_95, accuracy = 0.01)),
    paste0("Quantora: ", percent(quantora_garch_var, accuracy = 0.01))
  ),
  color = c("black", "blue", "darkgreen", "red")
)

ggplot(plot_df, aes(x = port_ret)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 50, fill = "grey80", color = "white") +
  geom_density(linewidth = 1) +
  geom_vline(data = var_lines,
             aes(xintercept = cutoff, color = method, linetype = method),
             linewidth = 1) +
  geom_text(
    data = var_lines,
    aes(x = cutoff, y = 2, label = label, color = method),
    angle = 90, vjust = -0.4, hjust = 0, size = 3.5,
    inherit.aes = FALSE,
    show.legend = FALSE
  ) +
  scale_color_manual(values = c(
    "Historical 95%" = "black",
    "Parametric 95%" = "blue",
    "GARCH 95%" = "darkgreen",
    "Quantora GARCH VaR" = "red"
  )) +
  scale_x_continuous(labels = percent_format(accuracy = 0.1)) +
  labs(
    title = "Portfolio Log-Return Distribution with 95% VaR Cutoffs",
    x = "Daily portfolio log return",
    y = "Density",
    color = "VaR",
    linetype = "VaR"
  ) +
  theme_minimal()

#####

MAR <- 0

mean_ret <- mean(port_ret, na.rm = TRUE)
mean_ret
downside_dev <- sqrt(mean(pmin(port_ret - MAR, 0)^2, na.rm = TRUE))
downside_dev

sortino_ratio_daily <- (mean_ret - 0.0363) / downside_dev
sortino_ratio_annual <- sortino_ratio_daily * sqrt(252)

cat("Sortino Ratio (daily):", round(sortino_ratio_daily, 6), "\n")
cat("Sortino Ratio (annualized):", round(sortino_ratio_annual, 6), "\n")

#Historical VaR (99%)
alpha <- 0.01

q_hist_99 <- quantile(port_ret, probs = alpha, na.rm = TRUE)
VaR_hist_99 <- -as.numeric(q_hist_99)

cat("Historical VaR 99%:", round(VaR_hist_99, 6), "\n")
