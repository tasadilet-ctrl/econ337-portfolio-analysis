# Portfolio Analysis — ECON 337

Empirical finance group project analyzing a 3-stock portfolio (NVDA, WMT, PFE) using the Single Index Model, Markowitz mean-variance optimization, CAPM, and Value at Risk. Team: Adilet Tasbolat, Aisultan Shyrynkhanov, Aldiyar Ramazanov, Kamilla Kasteyeva, Yerkebulan Khassenov.

**Summary (from the report):** 27 securities screened, 57 transactions over Jan 17 – Apr 19, 23% portfolio return.

## Contents

- [`ECON 337_Group2.pdf`](ECON%20337_Group2.pdf) — the full report: portfolio overview, Single Index Model, Markowitz optimization, CAPM, and VaR
- [`Markowitz and CAPM.xlsx`](Markowitz%20and%20CAPM.xlsx) — adjusted close prices and log returns for NVDA/WMT/PFE, the Markowitz mean-variance optimization, CAPM regressions per stock, and portfolio-level Sharpe/Treynor/Jensen's alpha
- [`Single Index Model.xlsx`](Single%20Index%20Model.xlsx) — Single Index Model regressions against VOO (S&P 500 proxy) with residual analysis, per stock
- [`VaR REAL.R`](VaR%20REAL.R) — risk analysis comparing three VaR methodologies: historical, parametric (normal), and GARCH-based (95% confidence), plus the Sortino ratio and historical VaR at 99%
- [`VaR REAL copy.R`](VaR%20REAL%20copy.R) — a second risk-analysis pass: risk-free-rate-adjusted Sortino ratio, historical VaR and Expected Shortfall at 99%, cross-checked against the `PerformanceAnalytics` package's built-in `VaR()`/`ES()` functions

Both R scripts read from the `Markowitz` sheet of `Markowitz and CAPM.xlsx`.
