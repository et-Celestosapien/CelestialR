# OncoDash R

Clinical and radiation oncology research analysis suite: SPSS-like descriptive/inferential statistics, a full survival-analysis toolkit, propensity score matching, and study-design tools (dose-toxicity, CTCAE reporting, CONSORT flow, sample size, prognostic nomograms) aimed at retrospective and experimental oncology publications.

## Requirements

- R >= 4.1.0

## Quick Start

```r
# From project directory
shiny::runApp("X:/GIT/R Analysis App")
# or
source("app.R")
```

## Dependency Management (renv)

```r
install.packages("renv")
renv::init()   # creates renv.lock
renv::snapshot()
```

### Environment Variables

| Variable | Default | Description |
|----------|---------|-------------|
| `ONCODASH_ALLOW_INSTALL` | `false` | Set to `true` in development to auto-install missing packages |

Production deployments should keep auto-install **disabled** and use `renv.lock` + System Status panel for missing package diagnostics.

## Project Structure

```
app.R              # Entry point with path-safe startup + health gate
global.R           # Theme, shared helpers, tiered dependency loading
R/                 # dependencies.R, startup_check.R, manuscript helpers
modules/           # Shiny modules (clinical statistics + survival + study design)
www/               # Static assets (custom.css, theme_manager.js)
tests/testthat/    # Startup and helper validation tests
```

## Sidebar Sections

- **Data**: Import & Preview, Transform
- **Analyze**: Descriptives, Cross-Tabs, Compare Means, Correlation, Logistic Regression
- **Survival**: KM Curves, Cox Regression, PH Assumption, Competing Risks, Landmark, RMST, Subgroup Analysis, Nomogram
- **Causal & Design**: Propensity Score Matching, CONSORT Flow & Arm Balance, Sample Size / Power
- **Toxicity**: Dose-Response / Toxicity Correlation, CTCAE Adverse Event Summary
- **Oncology**: Response Plots
- **System Status**: Package matrix, install commands, module availability
- **Export**: CSV/Excel/RDS, ZIP bundle, Word report stub, batch runner

## Testing

```r
install.packages("testthat")
testthat::test_dir("tests/testthat")
```

Tests skip automatically when an optional clinical-tier package is not installed.

## Troubleshooting

1. **App won't launch**: Open R console, check critical packages. Install commands appear in blocking UI or System Status tab.
2. **Clinical tabs missing**: Install clinical-tier packages listed in System Status.
