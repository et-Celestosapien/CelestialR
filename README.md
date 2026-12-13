# Celestial R

Clinical and radiation oncology research analysis suite: SPSS-like descriptive/inferential statistics, a full survival-analysis toolkit, propensity score matching, and study-design tools (dose-toxicity, CTCAE reporting, CONSORT flow, sample size, prognostic nomograms) aimed at retrospective and experimental oncology publications.

## Install and run

The scripts in `install/` install R if it is missing, then start the app. See [install/README.md](install/README.md).

| OS | Run | Password prompt |
|----|-----|-----------------|
| Windows | `install\windows.cmd` | none |
| macOS | `install/macos.command` | once, if R is missing |
| Linux | `bash install/linux.sh` | once, if R is missing |

With R 4.1+ already installed: `shiny::runApp()` from the project folder.

## Dependency Management (Core + On-Demand)

Only core packages (`shiny`, `shinydashboard`, `shinycssloaders`, `shinyWidgets`, `shinyjs`, `DT`, `dplyr`, `tidyr`, `ggplot2`, `survival`, `broom`, `gt`, `haven`, `readxl`) are loaded at startup for fast launch.

All sidebar tabs are always visible. When you first open an analysis tab whose extra packages are not yet installed (or run PSM with `optimal`, `full`, or `genetic` matching), Celestial R prompts you with the exact package list (including missing dependencies) and installs them on confirmation.

```bash
# Install core startup packages only (fast first-time setup)
Rscript scripts/install-dependencies.R . core

# Or pre-install all core + analysis packages
Rscript scripts/install-dependencies.R . missing
```

On Windows and macOS, binary packages are used by default. On Linux, Posit Package Manager (`https://packagemanager.posit.co/cran/__linux__/<codename>/latest`) is used automatically when the distro codename is present in `/etc/os-release`, falling back to CRAN otherwise.

### Environment Variables

| Variable | Default | Description |
|----------|---------|-------------|
| `CELESTIAL_ALLOW_INSTALL` | `false` | Set to `true` in development to auto-install missing **core** packages at startup. On-demand installs confirmed in the UI dialog are always allowed. |

## Project Structure

```
app.R              # Entry point with single-pass module load + on-demand package installer
global.R           # Theme, shared helpers, core startup package loading
R/                 # dependencies.R, startup_check.R, manuscript & stat helpers
modules/           # Shiny modules (clinical statistics + survival + study design)
scripts/           # check-environment.R, install-dependencies.R, launch-app.R
www/               # Static assets (custom.css, theme_manager.js)
tests/testthat/    # Dependency, startup, and helper validation tests
```

## Sidebar Sections

- **Data**: Import & Preview, Data Editor (SPSS-style Variable View and Data View, `.sav` export; SPSS measure level is not saved), Transform
- **Analyze**: Descriptives, Cross-Tabs, Compare Means, Correlation, Logistic Regression
- **Survival**: KM Curves, Cox Regression, PH Assumption, Competing Risks, Landmark, RMST, Subgroup Analysis, Nomogram
- **Causal & Design**: Propensity Score Matching, CONSORT Flow & Arm Balance, Sample Size / Power
- **Toxicity**: Dose-Response / Toxicity Correlation, CTCAE Adverse Event Summary
- **Oncology**: Response Plots
- **System Status**: Package matrix, install commands, module availability
- **Export**: CSV/Excel/RDS, Word report stub

## Testing

```bash
Rscript tests/testthat.R
```

Tests skip automatically when an optional on-demand package is not installed.

## Troubleshooting

1. **App won't launch**: Open R console, check core packages (`Rscript scripts/check-environment.R .`). Install commands appear in the blocking UI or System Status tab.
2. **Analysis asks to install packages**: Click **Download and install** in the dialog, or pre-install all packages via `Rscript scripts/install-dependencies.R . missing`.
