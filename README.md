# OncoDash R

Oncology research analysis suite combining clinical statistics (SPSS-like workflows) with molecular genomics modules (oncoprint, heatmaps, DE, pathway, biomarkers, CNV).

## Requirements

- R >= 4.1.0
- Windows users: Rtools recommended for Bioconductor packages (ComplexHeatmap, DESeq2, etc.)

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

# Bioconductor molecular packages
if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager")
BiocManager::install(c("maftools", "ComplexHeatmap", "DESeq2", "limma", "clusterProfiler"))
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
global.R           # Theme, helpers, tiered dependency loading
R/                 # dependencies.R, startup_check.R, genomic_helpers.R
modules/           # Shiny modules (clinical + genomics)
www/               # Static assets (custom.css, theme_manager.js)
tests/testthat/    # Startup and genomic validation tests
```

## Sidebar Sections

- **Data**: Clinical import/transform + Genomic Import (MAF, expression, clinical, CNV, GMT)
- **Analyze / Survival**: Existing clinical modules (gated by clinical tier packages)
- **Genomics**: Oncoprint, Heatmap, DE, Pathway, Biomarkers, CNV (gated by molecular packages)
- **System Status**: Package matrix, install commands, module availability
- **Export**: CSV/Excel/RDS, ZIP bundle, Word report stub, batch runner

## Testing

```r
install.packages("testthat")
testthat::test_dir("tests/testthat")
```

Tests skip automatically when Bioconductor packages are not installed.

## Troubleshooting

1. **App won't launch**: Open R console, check critical packages. Install commands appear in blocking UI or System Status tab.
2. **Genomics tabs missing**: Install molecular tier packages via BiocManager.
3. **Heatmap fallback**: If ComplexHeatmap unavailable, pheatmap is used automatically.
