# OncoDash R — Shiny oncology analysis suite
#
# Build:
#   docker build -t oncodash-r .
#
# Run:
#   docker run --rm -p 3838:3838 oncodash-r
#
# Open http://localhost:3838

FROM rocker/r-ver:4.5.3

ARG DEBIAN_FRONTEND=noninteractive

# System libraries for CRAN + Bioconductor packages (DESeq2, ComplexHeatmap, etc.)
RUN apt-get update -qq && apt-get install -y --no-install-recommends \
    build-essential \
    cmake \
    gfortran \
    imagemagick \
    libblas-dev \
    liblapack-dev \
    libopenblas-dev \
    libbz2-dev \
    libcairo2-dev \
    libcurl4-openssl-dev \
    libfontconfig1-dev \
    libfreetype6-dev \
    libfribidi-dev \
    libgit2-dev \
    libgmp-dev \
    libglpk-dev \
    libharfbuzz-dev \
    libhdf5-dev \
    libicu-dev \
    libjpeg-dev \
    liblzma-dev \
    libmagick++-dev \
    libmpfr-dev \
    libnetcdf-dev \
    libpango1.0-dev \
    libpng-dev \
    libssl-dev \
    libtiff-dev \
    libudunits2-dev \
    libuv1-dev \
    libxml2-dev \
    pandoc \
    pkg-config \
    zlib1g-dev \
  && rm -rf /var/lib/apt/lists/*

# V8 (juicyjuice/gt) and renv downloads during image build
ENV DOWNLOAD_STATIC_LIBV8=1
ENV RENV_DOWNLOADS_METHOD=auto

WORKDIR /app

# Copy dependency metadata first for better layer caching
COPY renv.lock renv.lock
COPY renv/activate.R renv/activate.R
COPY renv/settings.json renv/settings.json
COPY .Rprofile .Rprofile
COPY DESCRIPTION DESCRIPTION
COPY R/dependencies.R R/dependencies.R
COPY scripts/install-dependencies.R scripts/install-dependencies.R

# Install all package tiers (critical + clinical + molecular).
# Use "locked" instead of "missing" once renv.lock pins the full environment.
# Retry once after clearing partial source downloads (common on flaky networks).
RUN Rscript scripts/install-dependencies.R /app missing || \
    (rm -rf /root/.cache/R/renv/source/repository && \
     Rscript scripts/install-dependencies.R /app missing)

# Application source
COPY app.R global.R ./
COPY modules/ modules/
COPY R/ R/
COPY www/ www/
COPY assets/ assets/
COPY scripts/launch-app.R scripts/launch-app.R

ENV ONCODASH_ALLOW_INSTALL=false
ENV RENV_PATHS_CACHE=/app/renv/cache

EXPOSE 3838

# Bind on all interfaces so the app is reachable outside the container
CMD ["Rscript", "scripts/launch-app.R", "/app", "0.0.0.0", "3838", "FALSE"]
