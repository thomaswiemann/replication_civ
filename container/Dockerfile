# syntax=docker/dockerfile:1
# R 4.5.3 + CRAN and GitHub-pinned packages for replication_civ.
# Built by .github/workflows/container.yml or container/build.sh.

FROM rocker/r-ver:4.5.3

ENV R_LIBS_USER=/usr/local/lib/R/site-library

# --- Layer 1: system libraries ------------------------------------------------
RUN apt-get update && apt-get install -y --no-install-recommends \
    git \
    libcurl4-openssl-dev libssl-dev libxml2-dev zlib1g-dev \
    libpng-dev libjpeg-dev libtiff-dev libfontconfig1-dev libfreetype6-dev \
    libharfbuzz-dev libfribidi-dev libcairo2-dev \
    && rm -rf /var/lib/apt/lists/*

# --- Layer 2: sparse-matrix / glm toolchain -----------------------------------
RUN install2.r --error --skipinstalled -n 4 \
    Matrix MASS \
    && rm -rf /tmp/downloaded_packages

# --- Layer 3: IV / ML / application stack -------------------------------------
RUN install2.r --error --skipinstalled -n 4 \
    hdm glmnet ranger xgboost \
    AER \
    dplyr \
    ggplot2 \
    readstata13 \
    Ckmeans.1d.dp \
    Formula numDeriv remotes \
    && rm -rf /tmp/downloaded_packages

# --- Layer 4: GitHub-pinned packages ------------------------------------------
# kcmeans @ b02a5a5
# civ     @ 8b14247
# ManyIV  @ 0b82852
RUN Rscript -e 'remotes::install_github("thomaswiemann/kcmeans@b02a5a59191989d2bdec6ee50a355988b53cb81f", upgrade = "never")' \
 && Rscript -e 'remotes::install_github("thomaswiemann/civ@8b14247233c27b2943b6e8a95772aecd657489a2", upgrade = "never")' \
 && Rscript -e 'remotes::install_github("kolesarm/ManyIV@0b82852cd2cbd6f48b0223be01443ef5443566b2", upgrade = "never")'

# --- Labels -------------------------------------------------------------------
ARG IMAGE_TAG=latest
LABEL org.opencontainers.image.source="https://github.com/thomaswiemann/replication_civ"
LABEL org.opencontainers.image.description="R 4.5.3 + GitHub-pinned kcmeans/civ + ManyIV for replication_civ"
LABEL replication_civ.image.tag="${IMAGE_TAG}"
