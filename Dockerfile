# Build environment for the Insurance 101 deck.
# Base image pinned by digest; R packages from a dated Posit Public Package Manager snapshot.
FROM docker.io/rocker/tidyverse:4.6.2@sha256:793648989b789704380e1f72c61d6aa8a58fb1591066329659f3094a4e9e590e

ARG CRAN_SNAPSHOT=https://p3m.dev/cran/__linux__/resolute/2026-11-16

RUN install2.r --error -r ${CRAN_SNAPSHOT} \
    cowplot \
    ggforce \
  && echo "options(repos = c(CRAN = '${CRAN_SNAPSHOT}'))" >> /usr/local/lib/R/etc/Rprofile.site

# Smoke test: install2.r exits 0 even when a package installs but cannot load, so load every
# package the deck may use and assert the toolchain versions. Any failure fails the build.
RUN Rscript -e ' \
    stopifnot(getRversion() == "4.6.2"); \
    stopifnot(getOption("repos")[["CRAN"]] == Sys.getenv("CRAN_SNAPSHOT")); \
    pkgs <- c("cowplot", "dplyr", "ggforce", "ggplot2", "glue", "knitr", "ragg", "rmarkdown", \
              "scales", "tibble", "tidyr", "tidyverse"); \
    for (p in pkgs) { \
      suppressPackageStartupMessages(library(p, character.only = TRUE)); \
      cat(sprintf("%-10s %s\n", p, as.character(packageVersion(p)))) \
    }' \
  && quarto --version \
  && test "$(quarto --version)" = "1.10.19"

ARG BUILD_DATE

LABEL org.opencontainers.image.source="https://github.com/kaybenleroll/insurance_101" \
      org.opencontainers.image.authors="Mick Cooney" \
      org.opencontainers.image.licenses="MIT" \
      org.label-schema.build-date=$BUILD_DATE

WORKDIR /home/rstudio/work
