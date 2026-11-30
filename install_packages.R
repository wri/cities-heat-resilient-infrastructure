#!/usr/bin/env Rscript

options(repos = c(CRAN = "https://cloud.r-project.org"))

# fs, systemfonts, ragg, textshaping, xml2, curl, openssl, and arrow all need
# system dev libraries (libuv, freetype, fontconfig, harfbuzz, fribidi,
# libxml2, libcurl, openssl, arrow) to compile from source. chri.yml installs
# prebuilt conda binaries for these so they're already satisfied here; this
# is just a fallback in case fs still needs to build from source.
if (identical(Sys.getenv("USE_BUNDLED_LIBUV"), "")) {
  Sys.setenv(USE_BUNDLED_LIBUV = "1")
}

cran_packages <- c(
  "R.utils",
  "RANN",
  "geoarrow",
  "here",
  "lidR",
  "optparse",
  "paws",
  "sfarrow",
  "withr",
  "yaml",
  "pak"
)

install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message("Installing ", pkg, " ...")
    tryCatch(
      install.packages(pkg),
      error = function(e) message("Failed to install ", pkg, ": ", conditionMessage(e))
    )
  } else {
    message("Already installed: ", pkg)
  }
}

invisible(lapply(cran_packages, install_if_missing))

pak::pkg_install("tidyverse")

message("\nR dependency installation complete.")
message("Environment is ready for run-scenarios.R and sourced workflow scripts.")
