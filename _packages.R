# _packages.R

# required packages
packages <- c(
  "haven",
  "tidyverse",
  "lubridate",
  "tsibble",
  "forecast",
  "fable",
  "zoo",
  "devtools",
  "seasonal",
  "MASS",
  "urca",
  "MTS",
  "vars",
  "lmtest",
  "tseries",
  "readxl",
  "mFilter",
  "gets",
  "FinTS",
  "ggpubr",
  "ggfortify",
  "patchwork",
  "scales"
)

installed_packages <- rownames(installed.packages())

# install
for (pkg in packages) {
  if (!pkg %in% installed_packages) {
    install.packages(pkg)
  }
}

# load
invisible(lapply(packages, library, character.only = TRUE))
