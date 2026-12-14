# check package and install other package for our project
options(timeout = 300)

pkg_list <- c("tidyverse", "readr", "corrplot", "caTools",
              "caret", "cluster", "factoextra", "scales", "car", "e1071")

# identifying pkgs that are not currently installed
installed_pkgs <- rownames(installed.packages())
missing_pkgs <- pkg_list[!pkg_list %in% installed_pkgs]

# install that pkg
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, dependencies = c("Depends", "Imports", "LinkingTo"))
}

# load all pkgs
for (p in pkg_list) {
  library(p, character.only = TRUE)
}

cat("All packages loaded successfully!\n")