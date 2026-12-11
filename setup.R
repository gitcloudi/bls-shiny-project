# Automated setup script (from the course ER Injuries template)
# Run once with: source("setup.R")
# 1. Detects R packages used in app.R and installs any missing ones locally.
# 2. Updates renv.lock so Posit Connect Cloud can install the same dependencies.

if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv")
}

# Warn if local R version is outside Posit Connect Cloud's supported range
r_ver <- getRversion()
if (r_ver < "4.1.0") {
  stop("R >= 4.1.0 is required (app.R uses the native pipe |>). Current R: ", r_ver)
}
if (r_ver > "4.6.0") {
  warning(
    "Your local R version (", r_ver, ") is newer than Posit Connect Cloud's ",
    "documented range (4.0.0-4.6.0). After this script finishes, open renv.lock ",
    "and change the top-level \"R\": {\"Version\": ...} to \"4.5.3\" before pushing.",
    call. = FALSE
  )
}

# Detect dependencies from app files and install any missing packages locally
deps <- unique(renv::dependencies(progress = FALSE)$Package)
installed <- rownames(installed.packages())
missing_pkgs <- setdiff(deps, installed)

if (length(missing_pkgs) > 0) {
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs)
} else {
  message("All required packages are already installed locally.")
}

# Regenerate renv.lock for Posit Connect Cloud
renv::snapshot(prompt = FALSE)
message("Done! renv.lock is up to date. Commit and push your files to GitHub to deploy.")
