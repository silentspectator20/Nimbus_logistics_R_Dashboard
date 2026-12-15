# =====================================================================
# Turns the dashboard into a static website (Shinylive) that Vercel can host.
# Run this from the nimbus_dashboard folder:  source("export_for_vercel.R")
# It creates a folder called "nimbus_site" next to this folder.
# =====================================================================

if (!requireNamespace("shinylive", quietly = TRUE)) install.packages("shinylive", repos = "https://cloud.r-project.org")
if (!requireNamespace("httpuv", quietly = TRUE)) install.packages("httpuv", repos = "https://cloud.r-project.org")

app_dir  <- getwd()
site_dir <- file.path(dirname(app_dir), "nimbus_site")
if (dir.exists(site_dir)) unlink(site_dir, recursive = TRUE)

# wasm_packages = FALSE keeps the upload small (Vercel's free plan allows 100 MB):
# visitors' browsers download the R packages from the webR package repository instead.
shinylive::export(appdir = app_dir, destdir = site_dir, wasm_packages = FALSE)

size_mb <- sum(file.info(list.files(site_dir, recursive = TRUE, full.names = TRUE))$size) / 1e6
cat(sprintf("\nDone. Website folder: %s  (%.0f MB)\n", site_dir, size_mb))
cat("To test it on this computer, run:  httpuv::runStaticServer(\"", site_dir, "\")\n", sep = "")
