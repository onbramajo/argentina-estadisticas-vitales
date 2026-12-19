# =============================================================
# 01_download.R
# Downloads every file listed in 00_config.R into data/raw/.
# Files already downloaded are skipped, so this is safe to rerun.
# =============================================================

download_one <- function(url, dest) {
  if (file.exists(dest) && file.size(dest) > 0) {
    message("  already have ", basename(dest))
    return(invisible(TRUE))
  }
  message("  downloading ", basename(dest))
  ok <- tryCatch({
    download.file(url, dest, mode = "wb", quiet = TRUE)
    TRUE
  }, error = function(e) {
    message("    FAILED: ", conditionMessage(e))
    FALSE
  })
  invisible(ok)
}

download_all <- function() {
  dir.create(file.path(dir_raw, "deis"),  recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(dir_raw, "indec"), recursive = TRUE, showWarnings = FALSE)

  message("DEIS deaths")
  for (f in deaths_files) download_one(paste0(base_deis, f), file.path(dir_raw, "deis", f))

  message("DEIS births")
  for (f in births_files) download_one(paste0(base_deis, f), file.path(dir_raw, "deis", f))

  message("DEIS variable descriptions and 2025 yearbook")
  for (f in other_deis_files) download_one(paste0(base_deis, f), file.path(dir_raw, "deis", f))
  download_one(anuario_2025_url, file.path(dir_raw, "deis", basename(anuario_2025_url)))

  message("INDEC population")
  for (f in pop_files) download_one(paste0(base_indec, f), file.path(dir_raw, "indec", f))
}
