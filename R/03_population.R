# =============================================================
# 03_population.R
# Population at 1 July by sex and age (INDEC).
# All sources go into one simple table:
#   data/processed/population.csv   columns: year, sex, age, pop, source
# (age = first age of the group or single age; sex = male / female)
#
# Sources, in order of preference for each year:
#   1. "indec_2022": INDEC projections based on the 2022 census (2022-2040).
#      DEIS uses these as denominators since its 2024 yearbook.
#   2. "indec_2010": INDEC projections based on the 2010 census (2010-2040),
#      used for 2010-2021.
# =============================================================

pop_path <- "data/processed/population.csv"

get_population <- function(year) {
  p <- read.csv(pop_path)
  p <- p[p$year == year, ]
  if (nrow(p) == 0) return(NULL)
  # if a year is in two sources (2022+), keep the newest (2022 census based)
  if ("indec_2022" %in% p$source) p <- p[p$source == "indec_2022", ]
  p
}

build_population <- function() {
  dir.create(dirname(pop_path), showWarnings = FALSE, recursive = TRUE)
  pieces <- list()

  # 1) tables typed in by hand from INDEC PDFs (data/manual/population_<year>.csv)
  for (f in list.files(dir_manual, pattern = "^population_.*\\.csv$", full.names = TRUE)) {
    pieces[[f]] <- read.csv(f)[, c("year", "sex", "age", "pop", "source")]
  }

  # 2) INDEC downloads (readers are added once the file layouts are checked)
  f2022 <- file.path(dir_raw, "indec", pop_files[["pop_2022_2040"]])
  if (file.exists(f2022) && exists("read_indec_2022")) pieces$i2022 <- read_indec_2022(f2022)
  f2010 <- file.path(dir_raw, "indec", pop_files[["pop_2010_2040"]])
  if (file.exists(f2010) && exists("read_indec_2010")) pieces$i2010 <- read_indec_2010(f2010)

  p <- do.call(rbind, pieces)
  # same year, sex, age and source from two places: keep one
  p <- p[!duplicated(p[, c("year", "sex", "age", "source")]), ]
  write.csv(p, pop_path, row.names = FALSE)
  message("population table: years ", paste(range(p$year), collapse = "-"),
          ", sources ", paste(unique(p$source), collapse = ", "))
}
