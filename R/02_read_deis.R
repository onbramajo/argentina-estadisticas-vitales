# =============================================================
# 02_read_deis.R
# Reads the DEIS CSVs and returns simple tables:
#   deaths: sex, age, deaths      (age = first age of the group)
#   births: age, births           (age of mother, first age of group)
# Unknown age or sex is spread proportionally over the known ones.
# =============================================================

# --- small helpers -------------------------------------------

# Read a CSV whatever its separator (; or ,) and encoding (latin1 or UTF-8)
read_any_csv <- function(path) {
  # guess the encoding: if the bytes are valid UTF-8 use that, else latin1
  bytes <- readBin(path, "raw", file.size(path))
  enc <- if (validUTF8(rawToChar(bytes[bytes != as.raw(0)]))) "UTF-8" else "latin1"
  first_line <- readLines(path, n = 1, warn = FALSE)
  sep <- if (grepl(";", first_line)) ";" else ","
  x <- read.csv(path, sep = sep, colClasses = "character",
                fileEncoding = enc, check.names = FALSE)
  # all text to plain ASCII lower case ("Varón" -> "varon"), easier to match
  for (j in seq_along(x)) x[[j]] <- iconv(x[[j]], "UTF-8", "ASCII//TRANSLIT")
  names(x) <- trimws(gsub('"', "", tolower(iconv(names(x), "UTF-8", "ASCII//TRANSLIT"))))
  x
}

# Find the column whose name matches a pattern (stops if none or many)
find_col <- function(x, pattern, what) {
  hits <- grep(pattern, names(x), value = TRUE)
  if (length(hits) == 0) stop("No column for ", what, ". Columns are: ",
                              paste(names(x), collapse = ", "))
  if (length(hits) > 1) message("  several columns for ", what, ": ",
                                paste(hits, collapse = ", "), " -> using ", hits[1])
  hits[1]
}

# Turn a DEIS age label into the first age of the group.
# Examples: "01.Menor de 1 año" -> 0 ; "03.De 5 a 9 años" -> 5 ;
#           "17.De 80 y más" -> 80 ; "99.Sin especificar" -> NA
age_start <- function(label) {
  lab <- tolower(label)
  lab <- sub("^\\s*[0-9]+\\s*[._)-]\\s*", "", lab)   # drop the leading code "01."
  out <- rep(NA_real_, length(lab))
  unknown <- grepl("sin |ignor|desc|no esp|especif", lab)
  # "menor de 1", and the 2024 infant labels "0 a 6 dias", "7 a 27 dias",
  # "28 dias a 11 meses" are all under one year
  under   <- grepl("menor|menos|dia|mes", lab)
  out[under] <- 0
  other <- !unknown & !under
  out[other] <- as.numeric(sub("^[^0-9]*([0-9]+).*$", "\\1", lab[other]))
  out
}

# Turn a DEIS sex label into "male", "female" or NA
sex_label <- function(v) {
  v <- tolower(v)
  v <- sub("^\\s*[0-9]+\\s*[._)-]\\s*", "", v)  # "1.Varón" -> "varon"
  out <- rep(NA_character_, length(v))
  out[grepl("var|masc|hombre", v) | trimws(v) == "1"] <- "male"
  out[grepl("muj|fem", v)         | trimws(v) == "2"] <- "female"
  out
}

# Unknown values are coded as -1 (age) or "unknown" (sex) so that
# aggregate() keeps them (it silently drops NA groups).

# Spread the counts of the unknown category proportionally over the known ones
spread_unknown <- function(counts, category, unknown_code) {
  known <- category != unknown_code
  total_unknown <- sum(counts[!known])
  share <- counts[known] / sum(counts[known])
  data.frame(category = category[known], n = counts[known] + share * total_unknown)
}

# --- deaths --------------------------------------------------

read_deaths_deis <- function(path) {
  x <- read_any_csv(path)
  col_age   <- find_col(x, "edad", "age group")
  col_sex   <- find_col(x, "sexo", "sex")
  col_count <- find_col(x, "cuenta|cantidad|total|frec", "count")

  if (!keep_nonresidents) {
    col_res <- find_col(x, "prov", "province of residence")
    drop <- grepl("98|99|otro|extran|sin esp", tolower(x[[col_res]]))
    x <- x[!drop, ]
  }

  d <- data.frame(age    = age_start(x[[col_age]]),
                  sex    = sex_label(x[[col_sex]]),
                  deaths = as.numeric(x[[col_count]]))
  tidy_deaths(d)
}

# Add up causes and provinces, spread unknown sex and unknown age.
# Returns one row per sex x age group.
tidy_deaths <- function(d) {
  d$age[is.na(d$age)] <- -1
  d$sex[is.na(d$sex)] <- "unknown"
  d <- aggregate(deaths ~ age + sex, data = d, FUN = sum)

  # 1) unknown sex: spread over male/female with the sex shares of the
  #    same age group (or of all ages, if that group has no known sex)
  all_known <- d[d$sex != "unknown", ]
  overall_share <- tapply(all_known$deaths, all_known$sex, sum) / sum(all_known$deaths)

  out <- NULL
  for (a in unique(d$age)) {
    s <- d[d$age == a, ]
    unknown_n <- sum(s$deaths[s$sex == "unknown"])
    for (sx in c("male", "female")) {
      known_n <- sum(s$deaths[s$sex == sx])
      total_known <- sum(s$deaths[s$sex != "unknown"])
      share <- if (total_known > 0) known_n / total_known else overall_share[[sx]]
      out <- rbind(out, data.frame(age = a, sex = sx, deaths = known_n + share * unknown_n))
    }
  }

  # 2) unknown age: spread within each sex
  res <- NULL
  for (s in c("male", "female")) {
    z <- out[out$sex == s, ]
    sp <- spread_unknown(z$deaths, z$age, -1)
    res <- rbind(res, data.frame(sex = s, age = sp$category, deaths = sp$n))
  }
  res[order(res$sex, res$age), ]
}

# --- births --------------------------------------------------

read_births_deis <- function(path) {
  x <- read_any_csv(path)
  col_age   <- find_col(x, "edad|imedad", "mother's age group")
  col_count <- find_col(x, "cuenta|cantidad|total|frec", "count")
  b <- data.frame(age = age_start(x[[col_age]]), births = as.numeric(x[[col_count]]))
  tidy_births(b)
}

tidy_births <- function(b) {
  b$age[is.na(b$age)] <- -1
  b <- aggregate(births ~ age, data = b, FUN = sum)
  sp <- spread_unknown(b$births, b$age, -1)
  data.frame(age = sp$category, births = sp$n)
}

# --- tables typed by hand from a yearbook PDF -----------------
# data/manual/deaths_<year>.csv  columns: sex,age,deaths   (age NA = unknown)
# data/manual/births_<year>.csv  columns: age,births       (age NA = unknown)

read_deaths_manual <- function(path) {
  d <- read.csv(path)
  d$sex[!d$sex %in% c("male", "female")] <- NA
  tidy_deaths(d[, c("age", "sex", "deaths")])
}

read_births_manual <- function(path) {
  tidy_births(read.csv(path)[, c("age", "births")])
}

# --- pick the right source for a year -------------------------

# The yearbook tables (data/manual) are used first when they exist: they
# have finer ages (1-4, 5-9, 80-84, 85+) than the 2005-2023 CSVs (1-9, 80+).
# Both sources were checked to be identical at the CSV's age detail.
get_deaths <- function(year) {
  manual <- file.path(dir_manual, paste0("deaths_", year, ".csv"))
  if (file.exists(manual)) return(read_deaths_manual(manual))
  y <- as.character(year)
  if (y %in% names(deaths_files)) {
    f <- file.path(dir_raw, "deis", deaths_files[[y]])
    if (file.exists(f)) return(read_deaths_deis(f))
  }
  if (file.exists(manual)) return(read_deaths_manual(manual))
  NULL
}

get_births <- function(year) {
  manual <- file.path(dir_manual, paste0("births_", year, ".csv"))
  y <- as.character(year)
  if (y %in% names(births_files)) {
    f <- file.path(dir_raw, "deis", births_files[[y]])
    if (file.exists(f)) return(read_births_deis(f))
  }
  if (file.exists(manual)) return(read_births_manual(manual))
  NULL
}

# --- births by sex (for infant mortality = infant deaths / births) ---
# Returns c(male = ..., female = ...) with unknown sex spread, or NULL.
get_births_by_sex <- function(year) {
  y <- as.character(year)
  b <- NULL
  if (y %in% names(births_files)) {
    f <- file.path(dir_raw, "deis", births_files[[y]])
    if (file.exists(f)) {
      x <- read_any_csv(f)
      b <- data.frame(sex = sex_label(x[[find_col(x, "sexo", "sex")]]),
                      births = as.numeric(x[[find_col(x, "cuenta|cantidad|total|frec", "count")]]))
    }
  }
  manual <- file.path(dir_manual, paste0("births_sex_", year, ".csv"))
  if (is.null(b) && file.exists(manual)) b <- read.csv(manual)[, c("sex", "births")]
  if (is.null(b)) return(NULL)
  b$sex[!b$sex %in% c("male", "female")] <- "unknown"
  tot <- tapply(b$births, b$sex, sum)
  known <- tot[c("male", "female")]
  known + known / sum(known) * sum(tot[names(tot) == "unknown"])
}
