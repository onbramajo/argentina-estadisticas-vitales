# 07_causes.R
# Cause-of-death groups and cause-specific deaths.
#
# Groups follow DEIS "Lista de mortalidad segun causas seleccionadas"
# (Anexo 2 of the yearbook, used in Cuadro 23). The CSVs only carry
# 3-character ICD-10 codes, so every group below is defined with
# 3-character codes. Two DEIS rows need a 4th digit and are therefore
# merged here: traffic vs other transport accidents (kept together inside
# external causes) and hypertensive I15 (kept inside circulatory).

# ---- 1. Map a 3-character ICD-10 code to a DEIS chapter (g01..g18, B) ----

icd_in <- function(code, from, to) {
  # TRUE when code is between 'from' and 'to' (3-character codes, alphabetical)
  code >= from & code <= to
}

deis_chapter <- function(code) {
  code <- toupper(substr(trimws(code), 1, 3))
  out <- rep("g18", length(code))   # 18. demas causas definidas (residual)
  out[icd_in(code, "A00", "B99")] <- "g01"
  out[code %in% c("U07", "U10")]  <- "g01"   # COVID-19 is counted inside chapter 1
  out[icd_in(code, "C00", "D48")] <- "g02"
  out[icd_in(code, "E10", "E14")] <- "g03"
  out[icd_in(code, "E40", "E64") | icd_in(code, "D50", "D53")] <- "g04"
  out[icd_in(code, "E70", "E90")] <- "g05"
  out[code %in% c("G00", "G03")]  <- "g06"
  out[code == "G30"]              <- "g07"
  out[icd_in(code, "F00", "F99")] <- "g08"
  out[icd_in(code, "I00", "I99")] <- "g09"
  out[icd_in(code, "J00", "J99")] <- "g10"
  out[icd_in(code, "K35", "K46") | code == "K56"] <- "g11"
  out[icd_in(code, "K70", "K77")] <- "g12"
  out[icd_in(code, "N00", "N39")] <- "g13"
  out[icd_in(code, "O00", "O99")] <- "g14"
  out[icd_in(code, "P00", "P96")] <- "g15"
  out[icd_in(code, "Q00", "Q99")] <- "g16"
  out[icd_in(code, "V01", "Y98")] <- "g17"
  out[icd_in(code, "R00", "R99")] <- "B"     # mal definidas
  out
}

# ---- 2. Analysis groups (what the decomposition uses) ----
# Each one is a DEIS row or a sum of DEIS rows, so the same groups can be
# built from the CSVs (2005-2024) and from yearbook Cuadro 23 (2025 on).

analysis_group <- function(code) {
  code <- toupper(substr(trimws(code), 1, 3))
  ch <- deis_chapter(code)
  out <- rep(NA_character_, length(code))
  out[ch == "g01"] <- "Other infectious"
  out[icd_in(code, "A40", "A41")] <- "Sepsis"
  out[code %in% c("U07", "U10")] <- "COVID-19"
  out[ch == "g02"] <- "Neoplasms"
  out[ch %in% c("g03", "g04", "g05")] <- "Diabetes, nutritional, metabolic"
  out[ch %in% c("g06", "g07", "g08")] <- "Nervous, mental, Alzheimer"
  out[ch == "g09"] <- "Other circulatory"
  out[icd_in(code, "I20", "I25")] <- "Ischaemic heart disease"
  out[code == "I50"] <- "Heart failure"
  out[icd_in(code, "I60", "I69")] <- "Cerebrovascular"
  out[ch == "g10"] <- "Other respiratory"
  out[icd_in(code, "J09", "J18")] <- "Pneumonia and influenza"
  out[ch %in% c("g11", "g12")] <- "Digestive and liver"
  out[ch == "g13"] <- "Urinary"
  out[ch %in% c("g14", "g15", "g16")] <- "Maternal, perinatal, congenital"
  out[ch == "g17"] <- "External causes"
  out[ch == "g18"] <- "Other defined causes"
  out[ch == "B"] <- "Ill-defined (R00-R99)"
  out
}

cause_levels <- c("COVID-19", "Sepsis", "Other infectious", "Neoplasms",
                  "Diabetes, nutritional, metabolic", "Nervous, mental, Alzheimer",
                  "Ischaemic heart disease", "Heart failure", "Cerebrovascular",
                  "Other circulatory", "Pneumonia and influenza", "Other respiratory",
                  "Digestive and liver", "Urinary", "Maternal, perinatal, congenital",
                  "External causes", "Other defined causes", "Ill-defined (R00-R99)")

# The same groups built from yearbook Cuadro 23 rows (data/manual/causes_YEAR.csv)
group_from_rows <- list(
  "COVID-19"                         = "covid",
  "Sepsis"                           = "sepsis",
  "Other infectious"                 = c("g01", "-sepsis", "-covid"),
  "Neoplasms"                        = "g02",
  "Diabetes, nutritional, metabolic" = c("g03", "g04", "g05"),
  "Nervous, mental, Alzheimer"       = c("g06", "g07", "g08"),
  "Ischaemic heart disease"          = "ihd",
  "Heart failure"                    = "hf",
  "Cerebrovascular"                  = "cerebro",
  "Other circulatory"                = c("g09", "-ihd", "-hf", "-cerebro"),
  "Pneumonia and influenza"          = "pneu",
  "Other respiratory"                = c("g10", "-pneu"),
  "Digestive and liver"              = c("g11", "g12"),
  "Urinary"                          = "g13",
  "Maternal, perinatal, congenital"  = c("g14", "g15", "g16"),
  "External causes"                  = "g17",
  "Other defined causes"             = "g18",
  "Ill-defined (R00-R99)"            = "B")

# ---- 3. Common age grid ----
# The 2005-2023 CSVs only give 1-9 and 80+, so cause shares are computed
# on this grid in every year (the life table itself keeps full detail).
cause_age_grid <- c(0, 1, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80)

to_grid <- function(age) {
  # age = start of an age group (or NA); returns the grid group it falls in
  out <- rep(NA_real_, length(age))
  ok <- !is.na(age)
  out[ok] <- sapply(age[ok], function(a) max(cause_age_grid[cause_age_grid <= a]))
  out
}

# ---- 4. Deaths by sex x grid age x cause group ----

# from a DEIS deaths CSV
causes_from_csv <- function(file) {
  d <- read_any_csv(file)
  sex_col   <- find_col(d, "sexo", "sex")
  age_col   <- find_col(d, "edad", "age group")
  cause_col <- find_col(d, "causa", "cause")
  n_col     <- find_col(d, "cuenta|cantidad|total|frec", "count")
  out <- data.frame(
    sex   = sex_label(d[[sex_col]]),
    age   = to_grid(age_start(d[[age_col]])),
    cause = analysis_group(d[[cause_col]]),
    deaths = as.numeric(d[[n_col]]),
    stringsAsFactors = FALSE)
  out$age[is.na(out$age)] <- -1                 # unknown age
  out$sex[is.na(out$sex)] <- "unknown"
  aggregate(deaths ~ sex + age + cause, data = out, FUN = sum)
}

# from the yearbook Cuadro 23 transcription (wide: one row per DEIS row)
causes_from_manual <- function(file) {
  m <- read.csv(file, stringsAsFactors = FALSE)
  age_cols <- c("a0", "a1", "a5", "a10", "a15", "a20", "a25", "a30", "a35", "a40",
                "a45", "a50", "a55", "a60", "a65", "a70", "a75", "a80", "a85", "unk")
  ages <- c(0, 1, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85, -1)
  res <- list()
  for (s in unique(m$sex)) {
    ms <- m[m$sex == s, ]
    for (g in names(group_from_rows)) {
      rows <- group_from_rows[[g]]
      v <- rep(0, length(age_cols))
      for (r in rows) {
        sgn <- if (substr(r, 1, 1) == "-") -1 else 1
        nm <- sub("^-", "", r)
        v <- v + sgn * as.numeric(ms[ms$row == nm, age_cols])
      }
      res[[length(res) + 1]] <- data.frame(sex = s, age = ages, cause = g, deaths = v,
                                           stringsAsFactors = FALSE)
    }
  }
  out <- do.call(rbind, res)
  out$age[out$age >= 0] <- to_grid(out$age[out$age >= 0])
  aggregate(deaths ~ sex + age + cause, data = out, FUN = sum)
}

get_causes <- function(year) {
  f_csv <- file.path(dir_raw, "deis", deaths_files[as.character(year)])
  f_man <- file.path(dir_manual, paste0("causes_", year, ".csv"))
  if (!is.na(deaths_files[as.character(year)]) && file.exists(f_csv)) return(causes_from_csv(f_csv))
  if (file.exists(f_man)) return(causes_from_manual(f_man))
  stop("No cause-of-death data for ", year)
}

# ---- 5. Cause shares within each sex x grid age group ----
# Unknown age is dropped and unknown sex is left out (they are spread over
# known cells for the all-cause life table; here only the cause mix matters).
cause_shares <- function(cd, sex) {
  x <- cd[cd$sex == sex & cd$age >= 0, ]
  tab <- tapply(x$deaths, list(factor(x$age, levels = cause_age_grid),
                               factor(x$cause, levels = cause_levels)), sum)
  tab[is.na(tab)] <- 0
  tab / rowSums(tab)
}

# Expand grid shares to the life-table ages (0,1,5,...,100)
shares_for_lt <- function(shares, lt_age) {
  idx <- sapply(lt_age, function(a) max(which(cause_age_grid <= a)))
  shares[idx, , drop = FALSE]
}

# ---- 6. Cause-specific Arriaga ----
# Splits each age group's Arriaga contribution across causes in proportion
# to the change in cause-specific rates: delta_x * (m_ix2 - m_ix1)/(m_x2 - m_x1).
# Cause-specific rates are m_x times the cause share in that age group.
arriaga_causes <- function(lt1, lt2, sh1, sh2) {
  a <- arriaga(lt1, lt2)
  dm <- lt2$mx - lt1$mx
  mi1 <- lt1$mx * sh1
  mi2 <- lt2$mx * sh2
  out <- (a$contribution / dm) * (mi2 - mi1)
  # if an age group's rate did not change at all, split equally (rare)
  zero <- abs(dm) < 1e-12
  if (any(zero)) out[zero, ] <- a$contribution[zero] / ncol(out)
  rownames(out) <- lt1$age
  out
}
