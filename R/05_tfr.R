# =============================================================
# 05_tfr.R
# Age-specific fertility rates and total fertility rate (TFR).
# Usual convention: births to mothers under 15 go to 15-19,
# births to mothers 45+ go to 45-49.
# =============================================================

asfr_table <- function(births, women) {
  # births: data.frame(age, births)   age = first age of mother's group
  # women:  data.frame(age, pop)      female population, any age detail
  groups <- seq(15, 45, by = 5)

  b_age <- pmin(pmax(births$age, 15), 45)          # <15 -> 15 ; 45+ -> 45
  b <- tapply(births$births, factor(floor(b_age / 5) * 5, levels = groups), sum)
  b[is.na(b)] <- 0

  # women aged 15-19 ... 45-49 (exactly these ages, no open group)
  w <- tapply(women$pop, factor(floor(women$age / 5) * 5, levels = groups), sum)

  data.frame(age = groups, births = as.numeric(b), women = as.numeric(w),
             asfr = as.numeric(b) / as.numeric(w))
}

tfr <- function(asfr) 5 * sum(asfr$asfr)

# Mean age at childbearing (useful context for the report)
mac <- function(asfr) sum((asfr$age + 2.5) * asfr$asfr) / sum(asfr$asfr)
