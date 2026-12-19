# =============================================================
# analysis_changes.R
# Year-by-year changes in e0 and TFR (run after run_all.R).
# Uses the files written by run_all.R in output/.
#
# Output:
#   output/changes_summary.csv     change in e0, e65, q0, TFR, births, deaths
#   output/arriaga_by_age.csv      e0 change by age group (Arriaga)
#   output/asfr_change.csv         TFR change by mother's age
#   output/births_change.csv       births change: rates vs number of women
#   output/fig_arriaga.png, output/fig_asfr.png
# =============================================================

source("R/00_config.R")
source("R/06_decompose.R")

lt   <- read.csv(file.path(dir_out, "lifetables_by_year.csv"))
asfr <- read.csv(file.path(dir_out, "asfr_by_year.csv"))
summ <- read.csv(file.path(dir_out, "summary_by_year.csv"))

yrs <- sort(unique(summ$year))

# ---- 1. simple year-on-year differences ----
vars <- c("e0_male", "e0_female", "e0_both", "e65_male", "e65_female",
          "q0_both", "tfr", "mac", "births", "deaths_both")
chg <- NULL
for (i in 2:length(yrs)) {
  a <- summ[summ$year == yrs[i - 1], vars]
  b <- summ[summ$year == yrs[i], vars]
  row <- data.frame(period = paste(yrs[i - 1], yrs[i], sep = "-"), b - a)
  row$births_pct <- 100 * (b$births / a$births - 1)
  row$deaths_pct <- 100 * (b$deaths_both / a$deaths_both - 1)
  chg <- rbind(chg, row)
}
write.csv(chg, file.path(dir_out, "changes_summary.csv"), row.names = FALSE)

# ---- 2. Arriaga decomposition of e0 change, by sex ----
# age groups put together for reading: 0, 1-14, 15-39, 40-59, 60-74, 75-84, 85+
broad <- function(age) cut(age, c(-1, 0, 14, 39, 59, 74, 84, Inf),
                           labels = c("0", "1-14", "15-39", "40-59", "60-74", "75-84", "85+"))
arr <- NULL
for (s in c("male", "female", "both")) {
  for (i in 2:length(yrs)) {
    l1 <- lt[lt$year == yrs[i - 1] & lt$sex == s, ]
    l2 <- lt[lt$year == yrs[i] & lt$sex == s, ]
    d  <- arriaga(l1, l2)
    d$group <- broad(d$age)
    agg <- aggregate(contribution ~ group, data = d, FUN = sum)
    arr <- rbind(arr, data.frame(sex = s, period = paste(yrs[i - 1], yrs[i], sep = "-"), agg))
  }
}
write.csv(arr, file.path(dir_out, "arriaga_by_age.csv"), row.names = FALSE)

# ---- 3. TFR change by mother's age, and births change ----
ac <- NULL; bc <- NULL
for (i in 2:length(yrs)) {
  a1 <- asfr[asfr$year == yrs[i - 1], ]
  a2 <- asfr[asfr$year == yrs[i], ]
  ac <- rbind(ac, data.frame(period = paste(yrs[i - 1], yrs[i], sep = "-"),
                             age = a1$age, asfr_1 = a1$asfr, asfr_2 = a2$asfr,
                             tfr_contribution = 5 * (a2$asfr - a1$asfr),
                             pct_change = 100 * (a2$asfr / a1$asfr - 1)))
  bc <- rbind(bc, data.frame(period = paste(yrs[i - 1], yrs[i], sep = "-"),
                             t(births_change(a1, a2))))
}
write.csv(ac, file.path(dir_out, "asfr_change.csv"), row.names = FALSE)
write.csv(bc, file.path(dir_out, "births_change.csv"), row.names = FALSE)

# ---- 4. figures ----
cols <- c("#4C72B0", "#DD8452", "#55A868")
png(file.path(dir_out, "fig_arriaga.png"), width = 2000, height = 1000, res = 200)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
for (s in c("male", "female")) {
  m <- with(arr[arr$sex == s, ], tapply(contribution, list(period, group), sum))
  barplot(m, beside = TRUE, col = cols, ylim = c(-0.2, 0.5), cex.names = 0.75,
          main = ifelse(s == "male", "Men", "Women"),
          xlab = "Age group", ylab = "Contribution to change in e0 (years)")
  abline(h = 0)
  legend("topleft", rownames(m), fill = cols, bty = "n", cex = 0.8)
}
dev.off()

png(file.path(dir_out, "fig_asfr.png"), width = 1600, height = 1000, res = 200)
w <- reshape(asfr[, c("year", "age", "asfr")], idvar = "age", timevar = "year", direction = "wide")
matplot(w$age + 2.5, 1000 * w[, -1], type = "b", pch = 16, lty = 1,
        col = c("grey70", "grey50", "grey30", "firebrick"),
        xlab = "Age of mother", ylab = "Births per 1,000 women",
        main = "Age-specific fertility rates")
legend("topright", sub("asfr.", "", names(w)[-1]), col = c("grey70", "grey50", "grey30", "firebrick"),
       pch = 16, bty = "n")
dev.off()

options(width = 150)
print(chg, digits = 3)
print(reshape(arr, idvar = c("sex", "group"), timevar = "period", direction = "wide"), digits = 2)
print(ac[, c("period", "age", "tfr_contribution", "pct_change")], digits = 3)
print(bc)
