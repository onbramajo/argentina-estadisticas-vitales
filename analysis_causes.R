# =============================================================
# analysis_causes.R
# Causes of death behind the year-to-year changes in life expectancy.
# Run after run_all.R (it uses output/lifetables_by_year.csv).
#
# Sources of cause-of-death data:
#   - DEIS deaths CSV (data/raw/deis/) when it exists: 2005-2024
#   - yearbook Cuadro 23 typed in data/manual/causes_YEAR.csv: 2025
# Cause groups: see R/07_causes.R (they are the DEIS "causas
# seleccionadas" groups; the mapping reproduces the 2023 yearbook totals).
#
# Output:
#   output/deaths_by_cause.csv        deaths by year, sex and cause group
#   output/asdr_by_cause.csv          age-standardised death rates per 100,000
#   output/arriaga_by_cause.csv       e0 change by cause (years)
#   output/arriaga_by_cause_age.csv   e0 change by cause and broad age group
#   output/fig_arriaga_causes.png
# =============================================================

source("R/00_config.R")
source("R/02_read_deis.R")
source("R/03_population.R")
source("R/06_decompose.R")
source("R/07_causes.R")

lt  <- read.csv(file.path(dir_out, "lifetables_by_year.csv"))
yrs <- sort(unique(lt$year))            # years with a life table

# ---- 1. cause-of-death data for every year we can find ----
cause_years <- c()
cd <- list()
for (y in years) {
  r <- try(get_causes(y), silent = TRUE)
  if (inherits(r, "try-error")) next
  cd[[as.character(y)]] <- r
  cause_years <- c(cause_years, y)
}
cat("Cause-of-death data found for:", cause_years, "\n")

# add a "both" sex (male + female + unknown sex)
for (y in names(cd)) {
  b <- aggregate(deaths ~ age + cause, data = cd[[y]], FUN = sum)
  cd[[y]] <- rbind(cd[[y]], data.frame(sex = "both", b[, c("age", "cause", "deaths")]))
}

# ---- 2. deaths by cause ----
dc <- NULL
for (y in names(cd)) {
  a <- aggregate(deaths ~ sex + cause, data = cd[[y]], FUN = sum)
  dc <- rbind(dc, data.frame(year = as.numeric(y), a))
}
dc <- dc[dc$sex != "unknown", ]
# add explicit zeros (e.g. COVID-19 in 2019) so every year has every cause
full <- expand.grid(year = unique(dc$year), sex = unique(dc$sex), cause = cause_levels,
                    stringsAsFactors = FALSE)
dc <- merge(full, dc, all.x = TRUE)
dc$deaths[is.na(dc$deaths)] <- 0
dc$cause <- factor(dc$cause, levels = cause_levels)
dc <- dc[order(dc$sex, dc$cause, dc$year), ]
write.csv(dc, file.path(dir_out, "deaths_by_cause.csv"), row.names = FALSE)

# ---- 3. age-standardised death rates (only years with population) ----
# Standard: total population of 2022 (both sexes), on the cause age grid.
# Deaths of unknown age are spread proportionally within sex and cause.
grid_pop <- function(year, sex) {
  p <- get_population(year)
  if (sex == "both") p <- aggregate(pop ~ age, data = p, FUN = sum) else p <- p[p$sex == sex, ]
  tapply(p$pop, factor(to_grid(p$age), levels = cause_age_grid), sum)
}
std <- grid_pop(2022, "both"); std <- std / sum(std)
asdr <- NULL
for (y in intersect(names(cd), as.character(yrs))) {
  for (s in c("male", "female", "both")) {
    x <- cd[[y]][cd[[y]]$sex == s, ]
    pop <- grid_pop(as.numeric(y), s)
    for (g in cause_levels) {
      z <- x[x$cause == g, ]
      known <- tapply(z$deaths[z$age >= 0], factor(z$age[z$age >= 0], levels = cause_age_grid), sum)
      known[is.na(known)] <- 0
      unk <- sum(z$deaths[z$age < 0])
      if (sum(known) > 0) known <- known + unk * known / sum(known)
      asdr <- rbind(asdr, data.frame(year = as.numeric(y), sex = s, cause = g,
                                     asdr_per_100k = 1e5 * sum(std * known / pop)))
    }
  }
}
write.csv(asdr, file.path(dir_out, "asdr_by_cause.csv"), row.names = FALSE)

# ---- 4. Arriaga by cause, for consecutive years with a life table ----
broad <- function(age) cut(age, c(-1, 0, 14, 39, 59, 74, 84, Inf),
                           labels = c("0", "1-14", "15-39", "40-59", "60-74", "75-84", "85+"))
ly <- yrs[yrs %in% cause_years]
arr_c <- NULL; arr_ca <- NULL
for (s in c("male", "female", "both")) {
  for (i in seq_along(ly)[-1]) {
    y1 <- ly[i - 1]; y2 <- ly[i]
    l1 <- lt[lt$year == y1 & lt$sex == s, ]
    l2 <- lt[lt$year == y2 & lt$sex == s, ]
    sh1 <- shares_for_lt(cause_shares(cd[[as.character(y1)]], s), l1$age)
    sh2 <- shares_for_lt(cause_shares(cd[[as.character(y2)]], s), l2$age)
    m <- arriaga_causes(l1, l2, sh1, sh2)          # age x cause matrix

    # check: causes add up to the all-cause Arriaga, which adds up to the e0 change
    gap <- sum(m) - (l2$ex[1] - l1$ex[1])
    if (abs(gap) > 1e-8) stop("Cause decomposition does not add up: ", gap)

    per <- paste(y1, y2, sep = "-")
    arr_c <- rbind(arr_c, data.frame(sex = s, period = per, cause = colnames(m),
                                     contribution = colSums(m)))
    bg <- broad(l1$age)
    for (g in levels(bg)) {
      arr_ca <- rbind(arr_ca, data.frame(sex = s, period = per, age_group = g, cause = colnames(m),
                                         contribution = colSums(m[bg == g, , drop = FALSE])))
    }
  }
}
rownames(arr_c) <- NULL; rownames(arr_ca) <- NULL
write.csv(arr_c,  file.path(dir_out, "arriaga_by_cause.csv"), row.names = FALSE)
write.csv(arr_ca, file.path(dir_out, "arriaga_by_cause_age.csv"), row.names = FALSE)

# ---- 5. figure: contributions by cause, one panel per sex ----
periods <- unique(arr_c$period)
cols <- c("grey75", "#4C72B0", "#C44E52")[seq_along(periods)]
if (length(periods) > 3) cols <- grey.colors(length(periods))
png(file.path(dir_out, "fig_arriaga_causes.png"), width = 2400, height = 1500, res = 200)
par(mfrow = c(1, 2), mar = c(4, 14, 3, 1))
for (s in c("male", "female")) {
  w <- with(arr_c[arr_c$sex == s, ], tapply(contribution, list(factor(cause, levels = rev(cause_levels)), period), sum))
  barplot(t(w), beside = TRUE, horiz = TRUE, las = 1, col = cols, cex.names = 0.75,
          xlim = range(c(-0.35, 0.35, w)) * 1.05,
          main = ifelse(s == "male", "Men", "Women"), xlab = "Contribution to change in e0 (years)")
  abline(v = 0)
  legend("bottomright", rev(periods), fill = rev(cols), bty = "n", cex = 0.8)
}
dev.off()

# ---- 6. print ----
options(width = 160)
cat("\nDeaths by cause (both sexes)\n")
print(reshape(dc[dc$sex == "both", c("year", "cause", "deaths")], idvar = "cause",
              timevar = "year", direction = "wide"), row.names = FALSE)
cat("\nArriaga by cause (years of e0)\n")
for (s in c("male", "female", "both")) {
  cat("\n", s, "\n")
  w <- reshape(arr_c[arr_c$sex == s, c("period", "cause", "contribution")], idvar = "cause",
               timevar = "period", direction = "wide")
  w[, -1] <- round(w[, -1], 3)
  print(rbind(w, data.frame(cause = "TOTAL", t(round(colSums(w[, -1]), 3)), check.names = FALSE)),
        row.names = FALSE)
}
