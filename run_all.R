# =============================================================
# run_all.R
# Life expectancy and TFR for Argentina, one year at a time.
#
# Each new year:
#   1. add the new year and its file names in R/00_config.R
#   2. run:  Rscript run_all.R
#
# Output (folder output/):
#   summary_by_year.csv      e0 by sex, TFR, totals, one row per year
#   lifetables_by_year.csv   full life tables, all years and sexes
#   asfr_by_year.csv         age-specific fertility rates
#   fig_e0.png, fig_tfr.png  figures
# =============================================================

source("R/00_config.R")
source("R/01_download.R")
source("R/02_read_deis.R")
source("R/03_population.R")
source("R/04_lifetable.R")
source("R/05_tfr.R")

# Step 1. download what is missing (skips files already there)
if (!identical(Sys.getenv("SKIP_DOWNLOAD"), "1")) download_all()

# Step 2. build the population table once
build_population()   # rebuilt every run, it is quick

dir.create(dir_out, showWarnings = FALSE)

summary_rows <- list()
all_lt       <- list()
all_asfr     <- list()

# Step 3. loop over years
for (yr in years) {
  deaths <- get_deaths(yr)
  births <- get_births(yr)
  pop    <- get_population(yr)

  if (is.null(pop)) { message(yr, ": no population, skipped"); next }
  message(yr, ": deaths ", ifelse(is.null(deaths), "missing", "ok"),
          ", births ", ifelse(is.null(births), "missing", "ok"),
          ", population source ", pop$source[1])

  row <- data.frame(year = yr, pop_source = pop$source[1])

  # ---- life tables: males, females, both sexes ----
  b_sex <- if (q0_from_births) get_births_by_sex(yr) else NULL
  if (!is.null(deaths)) {
    for (s in c("male", "female", "both")) {
      if (s == "both") {
        d <- aggregate(deaths ~ age, data = deaths, FUN = sum)
        p <- aggregate(pop ~ age, data = pop, FUN = sum)
      } else {
        d <- deaths[deaths$sex == s, ]
        p <- pop[pop$sex == s, ]
      }
      d <- d[order(d$age), ]
      p <- p[order(p$age), ]
      if (split_open_age) {
        x <- split_open_group(d$age, d$deaths, p$age, p$pop)
      } else {
        x <- list(age = d$age, deaths = d$deaths, pop = regroup(p$age, p$pop, d$age))
      }
      q0 <- NULL
      if (!is.null(b_sex)) {
        births_s <- if (s == "both") sum(b_sex) else b_sex[[s]]
        q0 <- d$deaths[d$age == 0] / births_s
      }
      lt <- lifetable(x$age, x$deaths, x$pop, sex = s, q0 = q0)

      all_lt[[length(all_lt) + 1]] <- cbind(year = yr, sex = s, lt)
      row[[paste0("e0_", s)]]  <- lt$ex[1]
      row[[paste0("e65_", s)]] <- lt$ex[lt$age == 65]
      row[[paste0("deaths_", s)]] <- sum(d$deaths)
      row[[paste0("q0_", s)]] <- lt$qx[1]
    }
    row$open_age_deaths <- max(deaths$age)
  }

  # ---- fertility ----
  if (!is.null(births)) {
    women <- pop[pop$sex == "female", c("age", "pop")]
    a <- asfr_table(births, women)
    all_asfr[[length(all_asfr) + 1]] <- cbind(year = yr, a)
    row$births <- sum(births$births)
    row$tfr <- tfr(a)
    row$mac <- mac(a)
  }

  summary_rows[[length(summary_rows) + 1]] <- row
}

# Step 4. save results
bind <- function(lst) {          # rbind that tolerates missing columns
  cols <- unique(unlist(lapply(lst, names)))
  do.call(rbind, lapply(lst, function(x) { x[setdiff(cols, names(x))] <- NA; x[cols] }))
}
summary_table <- bind(summary_rows)
write.csv(summary_table, file.path(dir_out, "summary_by_year.csv"), row.names = FALSE)
write.csv(bind(all_lt),   file.path(dir_out, "lifetables_by_year.csv"), row.names = FALSE)
write.csv(bind(all_asfr), file.path(dir_out, "asfr_by_year.csv"), row.names = FALSE)

# Step 5. figures (base R, no extra packages)
png(file.path(dir_out, "fig_e0.png"), width = 1600, height = 1000, res = 200)
with(summary_table, {
  plot(year, e0_female, type = "b", pch = 16, col = "firebrick",
       ylim = range(c(e0_male, e0_female), na.rm = TRUE) + c(-1, 1),
       xlab = "Year", ylab = "Life expectancy at birth (years)",
       main = "Argentina: life expectancy at birth")
  lines(year, e0_male, type = "b", pch = 16, col = "steelblue")
  lines(year, e0_both, type = "b", pch = 16, col = "grey30")
  legend("bottomright", c("Women", "Both sexes", "Men"),
         col = c("firebrick", "grey30", "steelblue"), pch = 16, bty = "n")
})
dev.off()

png(file.path(dir_out, "fig_tfr.png"), width = 1600, height = 1000, res = 200)
with(summary_table, {
  plot(year, tfr, type = "b", pch = 16, ylim = c(1, max(tfr, na.rm = TRUE) + 0.2),
       xlab = "Year", ylab = "Total fertility rate",
       main = "Argentina: total fertility rate")
  abline(h = 2.1, lty = 2, col = "grey50")
})
dev.off()

print(summary_table[, intersect(c("year", "e0_male", "e0_female", "e0_both",
                                  "tfr", "births", "deaths_both"), names(summary_table))],
      digits = 4)

# Step 6. compare with INDEC's own e0 estimates (2001-2022), when years overlap
bench_file <- "data/benchmarks/indec_e0_2001_2022.csv"
if (file.exists(bench_file)) {
  cmp <- merge(summary_table[, c("year", "e0_male", "e0_female")], read.csv(bench_file), by = "year")
  if (nrow(cmp) > 0) {
    cmp$diff_male   <- round(cmp$e0_male - cmp$e0_male_indec, 2)
    cmp$diff_female <- round(cmp$e0_female - cmp$e0_female_indec, 2)
    write.csv(cmp, file.path(dir_out, "compare_with_indec.csv"), row.names = FALSE)
    message("Difference with INDEC e0 (ours minus INDEC), mean: men ",
            round(mean(cmp$diff_male), 2), ", women ", round(mean(cmp$diff_female), 2))
  }
}
