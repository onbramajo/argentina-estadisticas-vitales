# =============================================================
# 04_lifetable.R
# Abridged period life table from deaths and population.
# Works with any age groups (e.g. 0, 1, 5, 10, ..., 80+).
# References: Preston, Heuveline & Guillot (2001), ch. 3.
# =============================================================

# Put population into the same age groups as the deaths.
# 'pop_age' must be equally or more detailed than 'death_age'.
# The last death group is open, so it gets all older population.
regroup <- function(pop_age, pop, target_age) {
  group <- findInterval(pop_age, target_age)   # index of the target group
  out <- tapply(pop, factor(group, levels = seq_along(target_age)), sum)
  out[is.na(out)] <- 0
  as.numeric(out)
}

# a0 and a(1-4) from Coale & Demeny, as in Preston et al. (2001), table 3.3
coale_demeny_a <- function(m0, sex) {
  if (sex == "male") {
    if (m0 >= 0.107) c(0.330, 1.352) else c(0.045 + 2.684 * m0, 1.651 - 2.816 * m0)
  } else if (sex == "female") {
    if (m0 >= 0.107) c(0.350, 1.361) else c(0.053 + 2.800 * m0, 1.522 - 1.518 * m0)
  } else {  # both sexes: average of the two
    (coale_demeny_a(m0, "male") + coale_demeny_a(m0, "female")) / 2
  }
}

# age    = first age of each group, starting at 0 (last group is open)
# deaths = deaths in each group
# pop    = mid-year population (exposure) in each group
# q0     = optional: probability of dying before age 1 computed from births
#          (infant deaths / births). If given, it replaces the value
#          computed from the population at age 0.
lifetable <- function(age, deaths, pop, sex = "both", q0 = NULL) {
  k  <- length(age)
  n  <- c(diff(age), NA)          # width of each group, NA for the open one
  mx <- deaths / pop              # death rates

  # average years lived in the group by those who die (ax)
  ax <- n / 2
  a_cd <- coale_demeny_a(mx[1], sex)
  ax[1] <- a_cd[1]
  if (k > 2 && age[2] == 1 && age[3] == 5) ax[2] <- a_cd[2]
  ax[k] <- 1 / mx[k]              # open group

  # probability of dying in the group
  qx <- n * mx / (1 + (n - ax) * mx)
  qx[k] <- 1
  qx <- pmin(qx, 1)

  # infant mortality from births instead of population at age 0
  if (!is.null(q0)) {
    ax[1] <- coale_demeny_a(q0, sex)[1]   # m0 is close to q0 at these levels
    qx[1] <- q0
    mx[1] <- q0 / (1 - (1 - ax[1]) * q0)  # the death rate that matches q0
  }

  # survivors, deaths, person-years
  lx <- radix * cumprod(c(1, 1 - qx[-k]))
  dx <- lx * qx
  Lx <- n * lx - (n - ax) * dx
  Lx[k] <- lx[k] / mx[k]
  Tx <- rev(cumsum(rev(Lx)))
  ex <- Tx / lx

  data.frame(age = age, n = n, deaths = deaths, pop = pop,
             mx = mx, ax = ax, qx = qx, lx = lx, dx = dx,
             Lx = Lx, Tx = Tx, ex = ex)
}

# -------------------------------------------------------------
# Optional: split the open age group of the deaths (e.g. 80+)
# into 5-year groups up to the last age of the population (100+).
#
# Why: with an open group at 80+, e80 = 1 / m(80+), which depends on
# how old the population inside 80+ is. This biases e0 a little.
#
# How (simple Gompertz idea):
#   1. fit log(mx) = a + b * age on the 5-year groups from 'fit_from'
#      to the last closed group (e.g. 60-79) -> slope b
#   2. above the open age, rates follow the same slope b:
#      m(x) = c * exp(b * x)
#   3. choose c so that these rates, applied to the population in each
#      old group, give exactly the observed deaths in the open group
# Total deaths are unchanged; only their split by age is estimated.
# -------------------------------------------------------------
split_open_group <- function(age, deaths, pop_age, pop, fit_from = 60) {
  k <- length(age)
  open_age <- age[k]
  if (max(pop_age) <= open_age) {          # population not more detailed: nothing to do
    return(list(age = age, deaths = deaths, pop = regroup(pop_age, pop, age)))
  }
  # step 1: slope from the closed groups between fit_from and open_age
  exposure <- regroup(pop_age, pop, age)
  use <- age >= fit_from & age < open_age
  mid <- age[use] + 2.5
  slope <- coef(lm(log(deaths[use] / exposure[use]) ~ mid))[2]

  # step 2: old age groups, in 5 years, up to the population's open group
  old_age <- seq(open_age, max(pop_age), by = 5)
  old_pop <- regroup(pop_age, pop, old_age)
  shape   <- exp(slope * (old_age + 2.5))

  # step 3: level c so that expected deaths = observed open-group deaths
  c_level <- deaths[k] / sum(old_pop * shape)
  old_deaths <- old_pop * c_level * shape

  list(age    = c(age[-k], old_age),
       deaths = c(deaths[-k], old_deaths),
       pop    = c(exposure[-k], old_pop))
}
