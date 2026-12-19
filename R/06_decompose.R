# =============================================================
# 06_decompose.R
# Tools to explain year-to-year changes.
# =============================================================

# Arriaga (1984) decomposition of the change in life expectancy
# between two life tables with the same age groups.
# Returns the contribution (in years) of each age group; they add up
# exactly to e0(lt2) - e0(lt1).
arriaga <- function(lt1, lt2) {
  k  <- nrow(lt1)
  l1 <- lt1$lx / lt1$lx[1];  l2 <- lt2$lx / lt2$lx[1]   # survivors as proportions
  L1 <- lt1$Lx / lt1$lx[1];  L2 <- lt2$Lx / lt2$lx[1]
  T1 <- lt1$Tx / lt1$lx[1];  T2 <- lt2$Tx / lt2$lx[1]

  contrib <- numeric(k)
  for (i in 1:k) {
    if (i < k) {
      direct   <- l1[i] * (L2[i] / l2[i] - L1[i] / l1[i])
      indirect <- T2[i + 1] * (l1[i] / l2[i] - l1[i + 1] / l2[i + 1])
      contrib[i] <- direct + indirect
    } else {                                   # open age group
      contrib[i] <- l1[i] * (T2[i] / l2[i] - T1[i] / l1[i])
    }
  }
  data.frame(age = lt1$age, contribution = contrib)
}

# Change in births between two years split into:
#   rate effect      = change due to age-specific fertility rates
#   structure effect = change due to the number of women at each age
# (Kitagawa: each effect is weighted by the average of the other factor)
births_change <- function(a1, a2) {
  rate_effect      <- sum((a2$asfr - a1$asfr) * (a1$women + a2$women) / 2)
  structure_effect <- sum((a2$women - a1$women) * (a1$asfr + a2$asfr) / 2)
  c(total = sum(a2$births) - sum(a1$births),
    rate_effect = rate_effect, structure_effect = structure_effect)
}
