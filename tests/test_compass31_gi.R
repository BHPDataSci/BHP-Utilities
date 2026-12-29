# Run from the project root with Rscript tests/test_compass31_gi.R
source(here::here("R", "ScoreCOMPASS31.R"))

# Synthetic COVIDBRAIN export. Other domains score zero.
# Q12-Q15 contribute 3 points, diarrhea adds 7 and constipation adds 5.
df_Base <- data.frame(
  compass1 = 0, compass2 = NA, compass3 = NA, compass4raw = NA,
  compass5 = 0, compass6cat___1 = 0, compass6cat___2 = 0, compass7raw = NA,
  compass8raw = 3, compass9 = 0, compass10 = 0, compass11raw = 1,
  compass12raw = 2, compass13 = 1, compass14 = 0, compass15 = 1,
  compass16 = 1, compass17 = 2, compass18 = 3, compass19raw = 3,
  compass20 = 1, compass21 = 1, compass22 = 1, compass23raw = 2,
  compass24 = 0, compass25 = 0, compass26 = 0,
  compass27 = 0, compass28 = NA, compass29 = 0, compass30 = NA,
  compass31raw = 1, compass_gi = NA_real_, compass_tot = 0
)

df_Raw <- df_Base[rep(1, 4), ]
df_Raw$compass16 <- c(0, 1, 0, 1)
df_Raw$compass20 <- c(0, 0, 1, 1)
df_Raw[c(1, 3), c("compass17", "compass18", "compass19raw")] <- NA
df_Raw[c(1, 2), c("compass21", "compass22", "compass23raw")] <- NA
df_Scored <- ScoreCOMPASS31(df_Raw)
expected <- c(3, 10, 8, 15) * (25 / 28)
stopifnot(
  all(abs(df_Scored$compass_gi - expected) < 1e-10),
  all(abs(df_Scored$compass_tot - expected) < 1e-10),
  identical(as.logical(df_Scored$flag_gi_yes_yes_branch), c(FALSE, FALSE, FALSE, TRUE)),
  !any(df_Scored$flag_compass_missing_required)
)

# Both symptoms were reported. Each of the 12 answers is now required.
vars_GI <- names(df_Base)[match("compass12raw", names(df_Base)):match("compass23raw", names(df_Base))]
df_Missing <- df_Base[rep(1, length(vars_GI)), ]
for (i in seq_along(vars_GI)) {
  df_Missing[[vars_GI[i]]][i] <- NA
}
df_Missing <- rbind(df_Missing, df_Base, df_Base)
df_Missing$compass16[13] <- 2
df_Missing$compass20[14] <- 2
df_Check <- ScoreCOMPASS31(df_Missing)
stopifnot(all(is.na(df_Check$compass_gi)), all(is.na(df_Check$compass_tot)),
          all(df_Check$flag_compass_missing_required))

# Retained answers after a no must be flagged but cannot add points.
df_Changed <- df_Base
df_Changed$compass16 <- 0
df_Changed$compass20 <- 0
df_Check <- ScoreCOMPASS31(df_Changed)
stopifnot(abs(df_Check$compass_gi - 3 * (25 / 28)) < 1e-10,
          df_Check$flag_gi_diarrhea_followup_after_no,
          df_Check$flag_gi_constipation_followup_after_no)
