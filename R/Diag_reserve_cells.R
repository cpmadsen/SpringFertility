# =============================================================================
# Diag_reserve_cells.R   --   READ-ONLY diagnostic. Changes no model, file or workbook.
#
# WHY: the Branch Care comparison shows the M2-refit model (no calibration scalar, k = 1) sitting
# ABOVE Branch's range for (a) low-reserve profiles and (b) profiles where AMH is high but AFC is
# low. This script checks, on OUR patients, whether that is a real problem (claim rate > 10% in
# those cells) or just a difference in populations.
#
# Run it from the same project folder as PipelineA_08_egg_M2_refit_v2.R (same data paths).
# Everything is written to output/egg_reserve_diag/ and printed. Send the whole folder back.
#
# HOW TO READ THE RESULT:
#   claim rate = share of patients whose M2 eggs were BELOW the guarantee threshold (target <= 10%).
#   obs_over_pred = mean observed M2 / mean predicted M2 (below 1 = model too optimistic there).
#   Only claim rates above 10% are a problem for Spring; below 10% is margin for Spring.
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(readr); library(tibble)
})

# ---- CONFIG (same as v2 script) ---------------------------------------------
TRAIN_PATH    <- "data/clean_data/cld_filtered.rds"
VAL_2025_PATH <- "data/spring_2025/2025 outcomes for risk premium validation.xlsx"
RESULTS_DIR   <- "outputs/egg_reserve_diag"
EGG_REGEX     <- "Oocyte (Cryopreservation|Freezing)|Egg Freez"
MIN_TOTAL_FOR_ZERO_FLAG <- 5
POOR_AFC <- 6; POOR_AMH <- 2.0; MIN_THR_1CY <- 3
AGE_FLOOR <- 32; AGE_MAX_TRAIN <- 43; AMH_CAP <- 12; AMH_FLOOR <- 0.01; AFC_CAP <- 40
P_GUAR <- 0.10

# The NEW M2 model exactly as it is in the workbook now (03_coefficients.csv, new_m2_model)
COEF  <- c(2.5510086133446506, -0.027615065697841036, 0.29840502827751963,
           0.031178060220490023, -0.0009813051926002823, 0.0008625634123483189)
THETA <- 9.202709120343535

dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)
out <- function(x, f) readr::write_csv(x, file.path(RESULTS_DIR, f))
show <- function(x, title) { cat("\n==", title, "==\n"); print(as.data.frame(x |> mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE) }

wilson <- function(x, n, z = 1.96) {
  p <- x / n; d <- 1 + z^2 / n; ctr <- p + z^2 / (2 * n)
  a <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)); cbind(lo = (ctr - a) / d, hi = (ctr + a) / d)
}
mu_m2 <- function(age, amh, afc) {
  a <- pmax(age, AGE_FLOOR); h <- log(pmin(pmax(amh, AMH_FLOOR), AMH_CAP)); f <- pmin(afc, AFC_CAP)
  exp(COEF[1] + COEF[2] * a + COEF[3] * h + COEF[4] * f + COEF[5] * f^2 + COEF[6] * a * f)
}

# ---- DATA: same filters as v2, but poor-reserve patients are KEPT (flagged) ------------------
raw <- if (exists("TRAIN_DF")) TRAIN_DF else readr::read_rds(TRAIN_PATH)
tcol <- intersect(c("treatment", "treatment_type", "procedure", "tx_type"), names(raw))[1]
raw$treatment <- if (is.na(tcol)) NA_character_ else as.character(raw[[tcol]])
raw <- raw |> mutate(across(any_of(c("age", "amh", "afc", "num_m2_eggs", "num_eggs_collected")), as.numeric))
tr <- raw |> filter(!is.na(age), !is.na(amh), !is.na(afc), !is.na(num_m2_eggs))
if (!all(is.na(tr$treatment))) tr <- tr |> filter(str_detect(treatment, regex("ICSI", ignore_case = TRUE)))
if ("num_eggs_collected" %in% names(tr))
  tr <- tr |> filter(!(num_m2_eggs == 0 & !is.na(num_eggs_collected) & num_eggs_collected >= MIN_TOTAL_FOR_ZERO_FLAG))
tr <- tr |> filter(age <= AGE_MAX_TRAIN, amh <= AMH_CAP, afc <= AFC_CAP) |> mutate(src = "training (IVF/ICSI)")

v25 <- if (exists("VAL_2025_DF")) VAL_2025_DF else if (file.exists(VAL_2025_PATH) && requireNamespace("openxlsx", quietly = TRUE)) openxlsx::read.xlsx(VAL_2025_PATH) else NULL
if (!is.null(v25)) {
  
  # Create a little table to show Lara which rows and variables of the selected 4 columns have NAs or NULLs.
  v25_with_NAs = as_tibble(v25) |> mutate(across(any_of(c("age", "amh", "afc", "num_m2_eggs")), as.numeric)) |>
    filter(is.na(age) | is.na(amh) | is.na(afc) | is.na(num_m2_eggs))
  
  write.csv(v25_with_NAs, "outputs/egg_reserve_diag/v25_with_NAs_or_NULLs.csv")
  
  v25 <- as_tibble(v25) |> mutate(across(any_of(c("age", "amh", "afc", "num_m2_eggs")), as.numeric)) |>
    filter(!is.na(age), !is.na(amh), !is.na(afc), !is.na(num_m2_eggs))
  if ("treatment" %in% names(v25)) v25 <- filter(v25, str_detect(treatment, regex(EGG_REGEX, ignore_case = TRUE)))
  v25 <- v25 |> filter(age <= AGE_MAX_TRAIN, amh <= AMH_CAP, afc <= AFC_CAP) |> mutate(src = "2025 egg freezing")
}
dat <- bind_rows(tr |> select(src, age, amh, afc, num_m2_eggs), if (!is.null(v25)) v25 |> select(src, age, amh, afc, num_m2_eggs)) |>
  mutate(mu = mu_m2(age, amh, afc), thr = qnbinom(P_GUAR, size = THETA, mu = mu),
         fail = num_m2_eggs < thr,
         poor = afc <= POOR_AFC & amh <= POOR_AMH,
         amh_band = cut(amh, c(-Inf, 1, 1.5, 2, 3, 4, 6, Inf), c("<=1", "1-1.5", "1.5-2", "2-3", "3-4", "4-6", ">6")),
         afc_band = cut(afc, c(-Inf, 6, 9, 12, 15, 20, 30, Inf), c("<=6", "7-9", "10-12", "13-15", "16-20", "21-30", ">30")),
         age_grp  = cut(age, c(-Inf, 34, 39, Inf), c("<=34", "35-39", "40+")),
         afc_grp  = cut(afc, c(-Inf, 11, 24, Inf), c("AFC<12", "AFC 12-24", "AFC 25+")))
cat("Rows used:\n"); print(table(dat$src))

summ <- function(df) df |> summarise(n = n(), mean_obs = mean(num_m2_eggs), mean_pred = mean(mu), obs_over_pred = mean_obs / mean_pred,
                                     claim_rate = mean(fail), .groups = "drop") |>
  mutate(ci_hi = wilson(round(claim_rate * n), n)[, "hi"], over_10pct = claim_rate > 0.10)

# ---- A. CLAIM RATE BY RESERVE CELL (AMH band x AFC band) -------------------------------------
A <- dat |> group_by(src, amh_band, afc_band) |> group_modify(~ summ(.x)) |> ungroup() |> arrange(src, amh_band, afc_band)
out(A, "A_claim_rate_by_AMH_x_AFC.csv")
show(A |> filter(n >= 25, claim_rate > 0.10 | obs_over_pred < 0.9), "A. CELLS (n>=25) with claim rate > 10% or observed < 90% of predicted")

# ---- B. DISCORDANT RESERVE: AMH high but AFC low (and the reverse) ----------------------------
B <- dat |> filter(!poor) |>
  mutate(profile = case_when(amh >= 4 & afc <= 15 ~ "AMH high / AFC low (AMH>=4, AFC<=15)",
                             amh <= 1.5 & afc >= 15 ~ "AMH low / AFC high (AMH<=1.5, AFC>=15)",
                             TRUE ~ "concordant")) |>
  group_by(src, profile) |> group_modify(~ summ(.x)) |> ungroup()
out(B, "B_discordant_AMH_AFC.csv"); show(B, "B. DISCORDANT AMH/AFC")

# ---- C. AGE x AFC (does an older, high-AFC patient behave as the model says?) --------------
C <- dat |> filter(!poor) |> group_by(src, age_grp, afc_grp) |> group_modify(~ summ(.x)) |> ungroup()
out(C, "C_age_by_AFC.csv"); show(C |> filter(n >= 25), "C. AGE x AFC (n>=25)")

# ---- D. ELIGIBILITY SCENARIOS: what each rule would exclude, and the claim rate of who is left ------
# offered = NOT (AFC <= a & AMH <= m) AND 1-cycle threshold >= cut. 'worst_cell' = highest claim rate among AMH x AFC cells with n >= 30.
scen <- tribble(~name, ~a, ~m, ~cut,
  "CURRENT (AFC<=6 & AMH<=2, cutoff 3)", 6, 2.0, 3,
  "cutoff 4",                             6, 2.0, 4,
  "AFC<=8 & AMH<=2",                      8, 2.0, 3,
  "AFC<=9 & AMH<=2",                      9, 2.0, 3,
  "AFC<=8 & AMH<=1.5",                    8, 1.5, 3,
  "AFC<=10 & AMH<=2, cutoff 4",          10, 2.0, 4,
  "AFC<=12 & AMH<=2",                    12, 2.0, 3,
  "AFC<=6 & AMH<=2, cutoff 5",            6, 2.0, 5)
D <- purrr::pmap_dfr(scen, function(name, a, m, cut) {
  purrr::map_dfr(unique(dat$src), function(s) {
    d <- filter(dat, src == s); off <- !(d$afc <= a & d$amh <= m) & d$thr >= cut; o <- d[off, ]
    cells <- o |> group_by(amh_band, afc_band) |> summarise(n = n(), r = mean(fail), .groups = "drop") |> filter(n >= 30)
    tibble(scenario = name, src = s, n_all = nrow(d), pct_offered = mean(off), claim_rate_offered = mean(o$fail),
           ci_hi = wilson(sum(o$fail), nrow(o))[, "hi"], claim_rate_excluded = if (any(!off)) mean(d$fail[!off]) else NA_real_,
           worst_cell_rate = if (nrow(cells)) max(cells$r) else NA_real_)
  })
})
out(D, "D_eligibility_scenarios.csv"); show(D, "D. ELIGIBILITY SCENARIOS")

# ---- E. WHAT OUR OWN PATIENTS DO NEAR EACH BRANCH PROFILE -----------------------------------
# neighbours: age +/- 3, AMH within x/÷ 1.4, AFC within +/- max(2, 20%)
br <- tribble(~age, ~amh, ~afc, ~branch_lo, ~branch_hi,
  28,.5,5,3,4, 32,.5,5,3,4, 35,.5,5,2,4, 38,.5,5,2,3, 41,.5,5,2,3,
  28,1,8,4,7, 32,1,8,4,7, 35,1,8,4,6, 38,1,8,4,6, 41,1,8,3,5,
  28,2,12,7,11, 32,2,12,7,11, 35,2,12,7,11, 38,2,12,6,10, 41,2,12,6,9,
  28,3,15,10,15, 32,3,15,10,15, 35,3,15,9,14, 38,3,15,9,14, 41,3,15,8,13,
  28,5,25,14,22, 32,5,25,14,22, 35,5,25,13,21, 38,5,25,13,20, 41,5,25,12,19,
  28,8,35,19,30, 32,8,35,19,30, 35,8,35,19,29, 38,8,35,18,28, 41,8,35,17,27,
  32,12,12,7,12, 32,12,40,18,30, 32,1,15,7,10, 32,6,15,9,15, 32,3,8,5,8, 32,3,30,14,22)
nb <- function(s, a, h, f) dat |> filter(src == s, abs(age - a) <= 3, abs(log(amh / h)) <= log(1.4), abs(afc - f) <= pmax(2, 0.2 * f))
E <- purrr::pmap_dfr(br, function(age, amh, afc, branch_lo, branch_hi) {
  t1 <- nb("training (IVF/ICSI)", age, amh, afc)
  t2 <- if (!is.null(v25)) nb("2025 egg freezing", age, amh, afc) else dat[0, ]
  tibble(age, amh, afc, branch_lo, branch_hi, charm_pred = mu_m2(age, amh, afc), charm_threshold = qnbinom(P_GUAR, size = THETA, mu = mu_m2(age, amh, afc)),
         n_train = nrow(t1), obs_mean_train = mean(t1$num_m2_eggs), obs_median_train = median(t1$num_m2_eggs),
         obs_p10_train = if (nrow(t1)) quantile(t1$num_m2_eggs, 0.10, names = FALSE) else NA_real_,
         claim_rate_train = mean(t1$fail),
         n_2025 = nrow(t2), obs_mean_2025 = mean(t2$num_m2_eggs), claim_rate_2025 = mean(t2$fail))
}) |> mutate(branch_mid = (branch_lo + branch_hi) / 2,
             closer_to = case_when(n_train < 15 ~ "too few patients (<15)",
                                   abs(obs_mean_train - charm_pred) <= abs(obs_mean_train - branch_mid) ~ "Charm", TRUE ~ "Branch"))
out(E, "E_our_patients_near_Branch_profiles.csv"); show(E |> select(age, amh, afc, branch_lo, branch_hi, charm_pred, n_train, obs_mean_train, obs_p10_train, charm_threshold, claim_rate_train, n_2025, obs_mean_2025, closer_to), "E. OUR PATIENTS NEAR EACH BRANCH PROFILE")
cat("\nSummary of E (profiles with >= 15 training patients):\n"); print(table(E$closer_to))
cat("\nDone. Files in ", RESULTS_DIR, "\n")
