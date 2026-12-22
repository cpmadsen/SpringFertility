# =============================================================================
# PipelineA_08_egg_M2_refit_v2.R   (supersedes PipelineA_08_egg_M2_refit.R)
#
# WHAT CHANGED IN v2 (from the Fix_scalar_k.R diagnostics on the real data, Dec 2026):
#   1. Fits on ICSI cycles only (conventional IVF has unreliable M2: ~44% recorded as 0).   [ICSI_ONLY]
#   2. Drops suspect zeros: M2 = 0 while total eggs collected >= 5.                          [DROP_SUSPECT_ZEROS]
#   3. NO calibration scalar. k is fixed at 1 (USE_K = FALSE). Diagnostics showed ~1.076 of the
#      needed k was only whole-number thresholds; the genuine misfit left was ~1.02.
#   4. Threshold rule is selectable [THR_RULE]. DEFAULT = "quantile" (conservative for Spring):
#      T = qnbinom(0.10), the LARGEST whole number whose payout probability P(eggs < T) is <= 10%.
#      Every profile pays at most 10% by the model (about 7-8% on average), so >= 90% of patients
#      reach the threshold. Alternative "integer_aware" picks q or q+1 to average 10% (fair, not
#      conservative: some profiles pay above 10%).
#   5. Acceptance checks follow the rule: "quantile" must NOT exceed 10% (lower is fine);
#      "integer_aware" must land within 1.5 points of 10%.
#   6. 2025 check also reports mean predicted vs observed M2 (egg freezers yield more than the
#      training population) as INFORMATION; no adjustment is applied.
#   New outputs go to data/models_m2_v2 and outputs/egg_m2_refit_v2 (v1 outputs untouched).
#
# PURPOSE
#   Refit the egg freezing model on MATURE eggs (num_m2_eggs) instead of total
#   eggs retrieved (num_eggs_collected), recalibrate, rebuild the 1-cycle and
#   2-cycle thresholds and the lookup grid, and produce every number the Excel
#   workbook and the P&L need. Same model structure as today (Spec 2, NegBin,
#   analytic 2-cycle convolution) so the workbook formulas keep their shape.
#
# NOTHING IS OVERWRITTEN. New files go to MODEL_DIR (data/models_m2_v2) and
# RESULTS_DIR (outputs/egg_m2_refit_v2). The v1 outputs and the old
# *_revised_modeling_statistics_end.rds models are untouched.
#
# BEFORE RUNNING (decisions - see the steps note from Lara):
#   * FIT_SUBSET: "ALL" = same cycle population as today's egg model;
#                 "EGG" = oocyte-cryopreservation cycles only. Run
#                 Diag_M2_vs_Total.R first and choose; default "ALL" for continuity.
#   * MIN_THR_1CY: proposed 'not offered' floor, now on the M2 scale. Spring to confirm.
#   * AGE_GATE: leave NA until Lara/Spring decide (40 or 42). If set, patients with
#               AFC <= 6 and age >= AGE_GATE are also ineligible.
#
# RUN FROM THE PROJECT ROOT (same as PipelineA_01/02/05).
# NEEDS: dplyr, tidyr, purrr, stringr, readr, tibble, MASS; openxlsx for the 2025 file.
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr)
  library(stringr); library(readr); library(tibble)
})
set.seed(123)

# ---- 0. CONFIG -------------------------------------------------------------
TRAIN_PATH    <- "data/clean_data/cld_filtered.rds"
VAL_2025_PATH <- "data/spring_2025/2025 outcomes for risk premium validation.xlsx"
MODEL_DIR     <- "data/models_m2_v2"
RESULTS_DIR   <- "outputs/egg_m2_refit_v2"

FIT_SUBSET          <- "ALL"     # "ALL" or "EGG" (EGG only works if the training file has egg-freezing cycles; it has none today)
ICSI_ONLY           <- TRUE      # v2: fit on ICSI cycles only (needs a treatment column)
DROP_SUSPECT_ZEROS  <- TRUE      # v2: drop M2 == 0 where total eggs collected >= MIN_TOTAL_FOR_ZERO_FLAG
MIN_TOTAL_FOR_ZERO_FLAG <- 5
USE_K               <- FALSE     # v2: FALSE = no calibration scalar (k = 1). TRUE = old behaviour (grid-search k)
THR_RULE            <- "quantile"        # "quantile" (conservative for Spring, default) or "integer_aware" (averages 10%)
FAIL_TOL            <- 0.015     # integer_aware: hard stop if training fail rate is further than this from 10%
                                 # quantile: hard stop only if training fail rate EXCEEDS 10% + 0.5 points
BAND_LO <- 0.07; BAND_HI <- 0.13 # warn if a band falls outside this
EGG_REGEX           <- "Oocyte (Cryopreservation|Freezing)|Egg Freez"
EXCLUDE_POOR_IN_FIT <- TRUE      # drop AFC<=6 & AMH<=2 before fitting (as today)
POOR_AFC <- 6; POOR_AMH <- 2.0
AGE_FLOOR <- 32; AGE_MAX_TRAIN <- 43; AMH_CAP <- 12; AMH_FLOOR <- 0.01; AFC_CAP <- 40
OUTLIER_Q <- 0.99                # drop M2 above the 99th percentile (as PipelineA_01 does for total eggs)
P_GUAR    <- 0.10                # threshold = 10th percentile (90% guarantee)
TARGET_FAIL <- 0.10
MIN_THR_1CY <- 3                 # PROPOSED: not offered if 1-cycle M2 threshold < this. Spring to confirm.
CAP_1CY <- 14; CAP_2CY <- 28     # client rule, in M2 eggs
AGE_GATE <- NA                   # e.g. 40 or 42; NA = no extra age gate

# Current (total-egg) parameters, for before/after comparisons only
COEF_OLD  <- c(3.06911765, -0.03981652, 0.3488563, 0.01406506, -0.00141936, 0.00180952)
THETA_OLD <- 9.834367
K_OLD     <- 1.09538

dir.create(MODEL_DIR,   showWarnings = FALSE, recursive = TRUE)
dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)
out <- function(x, f) readr::write_csv(x, file.path(RESULTS_DIR, f))

# ---- 1. HELPERS --------------------------------------------------------------
wilson <- function(x, n, z = 1.96) {
  if (is.na(n) || n == 0) return(c(NA_real_, NA_real_))
  p <- x / n; d <- 1 + z^2 / n; ctr <- p + z^2 / (2 * n)
  a <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)); c((ctr - a) / d, (ctr + a) / d)
}
make_nd <- function(age, amh, afc) {
  a <- pmin(pmax(amh, AMH_FLOOR), AMH_CAP)
  tibble(age_model = pmax(age, AGE_FLOOR), amh_m = a, log_amh = log(a), afc_m = pmin(afc, AFC_CAP))
}
mu_old <- function(age, amh, afc, k = K_OLD) {
  n <- make_nd(age, amh, afc)
  k * exp(COEF_OLD[1] + COEF_OLD[2] * n$age_model + COEF_OLD[3] * n$log_amh + COEF_OLD[4] * n$afc_m +
            COEF_OLD[5] * n$afc_m^2 + COEF_OLD[6] * n$age_model * n$afc_m)
}
calibrate_k <- function(y, mu, theta) {
  ks <- seq(0.60, 1.60, by = 0.0005)
  r  <- vapply(ks, function(k) mean(y < qnbinom(P_GUAR, size = theta, mu = k * mu)), numeric(1))
  best <- abs(r - TARGET_FAIL) == min(abs(r - TARGET_FAIL))
  list(k = median(ks[best]), rate = r[best][1])
}
# Threshold rule. T is the number of M2 eggs below which the guarantee pays (pays when eggs < T).
#   quantile:      T = qnbinom(0.10)  -> smallest whole number whose CDF reaches 10%; P(eggs < T) averages only ~7.6%
#   integer_aware: T = q or q+1, whichever makes P(eggs < T) closest to 10%; averages ~10% with k = 1
thr_fun <- function(mu, theta) {
  q <- qnbinom(P_GUAR, size = theta, mu = mu)
  if (THR_RULE == "quantile") return(q)
  a <- pnbinom(q - 1, size = theta, mu = mu); b <- pnbinom(q, size = theta, mu = mu)
  ifelse(abs(a - P_GUAR) <= abs(b - P_GUAR), q, q + 1)
}
age_band <- function(x) cut(x, c(-Inf, 34, 37, 40, 43, Inf), c("<=34", "35-37", "38-40", "41-43", ">43"))

SPECS <- list(
  spec1 = num_m2_eggs ~ age_model + amh_m + afc_m + age_model:afc_m,
  spec2 = num_m2_eggs ~ age_model + log_amh + afc_m + I(afc_m^2) + age_model:afc_m,           # current structure
  spec3 = num_m2_eggs ~ age_model + log_amh + afc_m + I(afc_m^2) + age_model:afc_m + age_model:log_amh
)
fit_spec <- function(df, spec = "spec2") {
  m  <- suppressWarnings(MASS::glm.nb(SPECS[[spec]], data = df))
  mu <- predict(m, type = "response")
  cal <- calibrate_k(df$num_m2_eggs, mu, m$theta)          # k the OLD quantile rule would need (diagnostic)
  list(model = m, theta = m$theta, k = if (USE_K) cal$k else 1, k_needed_quantile_rule = cal$k, fail_rate = cal$rate, mu0 = mu)
}
predict_mu <- function(fit, age, amh, afc) fit$k * predict(fit$model, newdata = make_nd(age, amh, afc), type = "response")

# ---- 2. TRAINING DATA ----------------------------------------------------------
raw <- if (exists("TRAIN_DF")) TRAIN_DF else readr::read_rds(TRAIN_PATH)
stopifnot(all(c("age", "amh", "afc", "num_m2_eggs") %in% names(raw)))
tcol <- intersect(c("treatment", "treatment_type", "procedure", "tx_type"), names(raw))[1]
raw$treatment <- if (is.na(tcol)) NA_character_ else as.character(raw[[tcol]])
if (!"pat_id" %in% names(raw)) raw$pat_id <- seq_len(nrow(raw))
dcol <- intersect(c("treatment_start_date", "tx_start"), names(raw))[1]
raw$tx_start <- if (is.na(dcol)) as.Date(NA) else as.Date(raw[[dcol]])
raw$yr <- if ("the_year" %in% names(raw)) raw$the_year else as.integer(format(raw$tx_start, "%Y"))
raw <- raw |> mutate(across(any_of(c("age", "amh", "afc", "num_m2_eggs", "num_eggs_collected")), as.numeric))

att <- tibble(step = "raw rows", n = nrow(raw))
d <- raw |> filter(!is.na(age), !is.na(amh), !is.na(afc), !is.na(num_m2_eggs))
att <- bind_rows(att, tibble(step = "complete age/AMH/AFC/M2", n = nrow(d)))
if (ICSI_ONLY) {
  if (all(is.na(d$treatment))) stop("ICSI_ONLY = TRUE but the training file has no treatment column (looked for treatment, treatment_type, procedure, tx_type). Fix the column name or set ICSI_ONLY <- FALSE and tell Lara.")
  d <- d |> filter(!is.na(treatment), str_detect(treatment, regex("ICSI", ignore_case = TRUE)))
  att <- bind_rows(att, tibble(step = "ICSI cycles only", n = nrow(d)))
  if (nrow(d) < 0.5 * att$n[2]) message("WARNING: ICSI filter removed more than half of the cycles - check the treatment labels: ", paste(head(unique(raw$treatment), 8), collapse = " | "))
}
if (DROP_SUSPECT_ZEROS) {
  if ("num_eggs_collected" %in% names(d) && any(!is.na(d$num_eggs_collected))) {
    d <- d |> filter(!(num_m2_eggs == 0 & !is.na(num_eggs_collected) & num_eggs_collected >= MIN_TOTAL_FOR_ZERO_FLAG))
    att <- bind_rows(att, tibble(step = paste0("drop suspect zeros (M2=0, total>=", MIN_TOTAL_FOR_ZERO_FLAG, ")"), n = nrow(d)))
  } else message("WARNING: num_eggs_collected missing - suspect-zero rule NOT applied")
}
if (FIT_SUBSET == "EGG") {
  d <- d |> filter(!is.na(treatment), str_detect(treatment, regex(EGG_REGEX, ignore_case = TRUE)))
  att <- bind_rows(att, tibble(step = "egg freezing cycles only", n = nrow(d)))
}
d <- d |> filter(age <= AGE_MAX_TRAIN, amh <= AMH_CAP, afc <= AFC_CAP)
att <- bind_rows(att, tibble(step = "age<=43, AMH<=12, AFC<=40", n = nrow(d)))
if (EXCLUDE_POOR_IN_FIT) {
  d <- d |> filter(!(afc <= POOR_AFC & amh <= POOR_AMH))
  att <- bind_rows(att, tibble(step = "excl. poor reserve (AFC<=6 & AMH<=2)", n = nrow(d)))
}
cap_val <- round(quantile(d$num_m2_eggs, OUTLIER_Q))
d <- d |> filter(num_m2_eggs <= cap_val)
att <- bind_rows(att, tibble(step = paste0("M2 <= 99th pct (", cap_val, ")"), n = nrow(d)))
d <- bind_cols(d, make_nd(d$age, d$amh, d$afc))
cat("\n== TRAINING ATTRITION ==\n"); print(as.data.frame(att)); out(att, "01_attrition.csv")
stopifnot(nrow(d) >= 1000)

# ---- 3. SPEC COMPARISON (information only; workbook is built for Spec 2) -------
bands_for <- function(df) {
  qa <- quantile(df$amh, 0:4 / 4); qf <- quantile(df$afc, 0:4 / 4)
  list(age = age_band(df$age), amh = cut(df$amh, unique(qa), include.lowest = TRUE),
       afc = cut(df$afc, unique(qf), include.lowest = TRUE))
}
band_dev <- function(df, fail) {
  bs <- bands_for(df)
  imap_dfr(bs, ~ tibble(cut = .y, level = as.character(.x), fail = fail) |> group_by(cut, level) |>
             summarise(n = n(), rate = mean(fail), .groups = "drop")) |> filter(n >= 30)
}
spec_cmp <- imap_dfr(names(SPECS), function(s, i) {
  f <- fit_spec(d, s)
  fail <- d$num_m2_eggs < thr_fun(f$k * f$mu0, f$theta)
  bd <- band_dev(d, fail)
  tibble(spec = s, AIC = AIC(f$model), theta = f$theta, k = f$k, k_needed_quantile_rule = f$k_needed_quantile_rule, overall_fail = mean(fail),
         worst_band_dev = max(abs(bd$rate - TARGET_FAIL)))
}) |> mutate(dAIC_vs_spec2 = AIC - AIC[spec == "spec2"])

cat("\n== SPEC COMPARISON ON M2 (workbook is built for spec2) ==\n"); print(as.data.frame(spec_cmp), digits = 4)
out(spec_cmp, "02_spec_comparison.csv")

if (any(spec_cmp$dAIC_vs_spec2 < -10 & spec_cmp$spec != "spec2"))
  message("NOTE: another spec beats spec2 by dAIC > 10. Do NOT switch without Lara - it changes the workbook formulas.")

# ---- 4. FINAL FIT: SPEC 2 ON M2 + CALIBRATION ------------------------------------
fit <- fit_spec(d, "spec2")
d$mu <- fit$k * fit$mu0
d$thr <- thr_fun(d$mu, fit$theta)
d$fail1 <- d$num_m2_eggs < d$thr
cf <- unname(coef(fit$model))

cat(sprintf("\n== FINAL M2 MODEL ==\n theta: %.6f (was %.6f)   k used: %.5f (was %.5f)   training fail rate: %.4f (target %.2f)   n = %d\n",
            fit$theta, THETA_OLD, fit$k, K_OLD, mean(d$fail1), TARGET_FAIL, nrow(d)))

cat(sprintf(" k the OLD quantile rule would need on this data: %.4f (NOT applied; whole-number thresholds explain most of it. Expect ~1.08-1.10)\n", fit$k_needed_quantile_rule))
cat(sprintf(" threshold rule: %s | scalar used: %s\n", THR_RULE, if (USE_K) "yes" else "no (k = 1)"))
coef_tab <- tibble(term = c("(Intercept)", "age_model", "log(amh)", "afc", "I(afc^2)", "age_model:afc"),
                   old_total_model = COEF_OLD, new_m2_model = cf)
print(as.data.frame(coef_tab), digits = 6); out(coef_tab, "03_coefficients.csv")
if (THR_RULE == "quantile") {                                       # ACCEPTANCE TEST 1: must not pay MORE than 10% (lower = conservative)
  stopifnot(mean(d$fail1) <= TARGET_FAIL + 0.005)
} else stopifnot(abs(mean(d$fail1) - TARGET_FAIL) < FAIL_TOL)

band_tab <- band_dev(d, d$fail1)

cat(if (THR_RULE == "quantile") sprintf("\n  1-cycle fail rate by band (conservative rule: want at most 10%%, never above %.0f%%):\n", 100 * BAND_HI)
    else sprintf("\n  1-cycle fail rate by band (want %.0f-%.0f%% everywhere):\n", 100 * BAND_LO, 100 * BAND_HI)); print(as.data.frame(band_tab), digits = 3)

out(band_tab, "03_calibration_by_band.csv")
if (any(band_tab$rate > BAND_HI | (THR_RULE != "quantile" & band_tab$rate < BAND_LO)))
  message("WARNING: at least one band pays above ", 100 * BAND_HI, "%", if (THR_RULE != "quantile") paste0(" or below ", 100 * BAND_LO, "%") else "", " - review before sign-off")  # TEST 2

saveRDS(fit$model, file.path(MODEL_DIR, "egg_1_model_m2.rds"))
saveRDS(list(theta = fit$theta, k = fit$k, coef = cf, n_fit = nrow(d), fit_subset = FIT_SUBSET,
             created = Sys.time()), file.path(MODEL_DIR, "egg_m2_params.rds"))

# ---- 5. PSEUDO OUT-OF-TIME: HOLD OUT THE LATEST YEAR IN TRAINING -----------------
hold <- NULL
if (!all(is.na(d$yr))) {
  last <- max(d$yr, na.rm = TRUE); trh <- filter(d, yr < last); teh <- filter(d, yr == last)
  if (nrow(trh) >= 500 && nrow(teh) >= 100) {
    fh <- fit_spec(trh, "spec2")
    th <- fh$k * predict(fh$model, newdata = make_nd(teh$age, teh$amh, teh$afc), type = "response")
    thr_h <- thr_fun(th, fh$theta); x <- sum(teh$num_m2_eggs < thr_h)
    ci <- wilson(x, nrow(teh))
    hold <- tibble(holdout_year = last, n_fit = nrow(trh), n_test = nrow(teh), k = fh$k, theta = fh$theta,
                   claim_rate_m2 = x / nrow(teh), ci_lo = ci[1], ci_hi = ci[2])
    cat("\n== HOLD-OUT OF LATEST TRAINING YEAR (fit on earlier years only) ==\n"); print(as.data.frame(hold), digits = 3)
    out(hold, "04_holdout_latest_year.csv")
  }
}

# ---- 6. 2-CYCLE: IS THE INDEPENDENCE ASSUMPTION OK? --------------------------------
if (!all(is.na(d$tx_start))) {
  d$pres <- (d$num_m2_eggs - d$mu) / sqrt(d$mu + d$mu^2 / fit$theta)
  pr <- d |> arrange(pat_id, tx_start) |> group_by(pat_id) |>
    mutate(next_start = lead(tx_start), r_next = lead(pres)) |> ungroup() |>
    filter(!is.na(next_start), as.numeric(next_start - tx_start) <= 365)
  if (nrow(pr) >= 50) {
    rho <- cor(pr$pres, pr$r_next)
    two <- tibble(n_pairs = nrow(pr), residual_correlation_cycle1_cycle2 = rho)
    cat(sprintf("\n== 2-CYCLE CHECK ==\n  patients with a 2nd cycle within 365 days: %d; residual correlation between their two cycles: %.3f\n", nrow(pr), rho))
    cat("  (0 = independent, as assumed. Above ~0.15 means the same patient tends to repeat a good/bad cycle -> 2-cycle claim rate runs above the model.)\n")
    out(two, "05_two_cycle_independence.csv")
  }
}

# ---- 7. LOOKUP GRID (same 1,040 profiles as EggLookup2) ---------------------------
ages <- c(28, 30, 32, 34:43); amhs <- c(0.3, 0.5, 1, 1.5, 2, 3, 4, 6, 10, 12); afcs <- c(3, 6, 9, 12, 15, 20, 25, 30, 40)
g <- expand.grid(Age = ages, AMH = amhs, AFC = afcs) |> as_tibble() |>
  filter(!(AFC <= POOR_AFC & AMH <= POOR_AMH)) |> arrange(Age, AMH, AFC)
stopifnot(nrow(g) == 1040)
mu1 <- predict_mu(fit, g$Age, g$AMH, g$AFC)
g <- g |> dplyr::mutate(
  Expected_Eggs_1cy = round(mu1, 1), Expected_Eggs_2cy_Cumulative = round(2 * mu1, 1),
  Threshold_1cy_90pct = thr_fun(mu1, fit$theta),
  Threshold_2cy_Cumulative_90pct = thr_fun(2 * mu1, fit$theta),
  Threshold_Increment = Threshold_2cy_Cumulative_90pct - Threshold_1cy_90pct,
  Threshold_1cy_x2_UpperBound = 2 * Threshold_1cy_90pct,
  P_Fail_1cy_Check = pnbinom(Threshold_1cy_90pct - 1, size = fit$theta, mu = mu1),
  P_Fail_2cy_Check = pnbinom(Threshold_2cy_Cumulative_90pct - 1, size = fit$theta, mu = 2 * mu1))
out(g, "06_EggLookup2_M2.csv")                      # paste-ready: same 11 columns as the workbook tab
# 2-CYCLE METHOD NOTE (separate from the M2 issue - needs a decision):
#   The workbook uses  qnbinom(0.10, size = theta, mu = 2*mu)  ("legacy", kept above so the workbook formulas keep their shape).
#   The exact sum of TWO INDEPENDENT NegBin(size theta, mean mu) cycles is NegBin(size = 2*theta, mean = 2*mu).
#   The legacy form therefore assumes cycles are positively correlated (rho ~ mu/(mu+theta)), not independent.
#   Column Threshold_2cy_if_independent below shows the independent-cycles answer. Section 6 estimates the real
#   cycle-to-cycle correlation from the data; Lara decides which one the product should use.
gx <- g |> mutate(
  Threshold_2cy_if_independent = thr_fun(2 * mu1, 2 * fit$theta),
  Threshold_1cy_capped14 = pmin(Threshold_1cy_90pct, CAP_1CY), Threshold_2cy_capped28 = pmin(Threshold_2cy_Cumulative_90pct, CAP_2CY),
  Gate_age = if (is.na(AGE_GATE)) FALSE else (AFC <= POOR_AFC & Age >= AGE_GATE),
  Offered = Threshold_1cy_90pct >= MIN_THR_1CY & !Gate_age)
out(gx, "06_EggLookup2_M2_extended.csv")
n_viol <- sum(g$Threshold_2cy_Cumulative_90pct < g$Threshold_1cy_90pct | g$Threshold_2cy_Cumulative_90pct > 2 * g$Threshold_1cy_90pct)
if (n_viol > 0) message("NOTE: ", n_viol, " of ", nrow(g), " grid rows have T2 outside [T1, 2*T1] (the same is true of the current EggLookup2, e.g. 28/3/3 has T1=7, T2=15). ",
                        "Do not describe the 2-cycle threshold as 'always between T1 and 2xT1' in the memo / Product Overview.")
cat(sprintf("\n== GRID: %d profiles; mean 1-cycle threshold %.1f; %d (%.1f%%) below %d (not offered)\n",
            nrow(g), mean(g$Threshold_1cy_90pct), sum(!gx$Offered), 100 * mean(!gx$Offered), MIN_THR_1CY))

# ---- 8. ELIGIBILITY / P&L INPUTS: old (total-egg) rule vs new (M2) rule ----------
elig_tab <- function(df, label) {
  n <- nrow(df)
  mu_n <- predict_mu(fit, df$age, df$amh, df$afc)
  t_new <- thr_fun(mu_n, fit$theta)
  t_old <- qnbinom(P_GUAR, size = THETA_OLD, mu = mu_old(df$age, df$amh, df$afc))      # old rule on purpose (quantile + k)
  poor <- df$afc <= POOR_AFC & df$amh <= POOR_AMH
  oor  <- df$age > AGE_MAX_TRAIN | df$amh > AMH_CAP | df$afc > AFC_CAP
  agegate <- if (is.na(AGE_GATE)) rep(FALSE, n) else (df$afc <= POOR_AFC & df$age >= AGE_GATE)
  base <- !poor & !oor & !agegate
  tibble(dataset = label, n = n,
         pct_poor_reserve = 100 * mean(poor), pct_out_of_range = 100 * mean(oor), pct_age_gate = 100 * mean(agegate),
         pct_not_offered_old_basis = 100 * mean(base & t_old < MIN_THR_1CY),
         pct_not_offered_m2_basis  = 100 * mean(base & t_new < MIN_THR_1CY),
         pct_eligible_and_offered_old = 100 * mean(base & t_old >= MIN_THR_1CY),
         pct_eligible_and_offered_m2  = 100 * mean(base & t_new >= MIN_THR_1CY),
         mean_thr_1cy_old = mean(t_old[base]), mean_thr_1cy_m2 = mean(t_new[base]),
         pct_cap14_binds_old = 100 * mean(t_old[base] > CAP_1CY), pct_cap14_binds_m2 = 100 * mean(t_new[base] > CAP_1CY),
         model_implied_fail_1cy = mean(pnbinom(t_new[base & t_new >= MIN_THR_1CY] - 1, size = fit$theta, mu = mu_n[base & t_new >= MIN_THR_1CY])),
         # 2-cycle fail rate implied by the legacy threshold if the legacy distribution is the truth (~10% by construction)
         model_implied_fail_2cy = mean(pnbinom(thr_fun(2 * mu_n[base & t_new >= MIN_THR_1CY], fit$theta) - 1,
                                               size = fit$theta, mu = 2 * mu_n[base & t_new >= MIN_THR_1CY])),
         # ... and the fail rate of that SAME threshold if the two cycles were truly independent (exact sum = size 2*theta)
         fail_2cy_legacy_thr_if_independent = mean(pnbinom(thr_fun(2 * mu_n[base & t_new >= MIN_THR_1CY], fit$theta) - 1,
                                               size = 2 * fit$theta, mu = 2 * mu_n[base & t_new >= MIN_THR_1CY])))
}
sets <- list(`training (all cycles)` = d)
if ("treatment" %in% names(d) && any(!is.na(d$treatment) & str_detect(d$treatment, regex(EGG_REGEX, ignore_case = TRUE))))
  sets[["training (egg freezing only)"]] <- filter(d, str_detect(treatment, regex(EGG_REGEX, ignore_case = TRUE)))

# ---- 9. 2025 OUT-OF-TIME CHECK (M2 vs NEW M2 thresholds) --------------------------
v25 <- if (exists("VAL_2025_DF")) VAL_2025_DF else if (file.exists(VAL_2025_PATH) && requireNamespace("openxlsx", quietly = TRUE)) openxlsx::read.xlsx(VAL_2025_PATH) else NULL
if (!is.null(v25)) {
  v25 <- as_tibble(v25) |> mutate(across(any_of(c("age", "amh", "afc", "num_m2_eggs")), as.numeric))
  if ("id" %in% names(v25) && !"patient_id" %in% names(v25)) v25 <- rename(v25, patient_id = id)
  v25 <- v25 |> filter(!is.na(age), !is.na(amh), !is.na(afc), !is.na(num_m2_eggs))
  if ("treatment" %in% names(v25)) v25 <- filter(v25, str_detect(treatment, regex(EGG_REGEX, ignore_case = TRUE)))
  sets[["2025 egg freezing"]] <- v25
  mu25 <- predict_mu(fit, v25$age, v25$amh, v25$afc)
  v25 <- v25 |> mutate(mu_new = mu25, thr_new = thr_fun(mu25, fit$theta), thr_quantile_rule = qnbinom(P_GUAR, size = fit$theta, mu = mu25),
                       thr_old = qnbinom(P_GUAR, size = THETA_OLD, mu = mu_old(age, amh, afc)),
                       eligible = !(afc <= POOR_AFC & amh <= POOR_AMH) & !(age > AGE_MAX_TRAIN | amh > AMH_CAP | afc > AFC_CAP) &
                                  thr_new >= MIN_THR_1CY &
                                  (if (is.na(AGE_GATE)) TRUE else !(afc <= POOR_AFC & age >= AGE_GATE)))
  ev <- filter(v25, eligible)
  x_new <- sum(ev$num_m2_eggs < ev$thr_new); x_old <- sum(ev$num_m2_eggs < ev$thr_old)
  ci <- wilson(x_new, nrow(ev))
  val25 <- tibble(n_eligible = nrow(ev), claim_rate_old_thresholds = x_old / nrow(ev),
                  claim_rate_new_m2_thresholds = x_new / nrow(ev), ci_lo = ci[1], ci_hi = ci[2],
                  claim_rate_new_cap14 = mean(ev$num_m2_eggs < pmin(ev$thr_new, CAP_1CY)),
                  claim_rate_quantile_rule_k1 = mean(ev$num_m2_eggs < ev$thr_quantile_rule),
                  mean_pred_m2 = mean(ev$mu_new), mean_obs_m2 = mean(ev$num_m2_eggs),
                  obs_over_pred = mean(ev$num_m2_eggs) / mean(ev$mu_new))
  cat("\n== 2025 EGG FREEZING: M2 vs thresholds (eligible and offered) ==\n"); print(as.data.frame(val25), digits = 3)
  cat(sprintf("  Egg freezers produced %.0f%% %s M2 eggs than the model predicts for them (obs/pred = %.2f). INFORMATION ONLY: no adjustment applied.\n",
              100 * abs(val25$obs_over_pred - 1), if (val25$obs_over_pred >= 1) "more" else "fewer", val25$obs_over_pred))
  cat("  A claim rate below 10% here has two sources: the threshold rule (quantile pays ~7-8% by design) and the egg-freezer shift above.\n  Both favour Spring. The training population (IVF/ICSI) has no egg-freezing cycles.\n")
  out(val25, "07_validation_2025.csv")
  pay <- ev |> filter(num_m2_eggs < thr_new) |>
    dplyr::select(any_of(c("patient_id", "age", "amh", "afc")), mu_new, thr_new, num_m2_eggs) |> arrange(mu_new)
  out(pay, "07_payout_review_2025.csv")
} else message("2025 validation file not found / openxlsx missing - section 9 skipped")

elig <- imap_dfr(sets, ~ elig_tab(.x, .y))
cat("\n== ELIGIBILITY / P&L INPUTS ==\n"); print(as.data.frame(elig |> mutate(across(where(is.numeric), ~ round(.x, 2)))))
out(elig, "08_eligibility_and_pnl_inputs.csv")

# ---- 10. WORKBOOK UPDATE SHEET -----------------------------------------------------
wb_upd <- bind_rows(
  tibble(sheet = "Model Coefficients", cell = paste0("C", 22:27), what = c("(Intercept)", "age_model", "log(amh)", "afc", "I(afc^2)", "age_model:afc"),
         old = COEF_OLD, new = cf),
  tibble(sheet = "Model Coefficients", cell = paste0("C", 31:36), what = c("(Intercept) 2-cycle copy", "age_model", "log(amh)", "afc", "I(afc^2)", "age_model:afc"),
         old = COEF_OLD, new = cf),
  tibble(sheet = "Model Coefficients", cell = "B47", what = "theta (stored as text)", old = THETA_OLD, new = fit$theta),
  tibble(sheet = "Pool Stats", cell = "B30", what = "mu calibration scalar egg_mu_k (v2: 1 = no scalar)", old = K_OLD, new = fit$k),
  tibble(sheet = "Full Calculator / Premium Summary", cell = "threshold formulas",
         what = if (THR_RULE == "quantile") "v2: threshold formula keeps its shape (NB inverse CDF at 10%) but the mean must have NO k. Expected-eggs display = model mean. Lara will patch; do not edit by hand."
                else "v2 FORMULA CHANGE (Lara will patch): integer-aware rule. q = NB inverse CDF at 10%; T = IF(ABS(P(Y<q)-0.10) <= ABS(P(Y<q+1)-0.10), q, q+1). Mean with no k.",
         old = NA_real_, new = NA_real_),
  tibble(sheet = "Pool Stats", cell = "B34", what = "theta", old = THETA_OLD, new = fit$theta),
  tibble(sheet = "Pool Stats", cell = "B35", what = "observed training fail rate (M2 < M2 threshold)", old = 0.100044, new = mean(d$fail1)),
  tibble(sheet = "Full Calculator", cell = c("L6", "L22"), what = "replace hardcoded 1.09538 in the mean formula", old = K_OLD, new = fit$k),
  tibble(sheet = "Premium Summary", cell = c("I47", "I62"), what = "replace hardcoded 1.09538 in the mean formula", old = K_OLD, new = fit$k),
  tibble(sheet = "Premium Summary (2)", cell = c("I47", "I62"), what = "replace hardcoded 1.09538 in the mean formula", old = K_OLD, new = fit$k),
  tibble(sheet = "Full Calculator", cell = c("L7", "L23", "K18", "K33"), what = "replace hardcoded theta 9.834367 inside the threshold/status formulas (EggFix v2)", old = THETA_OLD, new = fit$theta),
  tibble(sheet = "Premium Summary", cell = c("I48", "I63", "H57", "H72"), what = "replace hardcoded theta 9.834367 inside the threshold/status formulas (EggFix v2)", old = THETA_OLD, new = fit$theta),
  tibble(sheet = "Premium Summary (2)", cell = c("I48", "I63", "H57", "H72"), what = "replace hardcoded theta 9.834367 inside the threshold/status formulas (EggFix v2)", old = THETA_OLD, new = fit$theta),
  tibble(sheet = "EggLookup2", cell = "A3:K1042", what = "paste 06_EggLookup2_M2.csv (11 columns, 1,040 rows); title cell A1 should say 'M2 (mature eggs)'", old = NA_real_, new = NA_real_)
)
out(wb_upd, "09_workbook_update_sheet.csv")
cat("\nDone. Results in ", RESULTS_DIR, " | models in ", MODEL_DIR, "\n", sep = "")
cat("Return to Lara: the whole ", RESULTS_DIR, " folder + the console log.\n", sep = "")
