# =============================================================================
# Fix_scalar_k.R
#
# PURPOSE
#   The M2 refit needs a calibration scalar k = 1.198 to hit 10% fail in training.
#   A fitted NegBin mean is already unbiased, so k far from 1 means the model's SHAPE
#   (spread) is wrong, or the data are contaminated, and k is patching it.
#   This script (1) finds which of those it is, (2) fits a model whose spread can change
#   with the mean (NB-P: var = mu + alpha * mu^p; p = 2 is today's NB2, p = 1 is NB1),
#   (3) shows whether k then falls to ~1, and (4) re-runs the 2025 check WITH k applied.
#
# READ-ONLY: writes CSVs to RESULTS_DIR, changes no model files.
# NEEDS: dplyr, tidyr, purrr, stringr, readr, tibble, MASS (+ openxlsx for the 2025 .xlsx)
# RUN FROM THE PROJECT ROOT.
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(stringr); library(readr); library(tibble)
})
set.seed(123)

# ---- 0. CONFIG ---------------------------------------------------------------
TRAIN_PATH    <- "data/clean_data/cld_filtered.rds"
VAL_2025_PATH <- "data/spring_2025/2025 outcomes for risk premium validation.xlsx"
RESULTS_DIR   <- "outputs/diagnostics/egg_scalar_k"
EGG_REGEX     <- "Oocyte (Cryopreservation|Freezing)|Egg Freez"
AGE_FLOOR <- 32; AGE_MAX <- 43; AMH_CAP <- 12; AMH_FLOOR <- 0.01; AFC_CAP <- 40
POOR_AFC <- 6; POOR_AMH <- 2.0
OUTLIER_Q <- 0.99
P_GUAR <- 0.10; TARGET_FAIL <- 0.10
MIN_TOTAL_FOR_ZERO_FLAG <- 5     # an M2 = 0 with at least this many total eggs is treated as suspect
K_OK <- c(0.97, 1.03)            # acceptance range for the final k

dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)
out <- function(x, f) readr::write_csv(x, file.path(RESULTS_DIR, f))

# ---- 1. DATA -------------------------------------------------------------------
make_nd <- function(age, amh, afc) {
  a <- pmin(pmax(amh, AMH_FLOOR), AMH_CAP)
  tibble(age_model = pmax(age, AGE_FLOOR), log_amh = log(a), afc_m = pmin(afc, AFC_CAP))
}
raw <- if (exists("TRAIN_DF")) TRAIN_DF else readr::read_rds(TRAIN_PATH)
stopifnot(all(c("age", "amh", "afc", "num_m2_eggs") %in% names(raw)))
tcol <- intersect(c("treatment", "treatment_type", "procedure", "tx_type"), names(raw))[1]
raw$treatment <- if (is.na(tcol)) NA_character_ else as.character(raw[[tcol]])
if (!"num_eggs_collected" %in% names(raw)) raw$num_eggs_collected <- NA_real_
if (!"pat_id" %in% names(raw)) raw$pat_id <- seq_len(nrow(raw))
raw <- raw |> mutate(across(any_of(c("age", "amh", "afc", "num_m2_eggs", "num_eggs_collected")), as.numeric))

d0 <- raw |>
  filter(!is.na(age), !is.na(amh), !is.na(afc), !is.na(num_m2_eggs),
         age <= AGE_MAX, amh <= AMH_CAP, afc <= AFC_CAP, !(afc <= POOR_AFC & amh <= POOR_AMH))
d0 <- bind_cols(d0, make_nd(d0$age, d0$amh, d0$afc))
cat(sprintf("Base training rows (before outlier cap): %d\n", nrow(d0)))

FORM <- num_m2_eggs ~ age_model + log_amh + afc_m + I(afc_m^2) + age_model:afc_m
trim <- function(d) filter(d, num_m2_eggs <= round(quantile(num_m2_eggs, OUTLIER_Q)))
band_of <- function(d) list(age = cut(d$age, c(-Inf, 34, 37, 40, 43, Inf)),
                            amh = cut(d$amh, unique(quantile(d$amh, 0:4 / 4)), include.lowest = TRUE),
                            afc = cut(d$afc, unique(quantile(d$afc, 0:4 / 4)), include.lowest = TRUE),
                            mu_decile = cut(d$mu0, unique(quantile(d$mu0, 0:10 / 10)), include.lowest = TRUE, labels = FALSE))
band_rates <- function(d, fail) {
  imap_dfr(band_of(d), ~ tibble(cut = .y, level = as.character(.x), fail = fail) |>
             group_by(cut, level) |> summarise(n = n(), rate = mean(fail), .groups = "drop")) |> filter(n >= 30)
}

# ---- 2. NB2 (TODAY'S SHAPE) AND ITS k -------------------------------------------
calib_k <- function(y, mu, qfun) {
  ks <- seq(0.60, 1.60, by = 0.0005)
  r <- vapply(ks, function(k) mean(y < qfun(k * mu)), numeric(1))
  best <- abs(r - TARGET_FAIL) == min(abs(r - TARGET_FAIL)); median(ks[best])
}
fit_nb2 <- function(d) {
  m <- suppressWarnings(MASS::glm.nb(FORM, data = d)); mu <- fitted(m); th <- m$theta
  q <- function(mm) qnbinom(P_GUAR, size = th, mu = mm)
  list(model = m, mu = mu, theta = th, q = q, k = calib_k(d$num_m2_eggs, mu, q),
       fail_k1 = mean(d$num_m2_eggs < q(mu)), ll = as.numeric(logLik(m)), npar = length(coef(m)) + 1)
}

# ---- 3. WHAT IS DRIVING k?  (sensitivity of k to data choices) -------------------
variants <- list(
  `as refit (all cycles, 99th pct trim)` = trim(d0),
  `no outlier trim`                       = d0
)
if (any(!is.na(d0$treatment))) {
  variants[["ICSI only"]] <- trim(filter(d0, str_detect(treatment, regex("ICSI", ignore_case = TRUE))))
  variants[["exclude IVF (conventional)"]] <- trim(filter(d0, !str_detect(treatment, regex("^IVF$|conventional", ignore_case = TRUE)) | is.na(treatment)))
}
if (any(!is.na(d0$num_eggs_collected))) {
  variants[["drop suspect zeros (M2=0, total>=5)"]] <- trim(filter(d0, !(num_m2_eggs == 0 & num_eggs_collected >= MIN_TOTAL_FOR_ZERO_FLAG)))
  if (length(variants) >= 3)
    variants[["ICSI only + drop suspect zeros"]] <- trim(filter(d0, str_detect(treatment, regex("ICSI", ignore_case = TRUE)),
                                                              !(num_m2_eggs == 0 & num_eggs_collected >= MIN_TOTAL_FOR_ZERO_FLAG)))
}
variants[["first cycle per patient only"]] <- trim(d0 |> group_by(pat_id) |> slice_head(n = 1) |> ungroup())
sens <- imap_dfr(variants, function(d, nm) {
  f <- fit_nb2(d)
  tibble(variant = nm, n = nrow(d), theta = f$theta, k_needed = f$k, fail_rate_at_k1 = f$fail_k1,
         mean_obs = mean(d$num_m2_eggs), mean_fitted = mean(f$mu))
})
cat("\n== A. HOW MUCH k DEPENDS ON DATA CHOICES (NB2 shape) ==\n"); print(as.data.frame(sens), digits = 4)
cat("   If k drops toward 1 and theta rises when IVF / suspect zeros are removed, the scalar was patching bad data.\n")
out(sens, "A_k_sensitivity_to_data.csv")

# ---- 4. DOES THE SPREAD GROW LIKE NB2 SAYS?  (variance function check) -----------
# Sections B-E use the CLEANEST data variant available (spurious zeros / IVF removed), because spread
# estimated on contaminated data is itself contaminated. Falls back to the plain refit data.
clean_name <- intersect(c("ICSI only + drop suspect zeros", "drop suspect zeros (M2=0, total>=5)", "ICSI only", "as refit (all cycles, 99th pct trim)"),
                        names(variants))[1]
dB <- variants[[clean_name]]; f2 <- fit_nb2(dB); dB$mu0 <- f2$mu
cat(sprintf("\n(Sections B-E use: '%s', n = %d, NB2 theta = %.2f, k = %.3f)\n", clean_name, nrow(dB), f2$theta, f2$k))
vf <- dB |> mutate(decile = cut(mu0, unique(quantile(mu0, 0:10 / 10)), include.lowest = TRUE, labels = FALSE)) |>
  group_by(decile) |> summarise(n = n(), mean_mu = mean(mu0), mean_obs = mean(num_m2_eggs), var_obs = var(num_m2_eggs),
                                var_nb2 = mean(mu0 + mu0^2 / f2$theta), .groups = "drop") |>
  mutate(var_ratio_obs_over_nb2 = var_obs / var_nb2, excess_var = pmax(var_obs - mean_obs, 1e-6))
p_slope <- unname(coef(lm(log(excess_var) ~ log(mean_obs), data = vf))[2])
cat("\n== B. VARIANCE vs MEAN BY PREDICTED DECILE ==\n"); print(as.data.frame(vf), digits = 3)
cat(sprintf("   Implied variance power p = %.2f   (2 = NB2 as today; 1 = NB1; between = spread grows slower than NB2 assumes)\n", p_slope))
cat("   var_ratio < 1 at high means and > 1 at low means is the signature that one theta cannot fit everyone.\n")
out(vf, "B_variance_by_decile.csv")

# ---- 5. NB-P: SPREAD THAT CAN CHANGE WITH THE MEAN ------------------------------
#   var = mu + alpha * mu^p   <=>   NegBin size_i = mu_i^(2-p) / alpha
#   p = 2 reproduces NB2 exactly. Workbook-friendly: theta_i = mu^(2-p)/alpha is one cell.
nbp_size <- function(mu, la, p) pmax(mu^(2 - p) / exp(la), 1e-3)
fit_nbp <- function(d, start_nb2) {
  X <- model.matrix(FORM, d); y <- d$num_m2_eggs; kx <- ncol(X)
  # optimise on a standardised design (afc^2 and age:afc are ~1000x larger than the other columns),
  # then convert the coefficients back to the original scale the workbook uses
  mcol <- colMeans(X[, -1, drop = FALSE]); scol <- apply(X[, -1, drop = FALSE], 2, sd)
  Xs <- cbind(1, sweep(sweep(X[, -1, drop = FALSE], 2, mcol), 2, scol, "/"))
  b0 <- unname(coef(start_nb2$model)); names(b0) <- colnames(X)
  c0 <- c(b0[1] + sum(b0[-1] * mcol), b0[-1] * scol)
  p_of <- function(z) 0.5 + 2.5 * plogis(z)                     # keeps p in (0.5, 3)
  nll <- function(par) {
    mu <- exp(pmin(drop(Xs %*% par[1:kx]), 8))
    s  <- nbp_size(mu, par[kx + 1], p_of(par[kx + 2]))
    v  <- -sum(dnbinom(y, size = s, mu = mu, log = TRUE)); if (is.finite(v)) v else 1e10
  }
  par0 <- c(c0, log(1 / start_nb2$theta), qlogis((1.8 - 0.5) / 2.5))    # start slightly away from p = 2
  o <- optim(par0, nll, method = "BFGS", control = list(maxit = 2000, reltol = 1e-12))
  cs <- o$par[1:kx]; bj <- cs[-1] / scol; beta <- c(cs[1] - sum(bj * mcol), bj); names(beta) <- colnames(X)
  mu <- exp(drop(X %*% beta)); la <- o$par[kx + 1]; p <- p_of(o$par[kx + 2])
  q <- function(mm) qnbinom(P_GUAR, size = nbp_size(mm, la, p), mu = mm)
  list(beta = beta, la = la, p = p, alpha = exp(la), mu = mu, q = q, conv = o$convergence,
       ll = -o$value, npar = kx + 2, k = calib_k(y, mu, q), fail_k1 = mean(y < q(mu)))
}
fp <- fit_nbp(dB, f2)
cat(sprintf("\n== C. NB-P FIT ==\n  converged: %s   p = %.2f   alpha = %.4f   (NB2 has p = 2)\n", fp$conv == 0, fp$p, fp$alpha))

cmp <- tibble(
  model = c("NB2 (today)", "NB-P (spread varies with mean)"),
  logLik = c(f2$ll, fp$ll), AIC = c(-2 * f2$ll + 2 * f2$npar, -2 * fp$ll + 2 * fp$npar),
  k_needed_for_10pct = c(f2$k, fp$k), fail_rate_at_k1 = c(f2$fail_k1, fp$fail_k1))
bands <- function(d, mu, qfun, k) band_rates(mutate(d, mu0 = f2$mu), d$num_m2_eggs < qfun(k * mu))
b2_k1  <- bands(dB, f2$mu, f2$q, 1);  bp_k1 <- bands(dB, fp$mu, fp$q, 1)
b2_kc  <- bands(dB, f2$mu, f2$q, f2$k); bp_kc <- bands(dB, fp$mu, fp$q, fp$k)
cmp$worst_band_deviation_at_k1 <- c(max(abs(b2_k1$rate - .1)), max(abs(bp_k1$rate - .1)))
cmp$worst_band_deviation_at_calibrated_k <- c(max(abs(b2_kc$rate - .1)), max(abs(bp_kc$rate - .1)))
cat("\n== D. NB2 vs NB-P ==\n"); print(as.data.frame(cmp), digits = 4)
dec <- bind_rows(mutate(filter(b2_k1, cut == "mu_decile"), model = "NB2, k = 1"), mutate(filter(bp_k1, cut == "mu_decile"), model = "NB-P, k = 1")) |>
  select(model, decile = level, n, fail_rate = rate) |> pivot_wider(names_from = model, values_from = fail_rate) |>
  arrange(as.integer(decile))
cat("\n  Training fail rate by predicted-mean decile at k = 1 (want ~10% in every decile):\n"); print(as.data.frame(dec), digits = 3)
# ---- 5b. HOW MUCH OF k IS JUST INTEGER THRESHOLDS? ------------------------------------
# The guarantee pays when eggs < T and T is a whole number. T = qnbinom(0.10) is the smallest integer whose
# CDF reaches 10%, so P(eggs < T) is BELOW 10% on average (about 7.6%) even if the model is perfect.
# Scaling the mean by k to push that average up to 10% therefore needs k ~ 1.07-1.09 with NO model error at all.
#   k_if_model_perfect : the k that discreteness alone requires (computed assuming the fitted model is the truth)
#   misfit_factor      : k_needed / k_if_model_perfect  -> what is left over for data / spread problems
# The integer-aware rule picks, for each patient, the whole-number T (q or q+1) whose P(eggs < T) is closest to 10%.
# It needs NO scalar, so the displayed expected eggs stay unbiased.
thr_nearest <- function(mu, sz) {
  q <- qnbinom(P_GUAR, size = sz, mu = mu); a <- pnbinom(q - 1, size = sz, mu = mu); b <- pnbinom(q, size = sz, mu = mu)
  ifelse(abs(a - P_GUAR) <= abs(b - P_GUAR), q, q + 1)
}
k_perfect <- function(mu, size_fun) {
  ks <- seq(0.95, 1.40, by = 0.002)
  r <- vapply(ks, function(k) mean(pnbinom(qnbinom(P_GUAR, size = size_fun(k * mu), mu = k * mu) - 1, size = size_fun(mu), mu = mu)), numeric(1))
  ks[which.min(abs(r - TARGET_FAIL))]
}
sz2 <- function(m) rep(f2$theta, length(m)); szp <- function(m) nbp_size(m, fp$la, fp$p)
y_tr <- dB$num_m2_eggs
fail_n2 <- y_tr < thr_nearest(f2$mu, sz2(f2$mu)); fail_np <- y_tr < thr_nearest(fp$mu, szp(fp$mu))
kp2 <- k_perfect(f2$mu, sz2); kpp <- k_perfect(fp$mu, szp)
disc <- tibble(
  model = c("NB2 (today)", "NB-P"),
  k_needed_empirical = c(f2$k, fp$k), k_if_model_perfect_discreteness_only = c(kp2, kpp),
  misfit_factor = c(f2$k / kp2, fp$k / kpp),
  fail_rate_integer_aware_rule_k1 = c(mean(fail_n2), mean(fail_np)),
  worst_band_dev_integer_aware_rule = c(max(abs(band_rates(mutate(dB, mu0 = f2$mu), fail_n2)$rate - .1)),
                                        max(abs(band_rates(mutate(dB, mu0 = f2$mu), fail_np)$rate - .1))))
cat("\n== D2. HOW MUCH OF k IS JUST WHOLE-NUMBER THRESHOLDS? ==\n"); print(as.data.frame(disc), digits = 4)
cat("   misfit_factor ~ 1.00 means the scalar is only compensating for integer thresholds; well above 1 means real data / spread problems.\n")
out(disc, "D2_discreteness_vs_misfit.csv")
out(cmp, "D_model_comparison.csv"); out(dec, "D_fail_rate_by_decile_k1.csv")
out(bind_rows(mutate(b2_k1, model = "NB2", k = 1), mutate(bp_k1, model = "NB-P", k = 1),
              mutate(b2_kc, model = "NB2", k = f2$k), mutate(bp_kc, model = "NB-P", k = fp$k)), "D_band_rates_all.csv")

# ---- 6. THE 2025 CHECK, WITH k APPLIED (the earlier run omitted it) -------------------
v25 <- if (exists("VAL_2025_DF")) VAL_2025_DF else if (file.exists(VAL_2025_PATH) && requireNamespace("openxlsx", quietly = TRUE)) openxlsx::read.xlsx(VAL_2025_PATH) else NULL
if (!is.null(v25)) {
  v25 <- as_tibble(v25) |> mutate(across(any_of(c("age", "amh", "afc", "num_m2_eggs")), as.numeric))
  if ("treatment" %in% names(v25)) v25 <- filter(v25, str_detect(treatment, regex(EGG_REGEX, ignore_case = TRUE)))
  v25 <- filter(v25, !is.na(age), !is.na(amh), !is.na(afc), !is.na(num_m2_eggs),
                !(afc <= POOR_AFC & amh <= POOR_AMH), age <= AGE_MAX, amh <= AMH_CAP, afc <= AFC_CAP)
  nd <- make_nd(v25$age, v25$amh, v25$afc); Xv <- model.matrix(~ age_model + log_amh + afc_m + I(afc_m^2) + age_model:afc_m, nd)
  mu2 <- unname(exp(drop(Xv %*% coef(f2$model)))); mup <- exp(drop(Xv %*% fp$beta))
  y <- v25$num_m2_eggs
  dec25 <- function(mu) cut(mu, unique(quantile(mu, 0:4 / 4)), include.lowest = TRUE, labels = FALSE)
  res <- list(
    `NB2, k = 1 (what the earlier 2025 run did)` = list(mu = mu2, thr = function(m) f2$q(m), k = 1),
    `NB2, k applied (what the workbook does)`     = list(mu = mu2, thr = function(m) f2$q(f2$k * m), k = f2$k),
    `NB2, integer-aware rule, k = 1`              = list(mu = mu2, thr = function(m) thr_nearest(m, sz2(m)), k = 1),
    `NB-P, k = 1`                                 = list(mu = mup, thr = function(m) fp$q(m), k = 1),
    `NB-P, integer-aware rule, k = 1`             = list(mu = mup, thr = function(m) thr_nearest(m, szp(m)), k = 1))
  v_tab <- imap_dfr(res, function(r, nm) {
    fail <- y < r$thr(r$mu); q4 <- dec25(r$mu)
    tibble(version = nm, k = r$k, n = length(y), claim_rate = mean(fail),
           q1_lowest_reserve = mean(fail[q4 == 1]), q2 = mean(fail[q4 == 2]), q3 = mean(fail[q4 == 3]), q4_highest_reserve = mean(fail[q4 == 4]),
           mean_expected_shown = mean(r$k * r$mu), mean_observed_m2 = mean(y))
  })
  cat("\n== E. 2025 EGG FREEZERS: M2 CLAIM RATE (design = 10%) ==\n"); print(as.data.frame(v_tab), digits = 3)
  cat("   mean_expected_shown vs mean_observed_m2: if k is applied to the number the calculator DISPLAYS, it overstates expected eggs.\n")
  out(v_tab, "E_validation_2025_with_k.csv")
} else message("2025 file not found / openxlsx missing - section E skipped")

# ---- 7. VERDICT ----------------------------------------------------------------
cat("\n== VERDICT ==\n")
cat(sprintf(" k needed: NB2 %.3f, NB-P %.3f.  Of that, whole-number thresholds alone explain %.3f (NB2), leaving a misfit factor of %.3f (NB2) / %.3f (NB-P).\n",
            f2$k, fp$k, kp2, f2$k / kp2, fp$k / kpp))
cat(" 1) Replace the scalar by the integer-aware threshold rule (section 5b) and show UNCALIBRATED expected eggs. That removes the", sprintf("%.0f%%", 100 * (kp2 - 1)), "inflation that is not a model problem.\n")
if (f2$k / kp2 <= K_OK[2]) cat(" 2) The remaining misfit factor is within tolerance: no further scalar needed.\n") else
  cat(" 2) A misfit factor above", K_OK[2], "remains: check section A (which data choice shrinks it) and use NB-P only if section D shows it improves the deciles.\n")
cat(" Return RESULTS_DIR to Lara. Do not change the workbook until she has reviewed.\n")
