## =============================================================================
##  TVP-SVAR WITH STOCHASTIC VOLATILITY
##  Velocity of Money in Bolivia: Supply and Demand Shocks (1990-2026)
##  Memo 2, Econ 505 (Williams College) - Professor: Ken Kuttner
##  Update: Cesar Ramos
##
##  Model:          Primiceri (2005), with the Del Negro and Primiceri (2015) correction,
##                  estimated with the R package 'bvarsv' (Krueger 2015).
##  Identification: period by period (Benati and Mumtaz 2007), with sign restrictions
##                  (Rubio-Ramirez, Waggoner and Zha 2010) and a zero impact restriction
##                  (Arias, Rubio-Ramirez and Waggoner 2018).
##
##  Outputs (folder 'results/'):
##    F01_stylized_facts.pdf               F02_var_series.pdf
##    F03_3d_irf.pdf                       F04_irf_over_time.pdf
##    F05_irf_three_dates.pdf              F06_time_varying_impact_matrix.pdf
##    F07_variance_decomposition.pdf       F08_historical_decomposition.pdf
##    F09_volatility.pdf                   F10_mcmc_diagnostics.pdf
##    F11_robustness.pdf
##    tvp_svar_sv_results.xlsx   (series, IRFs, 3D matrices, tables)
##    matlab_3d_plots.m          (reads the Excel file and draws the 3D surfaces)
##    sessionInfo.txt, results_base.rds
##
##  Packages (install beforr to run): (I used R, Rstudio and Positron IDE)
##    install.packages(c("bvarsv", "readxl", "writexl", "seasonal", "tseries", "coda"))
## =============================================================================


## -----------------------------------------------------------------------------
## 0. SETTINGS
## -----------------------------------------------------------------------------
library(bvarsv)
set.seed(2026)                                   # this makes reproducible
OUT <- "results"
dir.create(OUT, showWarnings = FALSE)

## Baseline model. Running time depends only on the draws:
## Suggest: for the final version use nrep = 30000, nburn = 10000, n_draws = 1000.
cfg <- list(
  file      = "datos_trimestrales_empalmado.xlsx",   # quarterly data (levels)
  sheet     = "trimestral",
  p         = 2,            # VAR lags (Primiceri 2005)
  tau       = 40,           # training sample used to calibrate the priors (quarters)
  k_Q       = 0.01,         # prior: speed of change of the VAR coefficients
  k_S       = 0.1,          # prior: speed of change of the contemporaneous relations
  k_W       = 0.01,         # prior: speed of change of the volatilities
  nrep      = 5000, # 10000,        # MCMC draws kept after the burn-in
  nburn     = 2000, # 3000,         # burn-in draws (discarded)
  thin      = 10,           # keep one of every 10 draws
  n_draws   = 300, # 500,          # posterior draws used in the identification
  scheme    = "sign_zero",  # identification: sign restrictions + zero restriction
  h_signs   = 1,            # sign restrictions imposed at h = 0 and h = 1
  max_tries = 500,          # rotations tried for each draw and quarter
  H         = 12,           # impulse response horizon (quarters)
  h_fevd    = 8,            # horizon of the variance decomposition (quarters)
  pi_col    = "pi_def",     # inflation: GDP deflator (MV = PY holds exactly)
  v_col     = "dv",         # velocity of M2 (quarterly-average M2)
  end_date  = 2026.25,      # last quarter used (2026Q2)
  dates     = c(2005.00, 2015.00, 2025.25)   # dates compared: 2005Q1, 2015Q1, 2025Q2
)

## Robustness checks: each line changes one setting of the baseline model
robustness <- list(
  "k_W = 0.05 (more flexible volatility)"   = list(k_W = 0.05),
  "k_Q = 0.02 (more flexible coefficients)" = list(k_Q = 0.02),
  "Signs on impact only"                    = list(h_signs = 0),
  "Sign restrictions only (no zero)"        = list(scheme = "sign_only"),
  "Sample ends in 2025Q4"                   = list(end_date = 2025.75),
  "End-of-quarter M2"                       = list(v_col = "dv_eop"),
  "CPI inflation"                           = list(pi_col = "pi_cpi"),
  "One lag (p = 1)"                         = list(p = 1))
rob_draws <- list(nrep = 5000, nburn = 2000, n_draws = 200)   # draws used in each robustness run

## Sign restrictions (rows: dy, pi, dv; 1 = positive, -1 = negative, NA = unrestricted).
## AD/AS logic: demand shocks move output and inflation in the same direction,
## supply shocks in opposite directions. Velocity is left unrestricted: it is the result.
SIGNS <- cbind(supply = c(1, -1, NA), demand = c(1, 1, NA))

## Labels, colors and periods used in the figures
VARS      <- c("dy", "pi", "dv")
VNAMES    <- c("Real GDP growth", "Inflation", "Velocity growth")
SHOCKS    <- c("Supply", "Demand", "Money demand")
TAGS      <- c("Supply", "Demand", "MoneyDemand")                 # short names for Excel sheets
RESP      <- c("Real GDP (level, %)", "Inflation (p.p.)", "Velocity (level, %)", "M2 (level, %)")
RTAGS     <- c("GDP", "Infl", "V", "M2")
COLS      <- c("#0072B2", "#D55E00", "#009E73")                   # supply, demand, money demand
DATE_COLS <- c("#4D4D4D", "#0072B2", "#D55E00")                   # 2005, 2015, 2025
PERIODS   <- data.frame(name = c("1991-2005", "2006-2014", "2015-2022", "2023-2026"),
                        from = c(1991, 2006, 2015, 2023),
                        to   = c(2005.75, 2014.75, 2022.75, 2026.75))
qlabel <- function(d) sprintf("%dQ%d", floor(d + 1e-6), round((d - floor(d + 1e-6)) * 4) + 1)


## -----------------------------------------------------------------------------
## 1. DATA
## -----------------------------------------------------------------------------
## 1.1 Read the quarterly data in levels and check that no quarter is missing
read_data <- function(cfg) {
  x <- as.data.frame(readxl::read_excel(cfg$file, sheet = cfg$sheet))
  x <- x[order(x$anio, x$trimestre), c("anio", "trimestre", "pib_real", "pib_nominal", "m2_prom", "m2", "cpi")]
  x <- x[stats::complete.cases(x), ]
  x$date <- x$anio + (x$trimestre - 1) / 4
  stopifnot(all(abs(diff(x$date) - 0.25) < 1e-6))
  x
}

## 1.2 Seasonal adjustment with X-13ARIMA-SEATS, then quarterly growth rates (100 x log difference)
seas_adj <- function(x, start) as.numeric(seasonal::final(seasonal::seas(stats::ts(x, start = start, frequency = 4))))

transform_data <- function(lv) {
  start <- c(lv$anio[1], lv$trimestre[1])
  R  <- seas_adj(lv$pib_real, start)       # real GDP
  N  <- seas_adj(lv$pib_nominal, start)    # nominal GDP
  M  <- seas_adj(lv$m2_prom, start)        # M2, quarterly average
  Me <- seas_adj(lv$m2, start)             # M2, end of quarter
  C  <- seas_adj(lv$cpi, start)            # CPI
  g  <- function(z) 100 * diff(log(z))
  data.frame(date   = lv$date[-1],
             dy     = g(R),                # real GDP growth
             pi_def = g(N / R),            # GDP deflator inflation
             pi_cpi = g(C),                # CPI inflation
             dv     = g(N / M),            # velocity growth (average M2)
             dv_eop = g(N / Me),           # velocity growth (end-of-quarter M2)
             dm     = g(M))                # M2 growth
}

## 1.3 Data matrix used by the VAR: (dy, pi, dv) up to the chosen end date
build_Y <- function(tr, cfg) {
  keep <- tr$date <= cfg$end_date + 1e-6
  Y <- as.matrix(tr[keep, c("dy", cfg$pi_col, cfg$v_col)])
  colnames(Y) <- VARS
  list(Y = Y, dates = tr$date[keep])
}

## 1.4 Stylized facts: annual velocity and year-on-year rates (not seasonally adjusted)
stylized_data <- function(lv) {
  roll4 <- function(z) as.numeric(stats::filter(z, rep(1, 4), sides = 1))      # sum of the last 4 quarters
  yoy   <- function(z) c(rep(NA, 4), 100 * (z[-(1:4)] / z[1:(length(z) - 4)] - 1))
  V <- roll4(lv$pib_nominal) / lv$m2_prom                                     # annual nominal GDP / M2
  data.frame(date = lv$date, year = lv$anio, quarter = lv$trimestre,
             real_gdp = lv$pib_real, nominal_gdp = lv$pib_nominal, m2 = lv$m2_prom, cpi = lv$cpi,
             velocity = V, m2_gdp = 100 / V,
             infl_cpi = yoy(lv$cpi), infl_def = yoy(lv$pib_nominal / lv$pib_real),
             gdp_growth = yoy(lv$pib_real), m2_growth = yoy(lv$m2_prom),
             ngdp_growth = yoy(lv$pib_nominal), v_growth = yoy(V))
}

## 1.5 Descriptive statistics by period
period_stats <- function(sf, tr) {
  m <- function(z) mean(z, na.rm = TRUE)
  s <- function(z) stats::sd(z, na.rm = TRUE)
  do.call(rbind, lapply(seq_len(nrow(PERIODS)), function(k) {
    a <- sf$date >= PERIODS$from[k] & sf$date <= PERIODS$to[k]
    b <- tr$date >= PERIODS$from[k] & tr$date <= PERIODS$to[k]
    data.frame(period = PERIODS$name[k],
               velocity_mean = m(sf$velocity[a]), m2_gdp_mean = m(sf$m2_gdp[a]),
               gdp_growth_yoy = m(sf$gdp_growth[a]), cpi_infl_yoy = m(sf$infl_cpi[a]),
               m2_growth_yoy = m(sf$m2_growth[a]), v_growth_yoy = m(sf$v_growth[a]),
               dy_mean = m(tr$dy[b]), dy_sd = s(tr$dy[b]),
               pi_mean = m(tr$pi_def[b]), pi_sd = s(tr$pi_def[b]),
               dv_mean = m(tr$dv[b]), dv_sd = s(tr$dv[b]),
               corr_pi_dv = stats::cor(tr$pi_def[b], tr$dv[b]))
  }))
}

## 1.6 Unit root tests (p-values): Phillips-Perron and ADF (H0: unit root), KPSS (H0: stationary)
unit_root_tests <- function(Y) {
  do.call(rbind, lapply(1:3, function(j) data.frame(
    series = VARS[j],
    PP_pvalue   = stats::PP.test(Y[, j])$p.value,
    ADF_pvalue  = suppressWarnings(tseries::adf.test(Y[, j])$p.value),
    KPSS_pvalue = suppressWarnings(tseries::kpss.test(Y[, j])$p.value))))
}

## 1.7 Lag selection with information criteria (constant-coefficient VAR, p = 1..4)
lag_selection <- function(Y, pmax = 4) {
  n <- nrow(Y)
  do.call(rbind, lapply(1:pmax, function(p) {
    yy <- Y[(pmax + 1):n, , drop = FALSE]
    X  <- cbind(1, do.call(cbind, lapply(1:p, function(l) Y[(pmax + 1 - l):(n - l), , drop = FALSE])))
    E  <- yy - X %*% solve(crossprod(X), crossprod(X, yy))
    Te <- nrow(yy); k <- ncol(X) * ncol(Y)
    ld <- log(det(crossprod(E) / Te))
    data.frame(p = p, AIC = ld + 2 * k / Te, BIC = ld + k * log(Te) / Te, HQ = ld + 2 * k * log(log(Te)) / Te)
  }))
}


## -----------------------------------------------------------------------------
## 2. ESTIMATION (MCMC) AND POSTERIOR DRAWS
## -----------------------------------------------------------------------------
## 2.1 Gibbs sampler of Primiceri (2005) with the Del Negro and Primiceri (2015) correction
estimate_tvp <- function(Y, cfg) {
  bvar.sv.tvp(Y, p = cfg$p, tau = cfg$tau, nf = 1, nrep = cfg$nrep, nburn = cfg$nburn,
              thinfac = cfg$thin, itprint = cfg$nrep, save.parameters = TRUE,
              k_Q = cfg$k_Q, k_S = cfg$k_S, k_W = cfg$k_W)
}

## 2.2 For each draw and quarter: lag matrices A_l,t, intercepts c_t and covariance Omega_t
extract_draws <- function(fit, cfg) {
  S11   <- parameter.draws(fit, type = "vcv", row = 1, col = 1)     # [draws, quarters]
  n_tot <- nrow(S11); nT <- ncol(S11); p <- cfg$p
  idx   <- unique(round(seq(1, n_tot, length.out = min(cfg$n_draws, n_tot))))
  nd    <- length(idx)
  A <- array(NA_real_, c(nd, nT, 3, 3, p))
  S <- array(NA_real_, c(nd, nT, 3, 3))
  C <- array(NA_real_, c(nd, nT, 3))
  for (l in 1:p) for (i in 1:3) for (j in 1:3)
    A[, , i, j, l] <- parameter.draws(fit, type = paste0("lag", l), row = i, col = j)[idx, , drop = FALSE]
  for (i in 1:3) {
    C[, , i] <- parameter.draws(fit, type = "intercept", row = i, col = 1)[idx, , drop = FALSE]
    for (j in i:3) {
      x <- parameter.draws(fit, type = "vcv", row = i, col = j)[idx, , drop = FALSE]
      S[, , i, j] <- x
      S[, , j, i] <- x
    }
  }
  list(A = A, S = S, C = C, nd = nd, nT = nT, n_tot = n_tot)
}


## -----------------------------------------------------------------------------
## 3. IDENTIFICATION, IMPULSE RESPONSES AND DECOMPOSITIONS
## -----------------------------------------------------------------------------
## 3.1 Reduced-form moving-average coefficients Psi_h (responses to reduced-form errors)
ma_coefficients <- function(Al, H) {
  p <- length(Al)
  Psi <- array(0, c(3, 3, H + 1))
  Psi[, , 1] <- diag(3)
  for (h in 1:H) for (l in 1:min(h, p)) Psi[, , h + 1] <- Psi[, , h + 1] + Al[[l]] %*% Psi[, , h + 1 - l]
  Psi
}

## 3.2 Random rotations: 2D rotation of columns 1-2 (keeps the zeros of column 3) or full 3D rotation
rotation_2d <- function() {
  w <- stats::runif(1, 0, 2 * base::pi)
  Q <- diag(3)
  Q[1:2, 1:2] <- matrix(c(cos(w), sin(w), -sin(w), cos(w)), 2, 2)
  Q
}
rotation_haar <- function() {
  z <- qr(matrix(stats::rnorm(9), 3, 3))
  qr.Q(z) %*% diag(sign(diag(qr.R(z))))
}
satisfies <- function(x, pattern) all(is.na(pattern) | sign(x) == pattern)

## 3.3 One accepted impact matrix B0 = P Q for a given draw and quarter (NULL if none is found)
##     Column order of B0: supply, demand, third shock (money demand, or residual if sign_only)
identify_one <- function(P, Psi, cfg) {
  sign_zero <- cfg$scheme == "sign_zero"
  cand <- if (sign_zero) 1:2 else 1:3                       # columns that can be supply or demand
  for (k in seq_len(cfg$max_tries)) {
    B <- P %*% (if (sign_zero) rotation_2d() else rotation_haar())
    for (j in cand) if (B[1, j] < 0) B[, j] <- -B[, j]      # candidates raise dy
    s <- cand[B[2, cand] < 0][1]                            # supply lowers inflation
    d <- cand[B[2, cand] > 0][1]                            # demand raises inflation
    if (is.na(s) || is.na(d)) next
    B0 <- B[, c(s, d, setdiff(1:3, c(s, d)))]
    if (B0[3, 3] > 0) B0[, 3] <- -B0[, 3]                   # third shock: velocity falls
    ok <- TRUE
    for (h in 0:cfg$h_signs) {
      Th <- Psi[, , h + 1] %*% B0
      if (!(satisfies(Th[, 1], SIGNS[, 1]) && satisfies(Th[, 2], SIGNS[, 2]))) { ok <- FALSE; break }
    }
    if (ok) return(B0)
  }
  NULL
}

## 3.4 Identification for every draw and quarter; impulse responses and variance decomposition
identify_all <- function(ext, Y, cfg, extra = TRUE) {
  nd <- ext$nd; nT <- ext$nT; p <- cfg$p; H <- cfg$H
  irf  <- array(NA_real_, c(nd, nT, 3, 3, H + 1))   # [draw, quarter, variable, shock, horizon], normalized shocks
  B0s  <- array(NA_real_, c(nd, nT, 3, 3))          # impact matrix of one-standard-deviation shocks
  fevd <- array(NA_real_, c(nd, nT, 3, 3))          # variance decomposition at horizon h_fevd
  for (dr in 1:nd) {
    if (dr %% 100 == 0) cat("   identification: draw", dr, "of", nd, "\n")
    for (k in 1:nT) {
      Psi <- ma_coefficients(lapply(1:p, function(l) ext$A[dr, k, , , l]), H)
      P   <- tryCatch(t(chol(ext$S[dr, k, , ])), error = function(e) NULL)
      if (is.null(P)) next
      B0 <- identify_one(P, Psi, cfg)
      if (is.null(B0)) next
      B0s[dr, k, , ] <- B0
      # normalization: supply and demand raise dy by 1 p.p.; the third shock lowers dv by 1 p.p.
      Bn <- B0 %*% diag(c(1 / B0[1, 1], 1 / B0[1, 2], 1 / abs(B0[3, 3])))
      for (h in 0:H) irf[dr, k, , , h + 1] <- Psi[, , h + 1] %*% Bn
      # forecast error variance shares (rows: variables, columns: shocks)
      acc <- matrix(0, 3, 3)
      for (h in 0:cfg$h_fevd) acc <- acc + (Psi[, , h + 1] %*% B0)^2
      fevd[dr, k, , ] <- acc / rowSums(acc)
    }
  }
  out <- list(irf = irf, B0 = B0s, fevd = fevd, acceptance = colMeans(!is.na(B0s[, , 1, 1])))
  if (extra) out <- c(out, historical_decomposition(ext, Y, B0s, p))
  out
}

## 3.5 Exact historical decomposition for a VAR with time-varying parameters:
##     e_t = B0_t^-1 u_t;  z_t(j) = sum_l A_l,t z_t-l(j) + B0_t[, j] e_j,t;  y_t = baseline_t + sum_j z_t(j)
historical_decomposition <- function(ext, Y, B0s, p) {
  nd <- ext$nd; nT <- ext$nT; off <- nrow(Y) - nT
  hd       <- array(NA_real_, c(nd, nT, 3, 3))   # contribution of each shock to each variable
  baseline <- array(NA_real_, c(nd, nT, 3))      # intercepts + initial conditions
  e        <- array(NA_real_, c(nd, nT, 3))      # structural shocks
  for (dr in 1:nd) {
    if (any(is.na(B0s[dr, , 1, 1]))) next
    z <- array(0, c(nT, 3, 3))
    for (k in 1:nT) {
      r <- off + k
      u <- Y[r, ] - ext$C[dr, k, ]
      for (l in 1:p) u <- u - as.numeric(ext$A[dr, k, , , l] %*% Y[r - l, ])
      ek <- as.numeric(solve(B0s[dr, k, , ], u))
      e[dr, k, ] <- ek
      for (j in 1:3) {
        zz <- B0s[dr, k, , j] * ek[j]
        for (l in 1:p) if (k - l >= 1) zz <- zz + as.numeric(ext$A[dr, k, , , l] %*% z[k - l, , j])
        z[k, , j] <- zz
      }
    }
    hd[dr, , , ] <- z
    baseline[dr, , ] <- Y[off + 1:nT, ] - apply(z, c(1, 2), sum)
  }
  list(hd = hd, baseline = baseline, e = e)
}

## 3.6 Full pipeline for one specification: data matrix, estimation, draws, identification
run_model <- function(tr, cfg, extra = TRUE) {
  d   <- build_Y(tr, cfg)
  fit <- estimate_tvp(d$Y, cfg)
  ext <- extract_draws(fit, cfg)
  id  <- identify_all(ext, d$Y, cfg, extra)
  list(fit = fit, ext = ext, id = id, Y = d$Y, dates = tail(d$dates, ext$nT))
}

## 3.7 Helpers: cumulative responses (effect on levels), posterior summaries, long tables
cumulate <- function(irf) {
  out <- irf
  for (h in 2:dim(irf)[5]) out[, , , , h] <- out[, , , , h - 1] + irf[, , , , h]
  out
}
summarize_draws <- function(x, margin) {         # posterior median and 68% band (16th-84th percentiles)
  f <- function(p) apply(x, margin, stats::quantile, probs = p, na.rm = TRUE, names = FALSE)
  list(p16 = f(0.16), p50 = f(0.50), p84 = f(0.84))
}
to_long <- function(q, dims) {                   # array -> long table for Excel
  df <- do.call(expand.grid, c(dims, list(stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)))
  df$p16 <- as.vector(q$p16); df$p50 <- as.vector(q$p50); df$p84 <- as.vector(q$p84)
  df
}


## -----------------------------------------------------------------------------
## 4. MCMC DIAGNOSTICS AND POSTERIOR TESTS
## -----------------------------------------------------------------------------
## 4.1 Inefficiency factor: 1 + 2 x sum of autocorrelations, Parzen window at 4% of the chain
inefficiency_factor <- function(x, width = 0.04) {
  x <- x[is.finite(x)]
  if (length(x) < 50 || stats::sd(x) == 0) return(NA_real_)
  L <- max(2, floor(width * length(x)))
  r <- stats::acf(x, lag.max = L, plot = FALSE)$acf[-1]
  u <- (1:L) / L
  w <- ifelse(u <= 0.5, 1 - 6 * u^2 + 6 * u^3, 2 * (1 - u)^3)
  1 + 2 * sum(w * r)
}

## 4.2 Inefficiency factors and Geweke z-scores for every parameter (one quarter per year)
mcmc_diagnostics <- function(fit, p, dates) {
  rows <- list()
  add <- function(block, name, mat) {
    cols <- seq(1, ncol(mat), by = 4)
    mat  <- mat[, cols, drop = FALSE]
    gz <- apply(mat, 2, function(v) tryCatch(as.numeric(coda::geweke.diag(coda::mcmc(v))$z), error = function(e) NA_real_))
    rows[[length(rows) + 1]] <<- data.frame(block = block, parameter = name, date = dates[cols],
                                            IF = apply(mat, 2, inefficiency_factor), geweke_z = gz)
  }
  for (l in 1:p) for (i in 1:3) for (j in 1:3)
    add("Coefficients", sprintf("A%d[%d,%d]", l, i, j), parameter.draws(fit, type = paste0("lag", l), row = i, col = j))
  for (i in 1:3) add("Intercepts", sprintf("c[%d]", i), parameter.draws(fit, type = "intercept", row = i, col = 1))
  for (i in 1:3) for (j in i:3)
    add("Covariances", sprintf("Omega[%d,%d]", i, j), parameter.draws(fit, type = "vcv", row = i, col = j))
  do.call(rbind, rows)
}

## 4.3 Posterior test of time variation: change in the cumulative velocity response between dates
compare_dates <- function(resp, idx, dates) {
  pairs <- list(c(1, 2), c(2, 3), c(1, 3))
  rows <- list()
  for (s in 1:2) for (h in c(4, 8)) for (pr in pairs) {
    a  <- resp[, idx[pr[1]], 3, s, h + 1]
    b  <- resp[, idx[pr[2]], 3, s, h + 1]
    ok    <- is.finite(a) & is.finite(b)
    delta <- b[ok] - a[ok]                         # change computed draw by draw
    rows[[length(rows) + 1]] <- data.frame(
      shock = SHOCKS[s], horizon = h, from = qlabel(dates[idx[pr[1]]]), to = qlabel(dates[idx[pr[2]]]),
      response_from = stats::median(a[ok]), response_to = stats::median(b[ok]),
      diff_p16 = stats::quantile(delta, 0.16, names = FALSE), diff_p50 = stats::median(delta),
      diff_p84 = stats::quantile(delta, 0.84, names = FALSE),
      prob_increase = mean(delta > 0), n_draws = sum(ok))
  }
  do.call(rbind, rows)
}

## 4.4 Cumulative velocity response at h = 4 and 8, for the robustness table
velocity_summary <- function(cumv, dates, name) {   # cumv: [draw, quarter, shock, horizon]
  do.call(rbind, lapply(1:2, function(s) do.call(rbind, lapply(c(4, 8), function(h) {
    q <- summarize_draws(cumv[, , s, h + 1], 2)
    data.frame(spec = name, date = dates, shock = SHOCKS[s], horizon = h, p16 = q$p16, p50 = q$p50, p84 = q$p84)
  }))))
}


## -----------------------------------------------------------------------------
## 5. PLOTTING HELPERS (paper style, vector PDF)
## -----------------------------------------------------------------------------
## 5.1 Open a PDF with Times font and clean margins
open_pdf <- function(name, width, height) {
  grDevices::pdf(file.path(OUT, name), width = width, height = height, family = "Times",
                 pointsize = 10, useDingbats = FALSE)
  par(mar = c(2.6, 3.4, 2, 0.8), oma = c(1.4, 0, 0, 0), mgp = c(2.1, 0.5, 0), tcl = -0.25,
      las = 1, cex.axis = 0.8, cex.lab = 0.85, cex.main = 0.9, font.main = 1, bty = "l")
}
## 5.2 Note under the figure
add_note <- function(text) mtext(text, side = 1, line = 0.3, outer = TRUE, cex = 0.62, adj = 0, font = 3)
## 5.3 Y-axis range with a small margin
ylim_range <- function(...) {
  v <- unlist(list(...)); v <- v[is.finite(v)]
  if (!length(v)) return(c(-1, 1))
  r <- range(v)
  if (diff(r) == 0) r <- r + c(-1, 1)
  r + c(-1, 1) * 0.04 * diff(r)
}
## 5.4 Empty time panel with shaded periods (bolivianization and currency crisis) and grid
time_frame <- function(x, ylim, main, ylab = "", zero = TRUE) {
  plot(NA, xlim = range(x, na.rm = TRUE), ylim = ylim, main = main, xlab = "", ylab = ylab)
  u <- par("usr")
  rect(2006, u[3], 2015, u[4], col = "grey94", border = NA)
  rect(2023, u[3], u[2], u[4], col = "grey88", border = NA)
  abline(h = axTicks(2), col = "grey80", lwd = 0.4, lty = 3)
  if (zero) abline(h = 0, col = "grey35", lwd = 0.7)
  box(bty = "l")
}
## 5.5 Posterior median line with its 68% band
draw_band <- function(x, q, col, lwd = 1.6, alpha = 0.22) {
  ok <- is.finite(q$p50) & is.finite(q$p16) & is.finite(q$p84)
  polygon(c(x[ok], rev(x[ok])), c(q$p16[ok], rev(q$p84[ok])), col = grDevices::adjustcolor(col, alpha), border = NA)
  lines(x[ok], q$p50[ok], col = col, lwd = lwd)
}
## 5.6 3D surface colored by the size of the response (blue negative, red positive)
persp_colored <- function(x, y, z, main, zlab) {
  nr <- nrow(z); nc <- ncol(z)
  zf  <- (z[-1, -1] + z[-1, -nc] + z[-nr, -1] + z[-nr, -nc]) / 4
  lim <- max(abs(zf), na.rm = TRUE) + 1e-9          # symmetric color scale around zero
  pal <- grDevices::colorRampPalette(c("#2166AC", "#F7F7F7", "#B2182B"))(100)
  colf <- pal[cut(zf, breaks = seq(-lim, lim, length.out = 101), include.lowest = TRUE)]
  persp(x, y, z, theta = 35, phi = 25, expand = 0.65, col = colf, border = "grey30", lwd = 0.15,
        ticktype = "detailed", nticks = 5, xlab = "Date", ylab = "Horizon", zlab = zlab,
        main = main, cex.axis = 0.6, cex.lab = 0.75)
}
## 5.7 Stacked bars (positive contributions upward, negative downward) with a line for the total
stacked_bars <- function(years, M, cols, main, total) {
  pos <- colSums(pmax(M, 0), na.rm = TRUE); neg <- colSums(pmin(M, 0), na.rm = TRUE)
  plot(NA, xlim = range(years) + c(-0.6, 0.6), ylim = ylim_range(pos, neg, total), main = main, xlab = "", ylab = "")
  abline(h = axTicks(2), col = "grey80", lwd = 0.4, lty = 3)
  for (k in seq_along(years)) {
    up <- 0; down <- 0
    for (j in seq_len(nrow(M))) {
      v <- M[j, k]
      if (!is.finite(v)) next
      if (v >= 0) { rect(years[k] - 0.38, up, years[k] + 0.38, up + v, col = cols[j], border = NA); up <- up + v }
      else        { rect(years[k] - 0.38, down + v, years[k] + 0.38, down, col = cols[j], border = NA); down <- down + v }
    }
  }
  abline(h = 0, col = "grey25", lwd = 0.7)
  lines(years, total, lwd = 1.4)
  points(years, total, pch = 19, cex = 0.45)
  box(bty = "l")
}
NOTE_BANDS <- "Note: posterior median and 68% band (16th-84th percentiles). Shaded areas: bolivianization (2006-2014) and currency crisis (2023-2026)."


## -----------------------------------------------------------------------------
## 6. RUN: DATA, TESTS AND STYLIZED FACTS
## -----------------------------------------------------------------------------
## 6.1 Data and transformations
cat("\n== 1. Data ==\n")
lv <- read_data(cfg)
tr <- transform_data(lv)
sf <- stylized_data(lv)
d0 <- build_Y(tr, cfg)
cat("VAR sample:", qlabel(min(d0$dates)), "-", qlabel(max(d0$dates)), "|", nrow(d0$Y), "quarters\n")

## 6.2 Descriptive statistics, unit roots and lag selection
tab_periods <- period_stats(sf, tr)
tab_ur      <- unit_root_tests(d0$Y)
tab_lags    <- lag_selection(d0$Y)
cat("\nStatistics by period:\n");              print(tab_periods, digits = 3, row.names = FALSE)
cat("\nUnit root tests (p-values):\n");        print(tab_ur, digits = 3, row.names = FALSE)
cat("\nLag selection (constant VAR):\n");      print(tab_lags, digits = 4, row.names = FALSE)

## 6.3 F01: stylized facts
open_pdf("F01_stylized_facts.pdf", 7.2, 7.6)
par(mfrow = c(3, 2))
x <- sf$date
time_frame(x, ylim_range(sf$velocity), "(a) M2 velocity (annual nominal GDP / M2)", zero = FALSE)
lines(x, sf$velocity, lwd = 1.6)
time_frame(x, ylim_range(sf$m2_gdp), "(b) Monetization: M2 / GDP (%)", zero = FALSE)
lines(x, sf$m2_gdp, lwd = 1.6, col = COLS[1])
time_frame(x, ylim_range(sf$infl_cpi, sf$infl_def), "(c) Inflation, year on year (%)")
lines(x, sf$infl_cpi, lwd = 1.4)
lines(x, sf$infl_def, lwd = 1.2, lty = 2, col = COLS[2])
legend("topright", c("CPI", "GDP deflator"), lty = c(1, 2), col = c("black", COLS[2]), lwd = 1.3, bty = "n", cex = 0.75)
time_frame(x, ylim_range(sf$gdp_growth), "(d) Real GDP growth, year on year (%)")
lines(x, sf$gdp_growth, lwd = 1.4)
time_frame(x, ylim_range(sf$m2_growth, sf$ngdp_growth), "(e) Growth of M2 and nominal GDP, year on year (%)")
lines(x, sf$m2_growth, lwd = 1.4, col = COLS[1])
lines(x, sf$ngdp_growth, lwd = 1.2, lty = 2)
legend("topright", c("M2", "Nominal GDP"), lty = c(1, 2), col = c(COLS[1], "black"), lwd = 1.3, bty = "n", cex = 0.75)
per     <- cut(sf$date, breaks = c(-Inf, PERIODS$to), labels = PERIODS$name)
per_col <- c("#999999", "#0072B2", "#E69F00", "#D55E00")
ok <- is.finite(sf$infl_cpi) & is.finite(sf$v_growth)
plot(sf$infl_cpi[ok], sf$v_growth[ok], pch = 19, cex = 0.55,
     col = grDevices::adjustcolor(per_col[as.integer(per[ok])], 0.85),
     xlab = "CPI inflation, y/y (%)", ylab = "", main = "(f) Inflation and velocity growth, y/y (%)")
abline(h = 0, v = 0, col = "grey75", lwd = 0.5)
abline(stats::lm(sf$v_growth[ok] ~ sf$infl_cpi[ok]), lty = 2, col = "grey30")
legend("bottomright", PERIODS$name, pch = 19, col = per_col, bty = "n", cex = 0.7)
add_note("Note: shaded areas = bolivianization (2006-2014) and currency crisis (2023-2026). Source: INE and BCB; own calculations.")
dev.off()

## 6.4 F02: series used in the VAR
open_pdf("F02_var_series.pdf", 7.2, 5.6)
par(mfrow = c(3, 1))
for (i in 1:3) {
  time_frame(d0$dates, ylim_range(d0$Y[, i]), paste0("(", letters[i], ") ", VNAMES[i], " (% q/q, seasonally adjusted)"))
  lines(d0$dates, d0$Y[, i], lwd = 1.2, col = COLS[i])
}
add_note("Note: log differences x 100; seasonal adjustment with X-13ARIMA-SEATS. Inflation is measured with the GDP deflator.")
dev.off()


## -----------------------------------------------------------------------------
## 7. RUN: BASELINE MODEL
## -----------------------------------------------------------------------------
## 7.1 Estimation and identification
cat("\n== 2. Estimation of the TVP-VAR-SV (Primiceri 2005) ==\n")
t0   <- Sys.time()
base <- run_model(tr, cfg, extra = TRUE)
cat("Running time:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")
fit <- base$fit; ext <- base$ext; id <- base$id; Y <- base$Y; dates <- base$dates
nd <- ext$nd; nT <- ext$nT; H <- cfg$H
cat("Estimated quarters:", qlabel(dates[1]), "-", qlabel(dates[nT]), "| draws stored:", ext$n_tot, "| used:", nd, "\n")
cat(sprintf("Alignment check: A1[1,1] in the last quarter = %.3f (draws) vs %.3f (Beta.postmean)\n",
            mean(ext$A[, nT, 1, 1, 1]), fit$Beta.postmean[1, 2, dim(fit$Beta.postmean)[3]]))
cat("Identification acceptance rate: mean", round(100 * mean(id$acceptance), 1), "% | min",
    round(100 * min(id$acceptance), 1), "%\n")

## 7.2 Responses in levels: real GDP, inflation, velocity and M2 (m = y + p - v)
cum  <- cumulate(id$irf)
resp <- array(NA_real_, c(nd, nT, 4, 3, H + 1))
resp[, , 1, , ] <- cum[, , 1, , ]
resp[, , 2, , ] <- id$irf[, , 2, , ]
resp[, , 3, , ] <- cum[, , 3, , ]
resp[, , 4, , ] <- cum[, , 1, , ] + cum[, , 2, , ] - cum[, , 3, , ]

## 7.3 Posterior summaries
q_resp <- summarize_draws(resp, 2:5)       # [quarter, response, shock, horizon]
q_B0   <- summarize_draws(id$B0, 2:4)      # [quarter, variable, shock]
q_fevd <- summarize_draws(id$fevd, 2:4)    # [quarter, variable, shock]
q_e    <- summarize_draws(id$e, 2:3)       # [quarter, shock]
idx    <- sapply(cfg$dates, function(f) which.min(abs(dates - f)))

## 7.4 Impact matrix B0,t at the three dates
for (k in idx) {
  m <- matrix(sprintf("%6.2f [%5.2f, %5.2f]", q_B0$p50[k, , ], q_B0$p16[k, , ], q_B0$p84[k, , ]), 3, 3,
              dimnames = list(VARS, SHOCKS))
  cat("\nImpact matrix B0,t (one-s.d. shocks) in", qlabel(dates[k]), "- median [16%, 84%]\n")
  print(noquote(m))
}

## 7.5 Posterior test of time variation in the velocity response
tab_comp <- compare_dates(resp, idx, dates)
cat("\nChange in the cumulative velocity response between dates:\n")
print(tab_comp, digits = 3, row.names = FALSE)


## -----------------------------------------------------------------------------
## 8. RESULT FIGURES
## -----------------------------------------------------------------------------
## 8.1 F03: 3D surfaces of the cumulative velocity response (date x horizon)
open_pdf("F03_3d_irf.pdf", 10.5, 3.9)
par(mfrow = c(1, 3), mar = c(1, 0.6, 2, 0.6))
for (s in 1:3) persp_colored(dates, 0:H, q_resp$p50[, 3, s, ],
                             paste0("(", letters[s], ") Velocity after a ", tolower(SHOCKS[s]), " shock"),
                             "Cumulative response (%)")
add_note("Note: posterior median of the cumulative velocity response (level, %). Supply and demand shocks raise GDP growth by 1 p.p. on impact; the money demand shock lowers velocity growth by 1 p.p.")
dev.off()

## 8.2 F04: velocity response over time at horizons 4 and 8
open_pdf("F04_irf_over_time.pdf", 7.2, 5.4)
par(mfrow = c(2, 2))
k <- 0
for (s in 1:2) for (h in c(4, 8)) {
  k <- k + 1
  q <- lapply(q_resp, function(a) a[, 3, s, h + 1])
  time_frame(dates, ylim_range(q$p16, q$p84), sprintf("(%s) Velocity after a %s shock, h = %d", letters[k], tolower(SHOCKS[s]), h))
  draw_band(dates, q, COLS[s])
}
add_note(NOTE_BANDS)
dev.off()

## 8.3 F05: full impulse responses at three dates
open_pdf("F05_irf_three_dates.pdf", 7.2, 8.6)
par(mfrow = c(4, 3), mar = c(2.4, 3, 1.8, 0.6))
for (r in 1:4) for (s in 1:3) {
  qs <- lapply(seq_along(idx), function(j) lapply(q_resp, function(a) a[idx[j], r, s, ]))
  plot(NA, xlim = c(0, H), ylim = ylim_range(unlist(lapply(qs, function(q) c(q$p16, q$p84)))),
       main = paste0(RESP[r], ": ", SHOCKS[s]), xlab = "", ylab = "", cex.main = 0.78)
  abline(h = axTicks(2), col = "grey80", lwd = 0.4, lty = 3)
  abline(h = 0, col = "grey35", lwd = 0.7)
  for (j in seq_along(idx)) draw_band(0:H, qs[[j]], DATE_COLS[j], lwd = 1.4, alpha = 0.12)
  if (r == 1 && s == 1) legend("topright", qlabel(dates[idx]), col = DATE_COLS, lwd = 1.4, bty = "n", cex = 0.7)
}
add_note("Note: horizon in quarters; posterior median and 68% band. M2 follows from the identity m = y + p - v.")
dev.off()

## 8.4 F06: time-varying impact matrix B0,t
open_pdf("F06_time_varying_impact_matrix.pdf", 7.2, 6.4)
par(mfrow = c(3, 3), mar = c(2.4, 3, 1.8, 0.6))
for (i in 1:3) for (s in 1:3) {
  q <- lapply(q_B0, function(a) a[, i, s])
  time_frame(dates, ylim_range(q$p16, q$p84), paste0(SHOCKS[s], " shock -> ", VARS[i]))
  draw_band(dates, q, COLS[s], lwd = 1.3)
}
add_note("Note: impact of a one-standard-deviation shock (not normalized). Rows: variables; columns: shocks.")
dev.off()

## 8.5 F07: variance decomposition of velocity
open_pdf("F07_variance_decomposition.pdf", 7.2, 2.9)
par(mfrow = c(1, 3))
for (s in 1:3) {
  q <- lapply(q_fevd, function(a) 100 * a[, 3, s])
  time_frame(dates, c(0, 100), paste0("(", letters[s], ") ", SHOCKS[s], " shock"), ylab = "%", zero = FALSE)
  draw_band(dates, q, COLS[s])
}
add_note(sprintf("Note: share of the %d-quarter forecast error variance of velocity growth explained by each shock.", cfg$h_fevd))
dev.off()

## 8.6 F08: historical decomposition of velocity growth (annual sums of quarterly contributions)
years_q   <- floor(dates + 1e-6)
annualize <- function(X) t(apply(X, 1, function(r) tapply(r, years_q, sum)))
years     <- sort(unique(years_q))
hd_med    <- t(sapply(1:3, function(j) apply(annualize(id$hd[, , 3, j]), 2, stats::median, na.rm = TRUE)))
obs       <- matrix(Y[nrow(Y) - nT + 1:nT, 3], nd, nT, byrow = TRUE) - id$baseline[, , 3]
obs_med   <- apply(annualize(obs), 2, stats::median, na.rm = TRUE)
open_pdf("F08_historical_decomposition.pdf", 7.2, 3.8)
stacked_bars(years, hd_med, COLS, "Historical decomposition of velocity growth (annual sum, p.p.)", obs_med)
legend("topleft", c(paste(SHOCKS, "shock"), "Velocity growth minus deterministic component"),
       fill = c(COLS, NA), border = NA, lty = c(NA, NA, NA, 1), pch = c(NA, NA, NA, 19), bty = "n", cex = 0.72, ncol = 2)
add_note("Note: median contribution of each shock (sum of quarterly rates within each year). The sum of medians may differ from the median of the total.")
dev.off()

## 8.7 F09: stochastic volatility and size of the structural shocks
open_pdf("F09_volatility.pdf", 7.2, 4.8)
par(mfrow = c(2, 3), mar = c(2.4, 3, 1.8, 0.6))
for (i in 1:3) {
  q <- summarize_draws(sqrt(ext$S[, , i, i]), 2)
  time_frame(dates, ylim_range(q$p16, q$p84), paste0("(", letters[i], ") Std. dev. of ", VARS[i], " errors"), zero = FALSE)
  draw_band(dates, q, "grey20", lwd = 1.3)
}
size  <- list(id$B0[, , 1, 1], id$B0[, , 1, 2], abs(id$B0[, , 3, 3]))
on_lb <- c(" (on dy)", " (on dy)", " (on dv)")
for (s in 1:3) {
  q <- summarize_draws(size[[s]], 2)
  time_frame(dates, ylim_range(q$p16, q$p84), paste0("(", letters[3 + s], ") Size of the ", tolower(SHOCKS[s]), " shock", on_lb[s]), zero = FALSE)
  draw_band(dates, q, COLS[s], lwd = 1.3)
}
add_note("Note: top row, standard deviation of the reduced-form errors; bottom row, impact of a one-s.d. structural shock. Median and 68% band.")
dev.off()


## -----------------------------------------------------------------------------
## 9. MCMC DIAGNOSTICS
## -----------------------------------------------------------------------------
## 9.1 Inefficiency factors and Geweke test by block of parameters
cat("\n== 3. MCMC diagnostics ==\n")
tab_diag <- mcmc_diagnostics(fit, cfg$p, dates)
sum_diag <- do.call(rbind, lapply(split(tab_diag, tab_diag$block), function(x) data.frame(
  block = x$block[1], n_parameters = sum(is.finite(x$IF)),
  IF_median = stats::median(x$IF, na.rm = TRUE),
  IF_p90 = stats::quantile(x$IF, 0.9, na.rm = TRUE, names = FALSE),
  IF_max = max(x$IF, na.rm = TRUE),
  geweke_reject_5pct = mean(abs(x$geweke_z) > 1.96, na.rm = TRUE))))
print(sum_diag, digits = 3, row.names = FALSE)

## 9.2 F10: diagnostics figure
open_pdf("F10_mcmc_diagnostics.pdf", 7.2, 5.4)
par(mfrow = c(2, 2))
boxplot(split(tab_diag$IF, tab_diag$block), col = "grey88", border = "grey30", pch = 20, cex = 0.4,
        main = "(a) Inefficiency factors", cex.axis = 0.75)
time_frame(dates, c(0, 100), "(b) Identification acceptance rate (%)", zero = FALSE)
lines(dates, 100 * id$acceptance, lwd = 1.4)
plot(parameter.draws(fit, type = "vcv", row = 3, col = 3)[, nT], type = "l", lwd = 0.4, col = "grey30",
     xlab = "", ylab = "", main = paste("(c) Trace: Var(dv) in", qlabel(dates[nT])))
plot(parameter.draws(fit, type = "lag1", row = 3, col = 3)[, nT], type = "l", lwd = 0.4, col = "grey30",
     xlab = "", ylab = "", main = paste("(d) Trace: A1[dv,dv] in", qlabel(dates[nT])))
add_note("Note: inefficiency factor = 1 + 2 x sum of autocorrelations (Parzen window, 4%). Low values indicate good mixing of the chain.")
dev.off()


## -----------------------------------------------------------------------------
## 10. ROBUSTNESS
## -----------------------------------------------------------------------------
## 10.1 Re-estimate the model changing one setting at a time
tab_rob <- velocity_summary(resp[, , 3, , ], dates, "Baseline")
tab_rob$acceptance <- mean(id$acceptance)
for (name in names(robustness)) {
  cat("\n-- Robustness:", name, "--\n")
  cfg_r <- utils::modifyList(cfg, c(robustness[[name]], rob_draws))
  res_r <- tryCatch({                                      # if one check fails, the others still run
    m <- run_model(tr, cfg_r, extra = FALSE)
    out <- velocity_summary(cumulate(m$id$irf)[, , 3, , ], m$dates, name)
    out$acceptance <- mean(m$id$acceptance)
    out
  }, error = function(e) { message("   failed: ", conditionMessage(e)); NULL })
  tab_rob <- rbind(tab_rob, res_r)
}

## 10.2 F11: velocity response under each specification (baseline band + median of each check)
specs <- unique(tab_rob$spec)
pal   <- c("black", "#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#999999", "#8C510A")
ltys  <- c(1, rep(c(1, 2, 4), length.out = length(specs) - 1))
open_pdf("F11_robustness.pdf", 7.2, 4.4)
for (h in c(8, 4)) {
  layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), heights = c(4, 1.4))
  par(mar = c(2.4, 3.2, 2, 0.6))
  for (s in 1:2) {
    sub <- tab_rob[tab_rob$horizon == h & tab_rob$shock == SHOCKS[s], ]
    b   <- sub[sub$spec == "Baseline", ]
    time_frame(sub$date, ylim_range(b$p16, b$p84, sub$p50),
               sprintf("(%s) Velocity after a %s shock, h = %d", letters[s], tolower(SHOCKS[s]), h))
    draw_band(b$date, b, "grey30", lwd = 2, alpha = 0.18)
    for (j in seq_along(specs)[-1]) {
      e <- sub[sub$spec == specs[j], ]
      lines(e$date, e$p50, col = pal[j], lwd = 1.2, lty = ltys[j])
    }
  }
  par(mar = c(0, 0, 0, 0))
  plot.new()
  legend("center", legend = specs, col = pal[seq_along(specs)], lty = ltys,
         lwd = c(2, rep(1.2, length(specs) - 1)), ncol = 3, bty = "n", cex = 0.62)
}
dev.off()


## -----------------------------------------------------------------------------
## 11. EXPORT (Excel for MATLAB) AND REPRODUCIBILITY
## -----------------------------------------------------------------------------
## 11.1 Helper: date x horizon matrix for surf() in MATLAB
cat("\n== 4. Exporting results ==\n")
matrix_3d <- function(m) { df <- as.data.frame(m); names(df) <- paste0("h", 0:H); cbind(date = dates, df) }

## 11.2 All sheets of the Excel file
sheets <- list(
  notes = data.frame(
    sheet = c("series_levels", "series_var", "period_stats", "unit_root", "lag_selection", "irf_long",
              "3D_<response>_<shock>_p50", "3D_V_<shock>_p16 / p84", "b0_long", "b0_three_dates",
              "fevd_velocity", "hd_velocity_annual", "structural_shocks", "volatility", "acceptance",
              "date_comparison", "diagnostics_summary", "diagnostics_detail", "robustness", "configuration"),
    content = c("Levels (millions of Bs), annual velocity, M2/GDP and year-on-year rates (not seasonally adjusted)",
                "Quarterly growth rates, seasonally adjusted (dy, inflation, velocity, M2)",
                "Means and standard deviations by period",
                "p-values of the Phillips-Perron, ADF and KPSS tests",
                "AIC, BIC and HQ criteria for p = 1 to 4",
                "All impulse responses: date x response x shock x horizon (p16, p50, p84)",
                "Date x horizon matrix (h0 to h12) for surf() in MATLAB",
                "68% band of the cumulative velocity response",
                "Impact matrix B0,t (one-s.d. shocks) for every quarter",
                "Impact matrix B0,t at the three selected dates",
                paste0("Variance decomposition of velocity at ", cfg$h_fevd, " quarters (share)"),
                "Median contribution of each shock to annual velocity growth",
                "Estimated structural shocks (standard deviation units)",
                "Standard deviation of the reduced-form errors",
                "Share of draws with an accepted rotation in each quarter",
                "Change in the cumulative velocity response between dates and posterior probability of an increase",
                "Inefficiency factors and Geweke test by block",
                "Inefficiency factors by parameter (one quarter per year)",
                "Cumulative velocity response (h = 4, 8) in each specification",
                "Settings used in this run")),
  series_levels       = sf,
  series_var          = tr,
  period_stats        = tab_periods,
  unit_root           = tab_ur,
  lag_selection       = tab_lags,
  irf_long            = to_long(q_resp, list(date = dates, response = RESP, shock = SHOCKS, horizon = 0:H)),
  b0_long             = to_long(q_B0, list(date = dates, variable = VARS, shock = SHOCKS)),
  fevd_velocity       = to_long(lapply(q_fevd, function(a) a[, 3, ]), list(date = dates, shock = SHOCKS)),
  hd_velocity_annual  = data.frame(year = years, supply = hd_med[1, ], demand = hd_med[2, ],
                                   money_demand = hd_med[3, ], observed_minus_deterministic = obs_med),
  structural_shocks   = to_long(q_e, list(date = dates, shock = SHOCKS)),
  volatility          = do.call(rbind, lapply(1:3, function(i) {
                          q <- summarize_draws(sqrt(ext$S[, , i, i]), 2)
                          data.frame(date = dates, variable = VARS[i], p16 = q$p16, p50 = q$p50, p84 = q$p84) })),
  acceptance          = data.frame(date = dates, rate = id$acceptance),
  date_comparison     = tab_comp,
  diagnostics_summary = sum_diag,
  diagnostics_detail  = tab_diag,
  robustness          = tab_rob,
  configuration       = data.frame(setting = names(cfg), value = sapply(cfg, function(v) paste(v, collapse = ", ")))
)
sheets$b0_three_dates <- sheets$b0_long[sheets$b0_long$date %in% dates[idx], ]
for (r in 1:4) for (s in 1:3) sheets[[sprintf("3D_%s_%s_p50", RTAGS[r], TAGS[s])]] <- matrix_3d(q_resp$p50[, r, s, ])
for (s in 1:3) {
  sheets[[sprintf("3D_V_%s_p16", TAGS[s])]] <- matrix_3d(q_resp$p16[, 3, s, ])
  sheets[[sprintf("3D_V_%s_p84", TAGS[s])]] <- matrix_3d(q_resp$p84[, 3, s, ])
}
writexl::write_xlsx(sheets, file.path(OUT, "tvp_svar_sv_results.xlsx"))

## 11.3 MATLAB script that draws the 3D surfaces from the Excel file
writeLines(c(
  "% 3D surfaces of the cumulative velocity response (reads the Excel file produced in R)",
  "file   = 'tvp_svar_sv_results.xlsx';",
  "shocks = {'Supply', 'Demand', 'MoneyDemand'};",
  "titles = {'supply', 'demand', 'money demand'};",
  "for k = 1:numel(shocks)",
  "    T = readtable(file, 'Sheet', ['3D_V_' shocks{k} '_p50']);",
  "    date = T.date;  Z = T{:, 2:end};  h = 0:size(Z, 2) - 1;",
  "    figure('Color', 'w', 'Position', [100 100 760 520]);",
  "    surf(h, date, Z, 'EdgeColor', [0.3 0.3 0.3], 'EdgeAlpha', 0.25);",
  "    xlabel('Horizon (quarters)'); ylabel('Date'); zlabel('Cumulative velocity response (%)');",
  "    title(['Velocity after a ' titles{k} ' shock']);",
  "    colormap(parula); colorbar; view(-35, 28); grid on; box on;",
  "    set(gca, 'FontName', 'Times New Roman', 'FontSize', 11);",
  "    exportgraphics(gcf, ['irf3d_velocity_' shocks{k} '.pdf'], 'ContentType', 'vector');",
  "end"), file.path(OUT, "matlab_3d_plots.m"))

## 11.4 Reproducibility: R session and main results
writeLines(utils::capture.output(utils::sessionInfo()), file.path(OUT, "sessionInfo.txt"))
saveRDS(list(cfg = cfg, dates = dates, irf = id$irf, B0 = id$B0, fevd = id$fevd, hd = id$hd, resp = resp),
        file.path(OUT, "results_base.rds"))
cat("\nDone. All outputs are in the folder '", OUT, "'.\n", sep = "")
