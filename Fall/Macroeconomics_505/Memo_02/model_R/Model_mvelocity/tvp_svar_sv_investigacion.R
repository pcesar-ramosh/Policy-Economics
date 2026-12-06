## =============================================================================
##  TVP-SVAR WITH STOCHASTIC VOLATILITY
##  Velocity of Money in Bolivia: Supply and Demand Shocks (1990–2026)
##  Memo 2, Econ 505 (Williams College)
##  Professor: Ken Kuttner, PhD.
##  Update: Cesar Ramos
##
##  Code Based in following repositories
##  Model:  Primiceri (2005), with the Del Negro and Primiceri (2015) correction,
##          estimated using the 'bvarsv' package (Krueger, 2015).
##
##  Identification (period-by-period, Benati and Mumtaz, 2007):
##          sign restrictions (Rubio-Ramírez, Waggoner, and Zha, 2010)
##          + zero-impact restriction (Arias, Rubio-Ramírez, and Waggoner, 2018).
##
##  Save the following outputs in the 'results/' folder:
##
##  Vector PDFs (unlimited resolution, paper-style format):
##      F01_stylized_facts.pdf
##      F02_var_series.pdf
##      F03_3d_irf.pdf
##      F04_irf_over_time.pdf
##      F05_irf_three_dates.pdf
##      F06_time_varying_impact_matrix.pdf
##      F07_variance_decomposition.pdf
##      F08_historical_decomposition.pdf
##      F09_volatility.pdf
##      F10_mcmc_diagnostics.pdf
##      F11_robustness.pdf
##
##  Excel:
##      tvp_svar_sv_results.xlsx
##      (series, IRFs, matrices for 3D plots, tables)
##
##  MATLAB:
##      matlab_3d_plots.m
##      (reads the Excel file and generates the 3D surfaces)
##
##  Reproducibility:
##      configuration and sessionInfo.txt
##
##  Required packages:
##      install.packages(c("bvarsv", "readxl", "writexl"))
##
##  Optional (recommended):
##      install.packages(c("seasonal", "tseries", "coda"))
##
## =============================================================================

## ---------------------------------------------------------------------------
## 0. OPCIONES
## ---------------------------------------------------------------------------
RAPIDO   <- TRUE    # TRUE: prueba (pocos draws). FALSE: versión final del memo (más lenta)
IDIOMA   <- "en"    # "es" o "en": idioma de las etiquetas de los gráficos (el memo va en inglés)
ROBUSTEZ <- TRUE    # re-estima el modelo con especificaciones alternativas
DIR      <- "resultados"

cfg <- list(
  archivo     = "datos_trimestrales_empalmado.xlsx",
  hoja        = "trimestral",
  col_m2      = "m2_prom",       # "m2_prom" (promedio del trimestre) o "m2" (fin de trimestre)
  inflacion   = "deflactor",     # "deflactor" (identidad MV = PY exacta) o "ipc"
  sa          = "x13",           # ajuste estacional: "x13" (paquete seasonal) o "dummies"
  p           = 2,               # rezagos (Primiceri 2005)
  tau         = 40,              # muestra de entrenamiento para los priors (trimestres)
  k_Q = 0.01, k_S = 0.1, k_W = 0.01,           # priors de Primiceri (2005)
  nrep        = if (RAPIDO) 5000 else 30000,   # draws del MCMC después del burn-in
  nburn       = if (RAPIDO) 2000 else 10000,   # burn-in
  thin        = 10,
  n_draws     = if (RAPIDO) 300 else 1000,     # draws usados en la identificación
  esquema     = "signos_cero",   # "signos_cero" (base) o "signos" (solo signos)
  h_signos    = 1,               # signos exigidos en h = 0..h_signos
  max_tries   = 500,             # rotaciones probadas por draw y trimestre
  H           = 12,              # horizonte de las IRF (trimestres)
  h_fevd      = 8,               # horizonte de la descomposición de varianza
  fin_muestra = Inf,             # último trimestre usado (Inf = todos)
  fechas_sel  = c(2005.00, 2015.00, 2025.25)   # 2005T1, 2015T1, 2025T2
)
ROB <- list(nrep = if (RAPIDO) 4000 else 15000, nburn = if (RAPIDO) 1500 else 5000,
            n_draws = if (RAPIDO) 200 else 500)

## Restricciones de signo (filas: dy, pi, dv; 1 = positivo, -1 = negativo, NA = libre)
##   Fundamento: AD/AS de Kuttner. Demanda: y y pi en la misma dirección; oferta: en direcciones opuestas.
##   La respuesta de la velocidad (dv) queda libre: es el resultado del estudio.
RESTR <- cbind(oferta = c(1, -1, NA), demanda = c(1, 1, NA))

## Períodos para los hechos estilizados (áreas sombreadas en los gráficos)
PERIODOS <- data.frame(nombre = c("1991-2005", "2006-2014", "2015-2022", "2023-2026"),
                       desde  = c(1991, 2006, 2015, 2023),
                       hasta  = c(2005.75, 2014.75, 2022.75, 2026.75))

for (pk in c("bvarsv", "readxl", "writexl")) {
  if (!requireNamespace(pk, quietly = TRUE)) stop("Instala el paquete: install.packages('", pk, "')")
}
library(bvarsv)
set.seed(2026)
dir.create(DIR, showWarnings = FALSE)

lab <- function(es, en) if (IDIOMA == "es") es else en
etq <- function(f) sprintf("%d%s%d", floor(f + 1e-6), lab("T", "Q"), round((f - floor(f + 1e-6)) * 4) + 1)
VARS <- c("dy", "pi", "dv")
VARS_LAB <- c(lab("Crecimiento del PIB real", "Real GDP growth"), lab("Inflacion", "Inflation"),
              lab("Crecimiento de la velocidad", "Velocity growth"))
nombres_choques <- function(esq) c(lab("Oferta", "Supply"), lab("Demanda", "Demand"),
                                   if (esq == "signos_cero") lab("Demanda de dinero", "Money demand") else "Residual")
CH   <- nombres_choques(cfg$esquema)
RESP <- c(lab("PIB real (nivel, %)", "Real GDP (level, %)"), lab("Inflacion (p.p.)", "Inflation (p.p.)"),
          lab("Velocidad (nivel, %)", "Velocity (level, %)"), lab("M2 (nivel, %)", "M2 (level, %)"))
COL <- c("#0072B2", "#D55E00", "#009E73")            # oferta, demanda, tercer shock (Okabe-Ito)
COL_FECHAS <- c("#4D4D4D", "#0072B2", "#D55E00")     # 2005, 2015, 2025

## ---------------------------------------------------------------------------
## 1. DATOS Y TRANSFORMACIONES
## ---------------------------------------------------------------------------
leer_datos <- function(cfg) {
  dat <- as.data.frame(readxl::read_excel(cfg$archivo, sheet = cfg$hoja))
  req <- c("anio", "trimestre", "pib_real", "pib_nominal", cfg$col_m2, "cpi")
  falta <- setdiff(req, names(dat))
  if (length(falta)) stop("Faltan columnas en el Excel: ", paste(falta, collapse = ", "))
  dat <- dat[order(dat$anio, dat$trimestre), req]
  dat <- dat[stats::complete.cases(dat), ]
  dat$M2 <- dat[[cfg$col_m2]]
  dat$fecha <- dat$anio + (dat$trimestre - 1) / 4
  if (any(abs(diff(dat$fecha) - 0.25) > 1e-6)) stop("Hay trimestres faltantes o repetidos en los datos")
  dat
}

desest_dummies <- function(x, q) {
  m <- stats::lm(x ~ factor(q), na.action = stats::na.exclude)
  as.numeric(stats::residuals(m)) + mean(x, na.rm = TRUE)
}
sa_x13 <- function(x, inicio) {
  as.numeric(seasonal::final(seasonal::seas(stats::ts(x, start = inicio, frequency = 4))))
}

## Variables del VAR en % trimestral: dy (PIB real), pi (deflactor o IPC), dv (velocidad de M2)
transformar <- function(dat, cfg) {
  inicio <- c(dat$anio[1], dat$trimestre[1])
  g <- function(x) 100 * diff(log(x))
  niv <- NULL
  if (cfg$sa == "x13" && requireNamespace("seasonal", quietly = TRUE)) {
    niv <- tryCatch(data.frame(R = sa_x13(dat$pib_real, inicio), N = sa_x13(dat$pib_nominal, inicio),
                               M = sa_x13(dat$M2, inicio), C = sa_x13(dat$cpi, inicio)),
                    error = function(e) { message("X-13 fallo (", conditionMessage(e), "); se usan dummies."); NULL })
  }
  if (!is.null(niv)) {
    out <- data.frame(dy = g(niv$R), pi_def = g(niv$N / niv$R), dv = g(niv$N / niv$M),
                      dm = g(niv$M), pi_ipc = g(niv$C))
    metodo <- "X-13ARIMA-SEATS"
  } else {
    q <- dat$trimestre[-1]
    out <- data.frame(dy = desest_dummies(g(dat$pib_real), q),
                      pi_def = desest_dummies(g(dat$pib_nominal / dat$pib_real), q),
                      dv = desest_dummies(g(dat$pib_nominal / dat$M2), q),
                      dm = desest_dummies(g(dat$M2), q),
                      pi_ipc = desest_dummies(g(dat$cpi), q))
    metodo <- "dummies trimestrales"
  }
  out$pi <- if (cfg$inflacion == "ipc") out$pi_ipc else out$pi_def
  out$fecha <- dat$fecha[-1]
  out <- out[out$fecha <= cfg$fin_muestra, ]
  attr(out, "metodo_sa") <- metodo
  out
}

## Series para los hechos estilizados (sin desestacionalizar, tasas interanuales)
hechos_datos <- function(dat) {
  roll4 <- function(x) as.numeric(stats::filter(x, rep(1, 4), sides = 1))
  yoy <- function(x) c(rep(NA, 4), 100 * (x[5:length(x)] / x[1:(length(x) - 4)] - 1))
  V <- roll4(dat$pib_nominal) / dat$M2          # velocidad anual: PIB nominal de 4 trimestres / M2
  data.frame(fecha = dat$fecha, anio = dat$anio, trimestre = dat$trimestre,
             pib_real = dat$pib_real, pib_nominal = dat$pib_nominal, M2 = dat$M2, ipc = dat$cpi,
             V_anual = V, M2_PIB = 100 / V,
             infl_ipc = yoy(dat$cpi), infl_def = yoy(dat$pib_nominal / dat$pib_real),
             crec_pib = yoy(dat$pib_real), crec_m2 = yoy(dat$M2), crec_pibn = yoy(dat$pib_nominal),
             crec_v = yoy(V))
}

estad_periodos <- function(hf, tr) {
  m <- function(x) mean(x, na.rm = TRUE)
  s <- function(x) stats::sd(x, na.rm = TRUE)
  do.call(rbind, lapply(seq_len(nrow(PERIODOS)), function(k) {
    s1 <- hf$fecha >= PERIODOS$desde[k] & hf$fecha <= PERIODOS$hasta[k]
    s2 <- tr$fecha >= PERIODOS$desde[k] & tr$fecha <= PERIODOS$hasta[k]
    data.frame(periodo = PERIODOS$nombre[k],
               V_anual_promedio = m(hf$V_anual[s1]), M2_PIB_promedio = m(hf$M2_PIB[s1]),
               crec_PIB_ia = m(hf$crec_pib[s1]), infl_IPC_ia = m(hf$infl_ipc[s1]),
               crec_M2_ia = m(hf$crec_m2[s1]), crec_V_ia = m(hf$crec_v[s1]),
               dy_media = m(tr$dy[s2]), dy_desv = s(tr$dy[s2]),
               pi_media = m(tr$pi[s2]), pi_desv = s(tr$pi[s2]),
               dv_media = m(tr$dv[s2]), dv_desv = s(tr$dv[s2]),
               corr_pi_dv = if (sum(s2) > 2) stats::cor(tr$pi[s2], tr$dv[s2]) else NA)
  }))
}

raiz_unitaria <- function(tr) {
  hay_ts <- requireNamespace("tseries", quietly = TRUE)
  do.call(rbind, lapply(VARS, function(v) {
    x <- tr[[v]]
    data.frame(serie = v,
               PP_pvalor   = stats::PP.test(x)$p.value,
               ADF_pvalor  = if (hay_ts) suppressWarnings(tseries::adf.test(x)$p.value) else NA,
               KPSS_pvalor = if (hay_ts) suppressWarnings(tseries::kpss.test(x)$p.value) else NA)
  }))
}

seleccion_rezagos <- function(Y, pmax = 4) {
  Tn <- nrow(Y); n <- ncol(Y)
  do.call(rbind, lapply(1:pmax, function(p) {
    yy <- Y[(pmax + 1):Tn, , drop = FALSE]
    X <- cbind(1, do.call(cbind, lapply(1:p, function(l) Y[(pmax + 1 - l):(Tn - l), , drop = FALSE])))
    B <- solve(crossprod(X), crossprod(X, yy))
    E <- yy - X %*% B
    Te <- nrow(yy); k <- ncol(X) * n
    ld <- log(det(crossprod(E) / Te))
    data.frame(p = p, AIC = ld + 2 * k / Te, BIC = ld + k * log(Te) / Te, HQ = ld + 2 * k * log(log(Te)) / Te)
  }))
}

## ---------------------------------------------------------------------------
## 2. ESTIMACIÓN Y EXTRACCIÓN DE DRAWS
## ---------------------------------------------------------------------------
estimar <- function(Y, cfg) {
  bvar.sv.tvp(Y, p = cfg$p, tau = cfg$tau, nf = 1, nrep = cfg$nrep, nburn = cfg$nburn,
              thinfac = cfg$thin, itprint = cfg$nrep, save.parameters = TRUE,
              k_Q = cfg$k_Q, k_S = cfg$k_S, k_W = cfg$k_W)
}

extraer <- function(fit, cfg, n_usar) {
  S11 <- parameter.draws(fit, type = "vcv", row = 1, col = 1)      # [draws, tiempo]
  n_tot <- nrow(S11); nT <- ncol(S11); p <- cfg$p
  idx <- unique(round(seq(1, n_tot, length.out = min(n_usar, n_tot))))
  nd <- length(idx)
  A <- array(NA_real_, c(nd, nT, 3, 3, p))
  S <- array(NA_real_, c(nd, nT, 3, 3))
  C <- array(NA_real_, c(nd, nT, 3))
  for (l in 1:p) for (i in 1:3) for (j in 1:3) {
    A[, , i, j, l] <- parameter.draws(fit, type = paste0("lag", l), row = i, col = j)[idx, , drop = FALSE]
  }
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

## ---------------------------------------------------------------------------
## 3. IDENTIFICACIÓN, IRF, DESCOMPOSICIÓN DE VARIANZA E HISTÓRICA
## ---------------------------------------------------------------------------
coef_ma <- function(Al, H) {                       # Psi_h: respuestas de forma reducida
  p <- length(Al)
  Psi <- array(0, c(3, 3, H + 1))
  Psi[, , 1] <- diag(3)
  for (h in 1:H) for (l in 1:min(h, p)) Psi[, , h + 1] <- Psi[, , h + 1] + Al[[l]] %*% Psi[, , h + 1 - l]
  Psi
}
rot_2d <- function() {                             # gira solo las columnas 1-2 (mantiene el cero)
  w <- stats::runif(1, 0, 2 * base::pi)
  Q <- diag(3)
  Q[1:2, 1:2] <- matrix(c(cos(w), sin(w), -sin(w), cos(w)), 2, 2)
  Q
}
rot_haar <- function() {                           # rotación uniforme 3x3 (Rubio-Ramírez et al. 2010)
  z <- qr(matrix(stats::rnorm(9), 3, 3))
  qr.Q(z) %*% diag(sign(diag(qr.R(z))))
}
cumple <- function(x, patron) all(is.na(patron) | patron == 0 | sign(x) == patron)

identificar_uno <- function(P, Psi, cfg) {
  cand <- if (cfg$esquema == "signos_cero") 1:2 else 1:3
  for (k in seq_len(cfg$max_tries)) {
    B <- P %*% (if (cfg$esquema == "signos_cero") rot_2d() else rot_haar())
    for (j in cand) if (B[1, j] < 0) B[, j] <- -B[, j]       # los candidatos suben dy
    s  <- cand[B[2, cand] < 0][1]                            # oferta: baja pi
    dm <- cand[B[2, cand] > 0][1]                            # demanda: sube pi
    if (is.na(s) || is.na(dm)) next
    B0 <- B[, c(s, dm, setdiff(1:3, c(s, dm)))]
    if (B0[3, 3] > 0) B0[, 3] <- -B0[, 3]                    # tercer shock: la velocidad cae
    ok <- TRUE
    for (h in 0:cfg$h_signos) {
      Th <- Psi[, , h + 1] %*% B0
      if (!(cumple(Th[, 1], RESTR[, 1]) && cumple(Th[, 2], RESTR[, 2]))) { ok <- FALSE; break }
    }
    if (ok) return(B0)
  }
  NULL
}

identificar_todo <- function(ext, Y, cfg, extra = TRUE) {
  nd <- ext$nd; nT <- ext$nT; p <- cfg$p; H <- cfg$H
  irf  <- array(NA_real_, c(nd, nT, 3, 3, H + 1))   # [draw, t, variable, shock, h] (shocks normalizados)
  B0s  <- array(NA_real_, c(nd, nT, 3, 3))          # matriz de impacto (shock de 1 desv. estándar)
  fevd <- if (extra) array(NA_real_, c(nd, nT, 3, 3)) else NULL
  for (dr in 1:nd) {
    if (dr %% 100 == 0) cat("   identificacion: draw", dr, "de", nd, "\n")
    for (k in 1:nT) {
      Al  <- lapply(1:p, function(l) ext$A[dr, k, , , l])
      Psi <- coef_ma(Al, H)
      P <- tryCatch(t(chol(ext$S[dr, k, , ])), error = function(e) NULL)
      if (is.null(P)) next
      B0 <- identificar_uno(P, Psi, cfg)
      if (is.null(B0)) next
      B0s[dr, k, , ] <- B0
      Bn <- B0 %*% diag(c(1 / B0[1, 1], 1 / B0[1, 2], 1 / abs(B0[3, 3])))   # +1 en dy; -1 en dv
      for (h in 0:H) irf[dr, k, , , h + 1] <- Psi[, , h + 1] %*% Bn
      if (extra) {
        acc <- matrix(0, 3, 3)
        for (h in 0:cfg$h_fevd) acc <- acc + (Psi[, , h + 1] %*% B0)^2
        fevd[dr, k, , ] <- acc / rowSums(acc)
      }
    }
  }
  out <- list(irf = irf, B0 = B0s, fevd = fevd, aceptacion = colMeans(!is.na(B0s[, , 1, 1])))
  if (extra) out <- c(out, descomposicion_historica(ext, Y, B0s, p))
  out
}

## Descomposición histórica exacta para un VAR con parámetros cambiantes:
##   e_t = B0_t^{-1} u_t ;  z_t^(j) = sum_l B_{l,t} z_{t-l}^(j) + B0_t[, j] e_{j,t}
##   y_t = base_t + sum_j z_t^(j)   (base = constantes + condiciones iniciales)
descomposicion_historica <- function(ext, Y, B0s, p) {
  nd <- ext$nd; nT <- ext$nT; off <- nrow(Y) - nT
  hd   <- array(NA_real_, c(nd, nT, 3, 3))
  base <- array(NA_real_, c(nd, nT, 3))
  e    <- array(NA_real_, c(nd, nT, 3))
  if (off < p) { warning("No hay rezagos suficientes para la descomposicion historica"); return(list(hd = hd, base = base, e = e)) }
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
    base[dr, , ] <- Y[off + 1:nT, ] - apply(z, c(1, 2), sum)
  }
  list(hd = hd, base = base, e = e)
}

acumular <- function(irf) {                        # suma en el horizonte: efecto sobre el nivel
  out <- irf
  for (h in 2:dim(irf)[5]) out[, , , , h] <- out[, , , , h - 1] + irf[, , , , h]
  out
}
resumir <- function(x, margen) {                   # mediana y banda 16-84% sobre los draws
  f <- function(p) apply(x, margen, stats::quantile, probs = p, na.rm = TRUE, names = FALSE)
  list(p16 = f(0.16), p50 = f(0.50), p84 = f(0.84))
}
a_largo <- function(q, dimnombres) {               # arreglo -> tabla larga para Excel
  df <- do.call(expand.grid, c(dimnombres, list(stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)))
  df$p16 <- as.vector(q$p16); df$p50 <- as.vector(q$p50); df$p84 <- as.vector(q$p84)
  df
}

## ---------------------------------------------------------------------------
## 4. DIAGNÓSTICOS DEL MCMC (factores de ineficiencia, Geweke)
## ---------------------------------------------------------------------------
factor_ineficiencia <- function(x, ancho = 0.04) {   # 1 + 2 sum w(k) rho_k, ventana de Parzen al 4%
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 50 || stats::sd(x) == 0) return(NA_real_)
  L <- max(2, floor(ancho * n))
  r <- stats::acf(x, lag.max = L, plot = FALSE)$acf[-1]
  u <- (1:L) / L
  w <- ifelse(u <= 0.5, 1 - 6 * u^2 + 6 * u^3, 2 * (1 - u)^3)
  1 + 2 * sum(w * r)
}
diagnosticos <- function(fit, p, fe) {
  usar_coda <- requireNamespace("coda", quietly = TRUE)
  filas <- list()
  agregar <- function(bloque, nombre, mat) {
    cols <- seq(1, ncol(mat), by = 4)                      # un trimestre por año
    mat <- mat[, cols, drop = FALSE]
    if (nrow(mat) > 5000) mat <- mat[round(seq(1, nrow(mat), length.out = 5000)), , drop = FALSE]
    gz <- if (usar_coda) apply(mat, 2, function(v) tryCatch(as.numeric(coda::geweke.diag(coda::mcmc(v))$z),
                                                            error = function(e) NA_real_)) else NA_real_
    filas[[length(filas) + 1]] <<- data.frame(bloque = bloque, parametro = nombre, fecha = fe[cols],
                                              FI = apply(mat, 2, factor_ineficiencia), geweke_z = gz)
  }
  for (l in 1:p) for (i in 1:3) for (j in 1:3)
    agregar("Coeficientes", sprintf("A%d[%d,%d]", l, i, j), parameter.draws(fit, type = paste0("lag", l), row = i, col = j))
  for (i in 1:3) agregar("Constantes", sprintf("c[%d]", i), parameter.draws(fit, type = "intercept", row = i, col = 1))
  for (i in 1:3) for (j in i:3)
    agregar("Covarianzas", sprintf("Omega[%d,%d]", i, j), parameter.draws(fit, type = "vcv", row = i, col = j))
  do.call(rbind, filas)
}

comparar_fechas <- function(resp, idx_sel, fe) {    # probabilidad posterior de cambio entre fechas
  pares <- list(c(1, 2), c(2, 3), c(1, 3))
  filas <- list()
  for (s in 1:2) for (h in c(4, 8)) for (pr in pares) {
    a <- resp[, idx_sel[pr[1]], 3, s, h + 1]
    b <- resp[, idx_sel[pr[2]], 3, s, h + 1]
    ok <- is.finite(a) & is.finite(b)
    dif <- b[ok] - a[ok]
    filas[[length(filas) + 1]] <- data.frame(
      choque = CH[s], h = h, desde = etq(fe[idx_sel[pr[1]]]), hasta = etq(fe[idx_sel[pr[2]]]),
      resp_desde_p50 = stats::median(a[ok]), resp_hasta_p50 = stats::median(b[ok]),
      dif_p16 = stats::quantile(dif, 0.16, names = FALSE), dif_p50 = stats::median(dif),
      dif_p84 = stats::quantile(dif, 0.84, names = FALSE),
      prob_aumento = mean(dif > 0), n_draws = sum(ok))
  }
  do.call(rbind, filas)
}

## ---------------------------------------------------------------------------
## 5. FUNCIONES GRÁFICAS (estilo paper, PDF vectorial)
## ---------------------------------------------------------------------------
abrir_pdf <- function(nombre, ancho, alto) {
  grDevices::pdf(file.path(DIR, nombre), width = ancho, height = alto, family = "Times",
                 pointsize = 10, useDingbats = FALSE)
  par(mar = c(2.6, 3.4, 2, 0.8), oma = c(1.4, 0, 0, 0), mgp = c(2.1, 0.5, 0), tcl = -0.25,
      las = 1, cex.axis = 0.8, cex.lab = 0.85, cex.main = 0.9, font.main = 1, bty = "l")
}
nota <- function(texto) mtext(texto, side = 1, line = 0.3, outer = TRUE, cex = 0.62, adj = 0, font = 3)
rng <- function(...) {
  v <- unlist(list(...)); v <- v[is.finite(v)]
  if (!length(v)) return(c(-1, 1))
  r <- range(v)
  if (diff(r) == 0) r <- r + c(-1, 1)
  r + c(-1, 1) * 0.04 * diff(r)
}
marco <- function(x, ylim, main, ylab = "", sombra = TRUE, cero = TRUE) {
  plot(NA, xlim = range(x, na.rm = TRUE), ylim = ylim, main = main, xlab = "", ylab = ylab)
  u <- par("usr")
  if (sombra) {
    rect(2006, u[3], 2015, u[4], col = "grey94", border = NA)
    rect(2023, u[3], u[2], u[4], col = "grey88", border = NA)
  }
  abline(h = axTicks(2), col = "grey80", lwd = 0.4, lty = 3)
  if (cero) abline(h = 0, col = "grey35", lwd = 0.7)
  box(bty = "l")
}
dibujar_banda <- function(x, q, col, lwd = 1.6, alpha = 0.22) {
  ok <- is.finite(q$p50) & is.finite(q$p16) & is.finite(q$p84)
  if (!any(ok)) return(invisible(NULL))
  polygon(c(x[ok], rev(x[ok])), c(q$p16[ok], rev(q$p84[ok])), col = grDevices::adjustcolor(col, alpha), border = NA)
  lines(x[ok], q$p50[ok], col = col, lwd = lwd)
}
persp_col <- function(x, y, z, main, zlab) {
  nr <- nrow(z); nc <- ncol(z)
  zf <- (z[-1, -1] + z[-1, -nc] + z[-nr, -1] + z[-nr, -nc]) / 4
  lim <- suppressWarnings(max(abs(zf), na.rm = TRUE))
  if (!is.finite(lim) || lim == 0) lim <- 1
  pal <- grDevices::colorRampPalette(c("#2166AC", "#F7F7F7", "#B2182B"))(100)
  colf <- pal[cut(zf, breaks = seq(-lim, lim, length.out = 101), include.lowest = TRUE)]
  persp(x, y, z, theta = 35, phi = 25, expand = 0.65, col = colf, border = "grey30", lwd = 0.15,
        ticktype = "detailed", nticks = 5, xlab = lab("Fecha", "Date"), ylab = lab("Horizonte", "Horizon"),
        zlab = zlab, main = main, cex.axis = 0.6, cex.lab = 0.75)
}
barras_apiladas <- function(anios, M, cols, main, linea = NULL) {
  pos <- colSums(pmax(M, 0), na.rm = TRUE); neg <- colSums(pmin(M, 0), na.rm = TRUE)
  plot(NA, xlim = range(anios) + c(-0.6, 0.6), ylim = rng(pos, neg, linea), main = main, xlab = "", ylab = "")
  abline(h = axTicks(2), col = "grey80", lwd = 0.4, lty = 3)
  for (k in seq_along(anios)) {
    sp <- 0; sn <- 0
    for (j in seq_len(nrow(M))) {
      v <- M[j, k]
      if (!is.finite(v)) next
      if (v >= 0) { rect(anios[k] - 0.38, sp, anios[k] + 0.38, sp + v, col = cols[j], border = NA); sp <- sp + v }
      else        { rect(anios[k] - 0.38, sn + v, anios[k] + 0.38, sn, col = cols[j], border = NA); sn <- sn + v }
    }
  }
  abline(h = 0, col = "grey25", lwd = 0.7)
  if (!is.null(linea)) { lines(anios, linea, lwd = 1.4); points(anios, linea, pch = 19, cex = 0.45) }
  box(bty = "l")
}
NOTA_BANDAS <- lab("Nota: mediana posterior y banda del 68% (percentiles 16-84). Areas sombreadas: bolivianizacion (2006-2014) y crisis cambiaria (2023-2026).",
                   "Note: posterior median and 68% band (16th-84th percentiles). Shaded areas: bolivianization (2006-2014) and currency crisis (2023-2026).")

## ---------------------------------------------------------------------------
## 6. EJECUCIÓN: DATOS Y HECHOS ESTILIZADOS
## ---------------------------------------------------------------------------
cat("\n== 1. Datos ==\n")
dat <- leer_datos(cfg)
tr  <- transformar(dat, cfg)
Y   <- as.matrix(tr[, VARS])
fechas <- tr$fecha
cat("Muestra del VAR:", etq(min(fechas)), "-", etq(max(fechas)), "|", nrow(Y), "trimestres | ajuste estacional:",
    attr(tr, "metodo_sa"), "\n")

hf <- hechos_datos(dat)
tab_periodos <- estad_periodos(hf, tr)
tab_ur  <- raiz_unitaria(tr)
tab_lag <- seleccion_rezagos(Y)
cat("\nEstadisticas por periodo:\n"); print(tab_periodos, digits = 3, row.names = FALSE)
cat("\nPruebas de raiz unitaria (p-valores):\n"); print(tab_ur, digits = 3, row.names = FALSE)
cat("\nSeleccion de rezagos (VAR de coeficientes constantes):\n"); print(tab_lag, digits = 4, row.names = FALSE)

# F01: hechos estilizados
abrir_pdf("F01_hechos_estilizados.pdf", 7.2, 7.6)
par(mfrow = c(3, 2))
x <- hf$fecha
marco(x, rng(hf$V_anual), lab("(a) Velocidad de M2 (PIB nominal anual / M2)", "(a) M2 velocity (annual nominal GDP / M2)"), cero = FALSE)
lines(x, hf$V_anual, lwd = 1.6)
marco(x, rng(hf$M2_PIB), lab("(b) Monetizacion: M2 / PIB (%)", "(b) Monetization: M2 / GDP (%)"), cero = FALSE)
lines(x, hf$M2_PIB, lwd = 1.6, col = COL[1])
marco(x, rng(hf$infl_ipc, hf$infl_def), lab("(c) Inflacion interanual (%)", "(c) Inflation, year on year (%)"))
lines(x, hf$infl_ipc, lwd = 1.4); lines(x, hf$infl_def, lwd = 1.2, lty = 2, col = COL[2])
legend("topright", c(lab("IPC", "CPI"), lab("Deflactor del PIB", "GDP deflator")), lty = c(1, 2),
       col = c("black", COL[2]), lwd = 1.3, bty = "n", cex = 0.75)
marco(x, rng(hf$crec_pib), lab("(d) Crecimiento interanual del PIB real (%)", "(d) Real GDP growth, year on year (%)"))
lines(x, hf$crec_pib, lwd = 1.4)
marco(x, rng(hf$crec_m2, hf$crec_pibn), lab("(e) Crecimiento interanual de M2 y del PIB nominal (%)", "(e) Growth of M2 and nominal GDP, y/y (%)"))
lines(x, hf$crec_m2, lwd = 1.4, col = COL[1]); lines(x, hf$crec_pibn, lwd = 1.2, lty = 2)
legend("topright", c("M2", lab("PIB nominal", "Nominal GDP")), lty = c(1, 2), col = c(COL[1], "black"),
       lwd = 1.3, bty = "n", cex = 0.75)
per <- cut(hf$fecha, breaks = c(-Inf, PERIODOS$hasta), labels = PERIODOS$nombre)
pal_per <- c("#999999", "#0072B2", "#E69F00", "#D55E00")
ok <- is.finite(hf$infl_ipc) & is.finite(hf$crec_v)
plot(hf$infl_ipc[ok], hf$crec_v[ok], pch = 19, cex = 0.55, col = grDevices::adjustcolor(pal_per[as.integer(per[ok])], 0.85),
     xlab = lab("Inflacion IPC interanual (%)", "CPI inflation, y/y (%)"), ylab = "",
     main = lab("(f) Inflacion y crecimiento interanual de la velocidad (%)", "(f) Inflation and velocity growth, y/y (%)"))
abline(h = 0, v = 0, col = "grey75", lwd = 0.5)
abline(stats::lm(hf$crec_v[ok] ~ hf$infl_ipc[ok]), lty = 2, col = "grey30")
legend("bottomright", PERIODOS$nombre, pch = 19, col = pal_per, bty = "n", cex = 0.7)
nota(lab("Nota: areas sombreadas = bolivianizacion (2006-2014) y crisis cambiaria (2023-2026). Fuente: INE y BCB; calculos propios.",
         "Note: shaded areas = bolivianization (2006-2014) and currency crisis (2023-2026). Source: INE and BCB; own calculations."))
dev.off()

# F02: series usadas en el VAR
abrir_pdf("F02_series_var.pdf", 7.2, 5.6)
par(mfrow = c(3, 1))
for (i in 1:3) {
  marco(fechas, rng(Y[, i]), paste0("(", letters[i], ") ", VARS_LAB[i], lab(" (% trimestral, desestacionalizado)", " (% q/q, seasonally adjusted)")))
  lines(fechas, Y[, i], lwd = 1.2, col = COL[i])
}
nota(paste0(lab("Nota: diferencias logaritmicas x 100; ajuste estacional: ", "Note: log differences x 100; seasonal adjustment: "), attr(tr, "metodo_sa"), "."))
dev.off()

## ---------------------------------------------------------------------------
## 7. ESTIMACIÓN DEL MODELO BASE E IDENTIFICACIÓN
## ---------------------------------------------------------------------------
cat("\n== 2. Estimacion TVP-VAR-SV (Primiceri 2005) ==\n")
t0 <- Sys.time()
fit <- estimar(Y, cfg)
cat("Tiempo de estimacion:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")
ext <- extraer(fit, cfg, cfg$n_draws)
nT <- ext$nT; nd <- ext$nd; H <- cfg$H
fe <- tail(fechas, nT)
cat("Trimestres estimados:", etq(fe[1]), "-", etq(fe[nT]), "| draws guardados:", ext$n_tot, "| usados:", nd, "\n")
bp <- fit$Beta.postmean
cat(sprintf("Chequeo de alineacion: A1[1,1] ultimo trimestre = %.3f (draws) vs %.3f (Beta.postmean)\n",
            mean(ext$A[, nT, 1, 1, 1]), bp[1, 2, dim(bp)[3]]))

cat("\n== 3. Identificacion (", cfg$esquema, ") ==\n")
id <- identificar_todo(ext, Y, cfg, extra = TRUE)
cat("Tasa de aceptacion promedio:", round(100 * mean(id$aceptacion), 1), "% | minima:",
    round(100 * min(id$aceptacion), 1), "%\n")

cum  <- acumular(id$irf)
resp <- array(NA_real_, c(nd, nT, 4, 3, H + 1))     # PIB (nivel), inflacion, V (nivel), M2 (nivel)
resp[, , 1, , ] <- cum[, , 1, , ]
resp[, , 2, , ] <- id$irf[, , 2, , ]
resp[, , 3, , ] <- cum[, , 3, , ]
resp[, , 4, , ] <- cum[, , 1, , ] + cum[, , 2, , ] - cum[, , 3, , ]   # m = y + p - v
q_resp <- resumir(resp, 2:5)            # [t, respuesta, shock, h]
q_B0   <- resumir(id$B0, 2:4)           # [t, variable, shock]
q_fevd <- resumir(id$fevd, 2:4)
q_e    <- resumir(id$e, 2:3)
idx_sel <- sapply(cfg$fechas_sel, function(f) which.min(abs(fe - f)))

for (tt in idx_sel) {
  m <- matrix(sprintf("%6.2f [%5.2f, %5.2f]", q_B0$p50[tt, , ], q_B0$p16[tt, , ], q_B0$p84[tt, , ]), 3, 3,
              dimnames = list(VARS, CH))
  cat("\nMatriz de impacto B0,t (shock de 1 d.e.) en", etq(fe[tt]), "- mediana [16%, 84%]\n")
  print(noquote(m))
}
tab_comp <- comparar_fechas(resp, idx_sel, fe)
cat("\nCambio en la respuesta acumulada de la velocidad entre fechas (probabilidad posterior):\n")
print(tab_comp, digits = 3, row.names = FALSE)

## ---------------------------------------------------------------------------
## 8. GRÁFICOS DE RESULTADOS
## ---------------------------------------------------------------------------
# F03: superficies 3D de la respuesta acumulada de la velocidad
abrir_pdf("F03_irf_3d.pdf", 10.5, 3.9)
par(mfrow = c(1, 3), mar = c(1, 0.6, 2, 0.6))
for (s in 1:3) persp_col(fe, 0:H, q_resp$p50[, 3, s, ], paste0("(", letters[s], ") ", lab("Velocidad ante: ", "Velocity after: "), CH[s]),
                         lab("Resp. acumulada (%)", "Cumulative resp. (%)"))
nota(lab("Nota: mediana posterior de la respuesta acumulada de la velocidad (nivel, %). Oferta y demanda: shock que sube el PIB 1 p.p. en el impacto.",
         "Note: posterior median of the cumulative velocity response (level, %). Supply and demand: shock raising GDP growth by 1 p.p. on impact."))
dev.off()

# F04: respuesta de la velocidad en el tiempo, a 4 y 8 trimestres
abrir_pdf("F04_irf_en_el_tiempo.pdf", 7.2, 5.4)
par(mfrow = c(2, 2))
k <- 0
for (s in 1:2) for (h in c(4, 8)) {
  k <- k + 1
  q <- lapply(q_resp, function(a) a[, 3, s, h + 1])
  marco(fe, rng(q$p16, q$p84), sprintf("(%s) %s: %s, h = %d", letters[k], lab("Velocidad", "Velocity"), CH[s], h))
  dibujar_banda(fe, q, COL[s])
}
nota(NOTA_BANDAS)
dev.off()

# F05: IRF completas en tres fechas
abrir_pdf("F05_irf_tres_fechas.pdf", 7.2, 8.6)
par(mfrow = c(4, 3), mar = c(2.4, 3, 1.8, 0.6))
for (r in 1:4) for (s in 1:3) {
  qs <- lapply(seq_along(idx_sel), function(kk) lapply(q_resp, function(a) a[idx_sel[kk], r, s, ]))
  plot(NA, xlim = c(0, H), ylim = rng(unlist(lapply(qs, function(q) c(q$p16, q$p84)))),
       main = paste0(RESP[r], ": ", CH[s]), xlab = "", ylab = "", cex.main = 0.78)
  abline(h = axTicks(2), col = "grey80", lwd = 0.4, lty = 3); abline(h = 0, col = "grey35", lwd = 0.7)
  for (kk in seq_along(idx_sel)) dibujar_banda(0:H, qs[[kk]], COL_FECHAS[kk], lwd = 1.4, alpha = 0.12)
  if (r == 1 && s == 1) legend("topright", etq(fe[idx_sel]), col = COL_FECHAS, lwd = 1.4, bty = "n", cex = 0.7)
}
nota(lab("Nota: horizonte en trimestres; mediana y banda del 68%. M2 se obtiene de la identidad m = y + p - v.",
         "Note: horizon in quarters; median and 68% band. M2 follows from the identity m = y + p - v."))
dev.off()

# F06: matriz de impacto B0,t en el tiempo
abrir_pdf("F06_matriz_impacto_tiempo.pdf", 7.2, 6.4)
par(mfrow = c(3, 3), mar = c(2.4, 3, 1.8, 0.6))
for (i in 1:3) for (s in 1:3) {
  q <- lapply(q_B0, function(a) a[, i, s])
  marco(fe, rng(q$p16, q$p84), paste0(CH[s], " -> ", VARS[i]))
  dibujar_banda(fe, q, COL[s], lwd = 1.3)
}
nota(lab("Nota: impacto de un shock de una desviacion estandar (sin normalizar). Filas: variables; columnas: shocks.",
         "Note: impact of a one-standard-deviation shock (not normalized). Rows: variables; columns: shocks."))
dev.off()

# F07: descomposición de la varianza de la velocidad
abrir_pdf("F07_descomposicion_varianza.pdf", 7.2, 2.9)
par(mfrow = c(1, 3))
for (s in 1:3) {
  q <- lapply(q_fevd, function(a) 100 * a[, 3, s])
  marco(fe, c(0, 100), paste0("(", letters[s], ") ", CH[s]), ylab = "%", cero = FALSE)
  dibujar_banda(fe, q, COL[s])
}
nota(sprintf(lab("Nota: porcentaje de la varianza del error de pronostico de la velocidad a %d trimestres explicado por cada shock.",
                 "Note: share of the %d-quarter forecast error variance of velocity explained by each shock."), cfg$h_fevd))
dev.off()

# F08: descomposición histórica del crecimiento de la velocidad (sumas anuales)
anios_t <- floor(fe + 1e-6)
anual <- function(X) t(apply(X, 1, function(r) tapply(r, anios_t, sum)))
anios <- sort(unique(anios_t))
hd_med <- t(sapply(1:3, function(j) apply(anual(id$hd[, , 3, j]), 2, stats::median, na.rm = TRUE)))
obs <- matrix(Y[nrow(Y) - nT + 1:nT, 3], nd, nT, byrow = TRUE) - id$base[, , 3]
obs_med <- apply(anual(obs), 2, stats::median, na.rm = TRUE)
abrir_pdf("F08_descomposicion_historica.pdf", 7.2, 3.8)
par(mar = c(2.6, 3.4, 2, 0.8))
barras_apiladas(anios, hd_med, COL, lab("Descomposicion historica del crecimiento de la velocidad (suma anual, p.p.)",
                                        "Historical decomposition of velocity growth (annual sum, p.p.)"), linea = obs_med)
legend("topleft", c(CH, lab("Velocidad menos componente deterministico", "Velocity minus deterministic component")),
       fill = c(COL, NA), border = NA, lty = c(NA, NA, NA, 1), pch = c(NA, NA, NA, 19), bty = "n", cex = 0.72, ncol = 2)
nota(lab("Nota: contribucion mediana de cada shock (suma de las tasas trimestrales del año). La suma de medianas puede diferir de la mediana del total.",
         "Note: median contribution of each shock (sum of quarterly rates within the year). The sum of medians may differ from the median of the total."))
dev.off()

# F09: volatilidad estocástica y tamaño de los shocks
abrir_pdf("F09_volatilidad.pdf", 7.2, 4.8)
par(mfrow = c(2, 3), mar = c(2.4, 3, 1.8, 0.6))
for (i in 1:3) {
  q <- resumir(sqrt(ext$S[, , i, i]), 2)
  marco(fe, rng(q$p16, q$p84), paste0("(", letters[i], ") ", lab("Desv. estandar: ", "Std. dev.: "), VARS[i]), cero = FALSE)
  dibujar_banda(fe, q, "grey20", lwd = 1.3)
}
tam <- list(id$B0[, , 1, 1], id$B0[, , 1, 2], abs(id$B0[, , 3, 3]))
tam_lab <- c(lab(" (en dy)", " (on dy)"), lab(" (en dy)", " (on dy)"), lab(" (en dv)", " (on dv)"))
for (s in 1:3) {
  q <- resumir(tam[[s]], 2)
  marco(fe, rng(q$p16, q$p84), paste0("(", letters[3 + s], ") ", lab("Tamano: ", "Size: "), CH[s], tam_lab[s]), cero = FALSE)
  dibujar_banda(fe, q, COL[s], lwd = 1.3)
}
nota(lab("Nota: fila superior, desviacion estandar de los errores de forma reducida; fila inferior, impacto de un shock de 1 d.e. Mediana y banda del 68%.",
         "Note: top row, standard deviation of reduced-form errors; bottom row, impact of a 1 s.d. shock. Median and 68% band."))
dev.off()

## ---------------------------------------------------------------------------
## 9. DIAGNÓSTICOS DEL MCMC
## ---------------------------------------------------------------------------
cat("\n== 4. Diagnosticos del MCMC ==\n")
tab_diag <- diagnosticos(fit, cfg$p, fe)
res_diag <- do.call(rbind, lapply(split(tab_diag, tab_diag$bloque), function(x) data.frame(
  bloque = x$bloque[1], n_parametros = sum(is.finite(x$FI)),
  FI_mediana = stats::median(x$FI, na.rm = TRUE), FI_p90 = stats::quantile(x$FI, 0.9, na.rm = TRUE, names = FALSE),
  FI_max = max(x$FI, na.rm = TRUE),
  geweke_rechazo_5pct = if (all(is.na(x$geweke_z))) NA else mean(abs(x$geweke_z) > 1.96, na.rm = TRUE))))
print(res_diag, digits = 3, row.names = FALSE)

abrir_pdf("F10_diagnosticos_mcmc.pdf", 7.2, 5.4)
par(mfrow = c(2, 2))
boxplot(split(tab_diag$FI, tab_diag$bloque), col = "grey88", border = "grey30", outline = TRUE, pch = 20, cex = 0.4,
        main = lab("(a) Factores de ineficiencia", "(a) Inefficiency factors"), cex.axis = 0.75)
marco(fe, c(0, 100), lab("(b) Tasa de aceptacion de la identificacion (%)", "(b) Identification acceptance rate (%)"), cero = FALSE)
lines(fe, 100 * id$aceptacion, lwd = 1.4)
x1 <- parameter.draws(fit, type = "vcv", row = 3, col = 3)[, nT]
x2 <- parameter.draws(fit, type = "lag1", row = 3, col = 3)[, nT]
plot(x1, type = "l", lwd = 0.4, col = "grey30", xlab = "", ylab = "",
     main = paste0(lab("(c) Traza: Var(dv) en ", "(c) Trace: Var(dv) in "), etq(fe[nT])))
plot(x2, type = "l", lwd = 0.4, col = "grey30", xlab = "", ylab = "",
     main = paste0(lab("(d) Traza: A1[dv,dv] en ", "(d) Trace: A1[dv,dv] in "), etq(fe[nT])))
nota(lab("Nota: factor de ineficiencia = 1 + 2 x suma de autocorrelaciones (ventana de Parzen, 4%). Valores bajos indican buena mezcla de la cadena.",
         "Note: inefficiency factor = 1 + 2 x sum of autocorrelations (Parzen window, 4%). Low values indicate good mixing."))
dev.off()

## ---------------------------------------------------------------------------
## 10. ROBUSTEZ
## ---------------------------------------------------------------------------
resumen_v <- function(cumv, fe_x, nombre) {        # cumv: [draw, t, shock, h] respuesta acumulada de V
  do.call(rbind, lapply(1:2, function(s) do.call(rbind, lapply(c(4, 8), function(h) {
    q <- resumir(cumv[, , s, h + 1], 2)
    data.frame(especificacion = nombre, fecha = fe_x, choque = CH[s], h = h, p16 = q$p16, p50 = q$p50, p84 = q$p84)
  }))))
}
correr_especificacion <- function(cfg_r, nombre) {
  dat_r <- leer_datos(cfg_r)
  tr_r  <- transformar(dat_r, cfg_r)
  Y_r   <- as.matrix(tr_r[, VARS])
  fit_r <- estimar(Y_r, cfg_r)
  ext_r <- extraer(fit_r, cfg_r, cfg_r$n_draws)
  id_r  <- identificar_todo(ext_r, Y_r, cfg_r, extra = FALSE)
  out <- resumen_v(acumular(id_r$irf)[, , 3, , ], tail(tr_r$fecha, ext_r$nT), nombre)
  out$aceptacion <- mean(id_r$aceptacion)
  out
}

tab_rob <- resumen_v(resp[, , 3, , ], fe, "Base")
tab_rob$aceptacion <- mean(id$aceptacion)
if (ROBUSTEZ) {
  especs <- list(
    "k_W = 0.05 (volatilidad mas flexible)" = list(k_W = 0.05),
    "k_Q = 0.02 (coeficientes mas flexibles)" = list(k_Q = 0.02),
    "Signos solo en el impacto" = list(h_signos = 0),
    "Solo signos (sin cero)" = list(esquema = "signos"),
    "Muestra hasta 2025T4" = list(fin_muestra = 2025.75),
    "M2 de fin de trimestre" = list(col_m2 = "m2"),
    "Inflacion IPC" = list(inflacion = "ipc"),
    "Un rezago (p = 1)" = list(p = 1))
  for (nm in names(especs)) {
    cat("\n-- Robustez:", nm, "--\n")
    cfg_r <- utils::modifyList(cfg, c(especs[[nm]], ROB))
    res_r <- tryCatch(correr_especificacion(cfg_r, nm),
                      error = function(e) { message("   fallo: ", conditionMessage(e)); NULL })
    if (!is.null(res_r)) tab_rob <- rbind(tab_rob, res_r)
  }

  esp <- unique(tab_rob$especificacion)
  pal_r <- c("black", "#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#999999", "#8C510A")
  lty_r <- c(1, rep(c(1, 2, 4), length.out = length(esp) - 1))
  abrir_pdf("F11_robustez.pdf", 7.2, 3.9)
  for (h in c(8, 4)) {
    par(mfrow = c(1, 2), oma = c(4.2, 0, 0, 0), mar = c(2.4, 3.2, 2, 0.6))
    for (s in 1:2) {
      sub <- tab_rob[tab_rob$h == h & tab_rob$choque == CH[s], ]
      marco(sub$fecha, rng(sub$p16[sub$especificacion == "Base"], sub$p84[sub$especificacion == "Base"], sub$p50),
            sprintf("(%s) %s: %s, h = %d", letters[s], lab("Velocidad", "Velocity"), CH[s], h))
      b <- sub[sub$especificacion == "Base", ]
      dibujar_banda(b$fecha, list(p16 = b$p16, p50 = b$p50, p84 = b$p84), "grey30", lwd = 2, alpha = 0.18)
      for (kk in seq_along(esp)[-1]) {
        e <- sub[sub$especificacion == esp[kk], ]
        lines(e$fecha, e$p50, col = pal_r[kk], lwd = 1.2, lty = lty_r[kk])
      }
    }
    par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
    plot.new()
    legend("bottom", legend = esp, col = pal_r[seq_along(esp)], lty = lty_r, lwd = c(2, rep(1.2, length(esp) - 1)),
           ncol = 3, bty = "n", cex = 0.62)
  }
  dev.off()
}

## ---------------------------------------------------------------------------
## 11. EXPORTAR A EXCEL (para graficar en MATLAB) Y REPRODUCIBILIDAD
## ---------------------------------------------------------------------------
cat("\n== 5. Exportando resultados ==\n")
matriz_3d <- function(m) { df <- as.data.frame(m); names(df) <- paste0("h", 0:H); cbind(fecha = fe, df) }
etq_r <- c("PIB", "Infl", "V", "M2"); etq_s <- c("Oferta", "Demanda", "Tercero")

hojas <- list(
  notas = data.frame(hoja = c("series_niveles", "series_var", "estadisticas_periodos", "raiz_unitaria", "seleccion_rezagos",
                              "irf_largo", "3D_<resp>_<shock>_p50", "3D_V_<shock>_p16 / p84", "b0_largo", "b0_tres_fechas",
                              "fevd_velocidad", "hd_velocidad_anual", "shocks_estructurales", "volatilidad", "aceptacion",
                              "comparacion_fechas", "diagnostico_resumen", "diagnostico_detalle", "robustez", "configuracion"),
                     contenido = c("Niveles (millones de Bs), velocidad anual, M2/PIB y tasas interanuales (sin desestacionalizar)",
                                   "Variables del VAR: % trimestral desestacionalizado (dy, pi, dv, dm)",
                                   "Promedios y desviaciones por periodo",
                                   "p-valores de Phillips-Perron, ADF y KPSS",
                                   "Criterios AIC, BIC y HQ para p = 1..4",
                                   "Todas las IRF: fecha x respuesta x shock x horizonte (p16, p50, p84)",
                                   "Matriz fecha x horizonte (h0..h12) para surf() en MATLAB; tercer shock = demanda de dinero o residual",
                                   "Bandas de la respuesta acumulada de la velocidad",
                                   "Matriz de impacto B0,t (shock de 1 d.e.) para cada trimestre",
                                   "B0,t en las tres fechas seleccionadas",
                                   paste0("Descomposicion de varianza de la velocidad a ", cfg$h_fevd, " trimestres (fraccion)"),
                                   "Contribucion mediana de cada shock al crecimiento anual de la velocidad",
                                   "Shocks estructurales estimados (unidades de desviacion estandar)",
                                   "Desviacion estandar de los errores de forma reducida",
                                   "Proporcion de draws con rotacion aceptada en cada trimestre",
                                   "Diferencia de la respuesta acumulada de V entre fechas y probabilidad posterior de aumento",
                                   "Factores de ineficiencia y Geweke por bloque",
                                   "Factores de ineficiencia por parametro (un trimestre por ano)",
                                   "Respuesta acumulada de V (h = 4, 8) en cada especificacion",
                                   "Opciones usadas en esta corrida")),
  series_niveles = hf,
  series_var = data.frame(fecha = tr$fecha, dy = tr$dy, pi = tr$pi, dv = tr$dv, dm = tr$dm, pi_deflactor = tr$pi_def, pi_ipc = tr$pi_ipc),
  estadisticas_periodos = tab_periodos,
  raiz_unitaria = tab_ur,
  seleccion_rezagos = tab_lag,
  irf_largo = a_largo(q_resp, list(fecha = fe, respuesta = RESP, choque = CH, h = 0:H)),
  b0_largo = a_largo(q_B0, list(fecha = fe, variable = VARS, choque = CH)),
  fevd_velocidad = a_largo(lapply(q_fevd, function(a) a[, 3, ]), list(fecha = fe, choque = CH)),
  hd_velocidad_anual = data.frame(anio = anios, t(hd_med), observado_menos_deterministico = obs_med),
  shocks_estructurales = a_largo(q_e, list(fecha = fe, choque = CH)),
  volatilidad = do.call(rbind, lapply(1:3, function(i) {
    q <- resumir(sqrt(ext$S[, , i, i]), 2)
    data.frame(fecha = fe, variable = VARS[i], p16 = q$p16, p50 = q$p50, p84 = q$p84) })),
  aceptacion = data.frame(fecha = fe, tasa = id$aceptacion),
  comparacion_fechas = tab_comp,
  diagnostico_resumen = res_diag,
  diagnostico_detalle = tab_diag,
  robustez = tab_rob,
  configuracion = data.frame(parametro = names(cfg), valor = sapply(cfg, function(v) paste(v, collapse = ", ")))
)
names(hojas$hd_velocidad_anual)[2:4] <- etq_s
hojas$b0_tres_fechas <- hojas$b0_largo[hojas$b0_largo$fecha %in% fe[idx_sel], ]
for (r in 1:4) for (s in 1:3) hojas[[sprintf("3D_%s_%s_p50", etq_r[r], etq_s[s])]] <- matriz_3d(q_resp$p50[, r, s, ])
for (s in 1:3) {
  hojas[[sprintf("3D_V_%s_p16", etq_s[s])]] <- matriz_3d(q_resp$p16[, 3, s, ])
  hojas[[sprintf("3D_V_%s_p84", etq_s[s])]] <- matriz_3d(q_resp$p84[, 3, s, ])
}
writexl::write_xlsx(hojas, file.path(DIR, "resultados_tvp_svar_sv.xlsx"))

writeLines(c(
  "% Graficos 3D de la respuesta acumulada de la velocidad (lee el Excel generado en R)",
  "archivo = 'resultados_tvp_svar_sv.xlsx';",
  "shocks  = {'Oferta', 'Demanda', 'Tercero'};",
  "for k = 1:numel(shocks)",
  "    T = readtable(archivo, 'Sheet', ['3D_V_' shocks{k} '_p50']);",
  "    fecha = T.fecha;  Z = T{:, 2:end};  h = 0:size(Z, 2) - 1;",
  "    figure('Color', 'w', 'Position', [100 100 760 520]);",
  "    surf(h, fecha, Z, 'EdgeColor', [0.3 0.3 0.3], 'EdgeAlpha', 0.25);",
  "    xlabel('Horizonte (trimestres)'); ylabel('Fecha'); zlabel('Respuesta acumulada de la velocidad (%)');",
  "    title(['Velocidad ante un shock de ' shocks{k}]);",
  "    colormap(parula); colorbar; view(-35, 28); grid on; box on;",
  "    set(gca, 'FontName', 'Times New Roman', 'FontSize', 11);",
  "    exportgraphics(gcf, ['irf3d_velocidad_' shocks{k} '.pdf'], 'ContentType', 'vector');",
  "end"), file.path(DIR, "graficos_3d_matlab.m"))
writeLines(utils::capture.output(utils::sessionInfo()), file.path(DIR, "sessionInfo.txt"))
saveRDS(list(cfg = cfg, fe = fe, irf = id$irf, B0 = id$B0, fevd = id$fevd, hd = id$hd, resp = resp),
        file.path(DIR, "resultados_base.rds"))
cat("\nListo. Todo esta en la carpeta '", DIR, "'.\n", sep = "")
