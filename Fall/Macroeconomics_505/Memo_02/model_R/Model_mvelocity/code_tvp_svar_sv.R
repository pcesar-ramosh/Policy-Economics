## =============================================================================
##  TVP-SVAR con volatilidad estocástica (Primiceri 2005) — DEMO con datos sintéticos
##  Memo 2, Econ 505: velocidad del dinero en Bolivia (shocks de oferta y demanda)
##
##  Pasos del script:
##   0. Opciones
##   1. Datos: (A) sintéticos con parámetros "verdaderos" conocidos, o (B) tus datos
##   2. Gráfico de las series + prueba de raíz unitaria
##   3. Estimación TVP-VAR-SV con bvarsv
##   4. Extracción de los draws (coeficientes y covarianzas para cada trimestre)
##   5. Identificación: signos (oferta, demanda) + cero (demanda de dinero)
##   6. Resultados: matriz B0,t en 3 fechas, IRF en 3D, cortes en el tiempo,
##      IRF en 3 fechas, volatilidades, convergencia
##   7. Robustez: Cholesky de bvarsv, k_W más alto, muestra corta, bsvarSIGNs
##
##  Instalar una sola vez:
##   install.packages(c("bvarsv", "bsvarSIGNs", "plotly", "htmlwidgets", "readxl", "coda"))
##
##  Nota: código escrito con ayuda de Claude (IA). Si usas este código o su texto
##  en el memo, decláralo como pide la política del curso.
## =============================================================================

## ---------------------------------------------------------------------------
## 0. OPCIONES
## ---------------------------------------------------------------------------
RAPIDO            <- TRUE   # TRUE: pocas iteraciones para probar. FALSE: versión final del memo
USAR_SINTETICOS   <- TRUE   # FALSE cuando tengas tus datos (ver sección 1B)
ARCHIVO_DATOS     <- "datos_trimestrales.xlsx"
CORRER_ROBUSTEZ   <- FALSE  # re-estima el modelo 2 veces más (tarda)
CORRER_BSVARSIGNS <- TRUE   # chequeo con un VAR de coeficientes constantes

P_LAGS     <- 2       # rezagos del VAR
TAU        <- 40      # trimestres de la muestra de entrenamiento (prior); 40 = 1991-2000
H          <- 12      # horizonte de las IRF (trimestres)
H_SIGNOS   <- 1       # signos en h = 0..H_SIGNOS (0 = solo en el impacto)
N_DRAWS_ID <- 500     # draws del MCMC que se usan en la identificación
MAX_TRIES  <- 300     # intentos de rotación por draw y trimestre
K_W        <- 0.01    # prior de la volatilidad (Primiceri: 0.01). Robustez: 0.05
FECHAS_SEL <- c(2005.00, 2015.00, 2025.25)   # 2005T1, 2015T1, 2025T2

NREP  <- if (RAPIDO) 5000 else 20000
NBURN <- if (RAPIDO) 2000 else 5000

DIR <- "salidas"
dir.create(DIR, showWarnings = FALSE)
set.seed(2026)
library(bvarsv)

NOMBRES_V <- c("dy", "pi", "dv")
NOMBRES_S <- c("Oferta", "Demanda", "Dem. dinero")

## ---------------------------------------------------------------------------
## 1A. DATOS SINTÉTICOS (sabemos la verdad, así vemos si el modelo la recupera)
## ---------------------------------------------------------------------------
## Variables en % trimestral (diferencia de logaritmos x 100):
##   dy = crecimiento del PIB real, pi = inflación (deflactor), dv = crecimiento de la velocidad
## Shocks estructurales: oferta, demanda, demanda de dinero.
## Historia "verdadera" que inventamos:
##   - v responde a la DEMANDA con +0.3 antes de 2006, -0.1 en la bolivianización
##     y +0.9 en la crisis 2023-2026 (huida del boliviano).
##   - El shock de demanda de dinero no mueve y ni pi en el impacto (tipo de cambio fijo).
##   - Volatilidad que cambia: más shocks de demanda en 2008 y en 2023-2026; COVID en 2020T2.
simular_datos <- function() {
  T0 <- 142
  fechas <- seq(1991, by = 0.25, length.out = T0)              # 1991T1 ... 2026T2
  L <- function(x, centro, vel) 1 / (1 + exp(-vel * (x - centro)))
  M <- 3
  # (a) medias que cambian en el tiempo
  mu <- cbind(
    dy = 1.0 - 1.2 * L(fechas, 2024.75, 5),
    pi = 0.9 + 1.2 * exp(-(fechas - 1991) / 2.5) + 0.6 * exp(-((fechas - 2008.5)^2) / 0.3) +
      3.5 * L(fechas, 2024.75, 5) - 2.5 * L(fechas, 2026, 8),
    dv = -0.6 - 2.0 * L(fechas, 2006, 3) + 4.0 * L(fechas, 2023, 4))
  # (b) dinámica: VAR(1) constante (matrix() se llena por columnas)
  A1 <- matrix(c(0.3, 0.1, 0.0,
                 0.0, 0.5, 0.2,
                 0.0, 0.0, 0.3), M, M)
  # (c) matriz de impacto VERDADERA (filas = variables, columnas = shocks)
  b_vd <- 0.3 - 0.4 * L(fechas, 2006, 3) + 1.0 * L(fechas, 2023, 4)
  B0 <- array(0, c(M, M, T0))
  for (tt in 1:T0) {
    B0[, , tt] <- matrix(c( 0.8, -0.5, -0.3,       # oferta:  y+, pi-, v-
                            0.6,  0.6, b_vd[tt],   # demanda: y+, pi+, v cambia en el tiempo
                            0.0,  0.0, -1.0),      # demanda de dinero: 0, 0, v-
                         M, M)
  }
  # (d) volatilidad estocástica de los shocks estructurales
  sig <- cbind(s = 0.6 * exp(cumsum(rnorm(T0, 0, 0.04))),
               d = 0.5 * (1 + 0.8 * exp(-((fechas - 2008.5)^2) / 0.5) + 1.4 * L(fechas, 2023.5, 4)),
               m = 0.8 * (1 + 0.4 * L(fechas, 2006, 3) - 0.3 * L(fechas, 2015, 2)))
  # (e) shocks; COVID = shock de oferta enorme en 2020T2 y rebote en 2020T3
  eps <- matrix(rnorm(T0 * M), T0, M)
  eps[which.min(abs(fechas - 2020.25)), 1] <- -15
  eps[which.min(abs(fechas - 2020.50)), 1] <-   9
  # (f) simulación
  Y <- matrix(NA_real_, T0, M, dimnames = list(NULL, NOMBRES_V))
  Y[1, ] <- mu[1, ]
  for (tt in 2:T0) {
    u <- B0[, , tt] %*% (sig[tt, ] * eps[tt, ])
    Y[tt, ] <- as.numeric(mu[tt, ] + A1 %*% (Y[tt - 1, ] - mu[tt - 1, ]) + u)
  }
  list(Y = Y, fechas = fechas, verdad = list(A = list(A1), B0 = B0, sig = sig))
}

## ---------------------------------------------------------------------------
## 1B. TUS DATOS REALES (plantilla; se usa con USAR_SINTETICOS <- FALSE)
## ---------------------------------------------------------------------------
## Excel TRIMESTRAL con columnas: anio, trimestre, pib_real, pib_nominal, m2
##  - pib_real y pib_nominal ya empalmados (base 1990 -> base 2017) con empalmar()
##  - m2: promedio trimestral de los saldos mensuales (mensual_a_trimestral())
mensual_a_trimestral <- function(valores, anio, mes) {
  trimestre <- (mes - 1) %/% 3 + 1
  agg <- aggregate(valores, by = list(anio = anio, trimestre = trimestre), FUN = mean)
  agg[order(agg$anio, agg$trimestre), ]
}
empalmar <- function(vieja, nueva) {
  # vieja y nueva alineadas en las mismas fechas (NA donde no hay dato).
  # Usa los niveles de 'nueva' y lleva la serie hacia atrás con las tasas de 'vieja'.
  out <- nueva
  primero <- which(!is.na(nueva))[1]
  if (primero > 1) for (tt in (primero - 1):1) out[tt] <- out[tt + 1] * vieja[tt] / vieja[tt + 1]
  out
}
desestacionalizar <- function(x, trimestre) {
  # Ajuste simple con dummies trimestrales (lineal, así que mantiene dv = dy + pi - dm2).
  # Alternativa: X-13 con el paquete 'seasonal' sobre los niveles.
  m <- lm(x ~ factor(trimestre), na.action = na.exclude)
  as.numeric(residuals(m)) + mean(x, na.rm = TRUE)
}
cargar_datos_reales <- function(archivo) {
  d <- as.data.frame(readxl::read_excel(archivo))
  d <- d[order(d$anio, d$trimestre), ]
  fechas <- d$anio + (d$trimestre - 1) / 4
  ly <- log(d$pib_real); lpy <- log(d$pib_nominal); lm2 <- log(d$m2)
  q  <- d$trimestre[-1]
  dy   <- desestacionalizar(100 * diff(ly), q)
  infl <- desestacionalizar(100 * diff(lpy - ly), q)    # inflación del deflactor
  dv   <- desestacionalizar(100 * diff(lpy - lm2), q)   # crecimiento de la velocidad
  Y <- cbind(dy = dy, pi = infl, dv = dv)
  list(Y = Y, fechas = fechas[-1], verdad = NULL)
}

datos  <- if (USAR_SINTETICOS) simular_datos() else cargar_datos_reales(ARCHIVO_DATOS)
Y      <- datos$Y
fechas <- datos$fechas
verdad <- datos$verdad

## ---------------------------------------------------------------------------
## 2. GRÁFICO DE LAS SERIES Y RAÍZ UNITARIA
## ---------------------------------------------------------------------------
png(file.path(DIR, "fig1_datos.png"), width = 1800, height = 1300, res = 200)
par(mfrow = c(2, 2), mar = c(3, 4, 2.5, 1))
V <- 4.77 * exp(cumsum(Y[, "dv"]) / 100)   # con datos reales usa tu serie de V en niveles
plot(fechas, V, type = "l", lwd = 2, main = "Velocidad de M2 (nivel)", xlab = "", ylab = "PIB nominal / M2")
plot(fechas, Y[, "dy"], type = "l", main = "Crecimiento del PIB real (% trim.)", xlab = "", ylab = "%"); abline(h = 0, lty = 3)
plot(fechas, Y[, "pi"], type = "l", main = "Inflacion (% trim.)", xlab = "", ylab = "%"); abline(h = 0, lty = 3)
plot(fechas, Y[, "dv"], type = "l", main = "Crecimiento de la velocidad (% trim.)", xlab = "", ylab = "%"); abline(h = 0, lty = 3)
dev.off()

cat("\nPrueba de Phillips-Perron (H0: raiz unitaria):\n")
for (j in colnames(Y)) cat(sprintf("  %-3s p-valor = %.3f\n", j, PP.test(Y[, j])$p.value))

## ---------------------------------------------------------------------------
## 3-5. FUNCIONES: estimación, extracción e identificación
## ---------------------------------------------------------------------------
estimar_tvp <- function(Y, k_W) {
  bvar.sv.tvp(Y, p = P_LAGS, tau = TAU, nf = 1, nrep = NREP, nburn = NBURN,
              thinfac = 10, itprint = 2500, save.parameters = TRUE, k_W = k_W)
}

# Saca de bvarsv los coeficientes A_l,t y la covarianza Sigma_t de cada draw y trimestre
extraer_draws <- function(fit, M, p, n_usar) {
  S11 <- parameter.draws(fit, type = "vcv", row = 1, col = 1)   # [draws, tiempo]
  n_total <- nrow(S11); nT <- ncol(S11)
  idx <- unique(round(seq(1, n_total, length.out = min(n_usar, n_total))))
  nd <- length(idx)
  A_d <- array(NA_real_, c(nd, nT, M, M, p))
  S_d <- array(NA_real_, c(nd, nT, M, M))
  for (l in 1:p) for (i in 1:M) for (j in 1:M) {
    A_d[, , i, j, l] <- parameter.draws(fit, type = paste0("lag", l), row = i, col = j)[idx, , drop = FALSE]
  }
  for (i in 1:M) for (j in i:M) {
    x <- parameter.draws(fit, type = "vcv", row = i, col = j)[idx, , drop = FALSE]
    S_d[, , i, j] <- x
    S_d[, , j, i] <- x
  }
  list(A = A_d, S = S_d, nT = nT, n_total = n_total)
}

# Coeficientes de medias móviles: Psi_h (respuestas de forma reducida)
coef_ma <- function(A_list, H) {
  M <- nrow(A_list[[1]]); p <- length(A_list)
  Psi <- array(0, c(M, M, H + 1))
  Psi[, , 1] <- diag(M)
  for (h in 1:H) for (l in 1:min(h, p)) {
    Psi[, , h + 1] <- Psi[, , h + 1] + A_list[[l]] %*% Psi[, , h + 1 - l]
  }
  Psi
}

# IDENTIFICACIÓN: B0 = P %*% Q(w), con P = Cholesky (orden dy, pi, dv)
#  - Solo se rotan las columnas 1-2, así la columna 3 conserva los ceros de Cholesky:
#    shock de demanda de dinero = 0 en dy y pi en el impacto (restricción de cero).
#  - Oferta: dy+, pi-.  Demanda: dy+, pi+.  (en h = 0..H_SIGNOS)
#  - Demanda de dinero normalizada para que v caiga.
rotar_y_verificar <- function(P, Psi, h_signos, max_tries) {
  for (k in 1:max_tries) {
    w <- runif(1, 0, 2 * pi)
    Q <- diag(3)
    Q[1:2, 1:2] <- matrix(c(cos(w), sin(w), -sin(w), cos(w)), 2, 2)
    B0 <- P %*% Q
    for (j in 1:2) if (B0[1, j] < 0) B0[, j] <- -B0[, j]     # ambos shocks suben y
    if (sign(B0[2, 1]) == sign(B0[2, 2])) next                # hace falta un pi- y un pi+
    if (B0[2, 1] > 0) B0[, 1:2] <- B0[, 2:1]                  # col 1 = oferta, col 2 = demanda
    if (B0[3, 3] > 0) B0[, 3] <- -B0[, 3]                     # demanda de dinero: v cae
    ok <- TRUE
    if (h_signos > 0) for (h in 1:h_signos) {
      Th <- Psi[, , h + 1] %*% B0
      if (!(Th[1, 1] > 0 && Th[2, 1] < 0 && Th[1, 2] > 0 && Th[2, 2] > 0)) { ok <- FALSE; break }
    }
    if (ok) return(B0)
  }
  NULL
}

# Normalización para comparar en el tiempo (con volatilidad estocástica el tamaño
# de "1 desviación estándar" cambia cada trimestre):
#  oferta y demanda: +1 punto en dy en el impacto; demanda de dinero: -1 punto en dv
normalizar <- function(B0) {
  B0[, 1] <- B0[, 1] / B0[1, 1]
  B0[, 2] <- B0[, 2] / B0[1, 2]
  B0[, 3] <- B0[, 3] / abs(B0[3, 3])
  B0
}

identificar_todo <- function(A_d, S_d, H, h_signos, max_tries) {
  nd <- dim(A_d)[1]; nT <- dim(A_d)[2]; M <- dim(A_d)[3]; p <- dim(A_d)[5]
  irf <- array(NA_real_, c(nd, nT, M, M, H + 1))   # IRF normalizadas [draw, t, variable, shock, h]
  B0s <- array(NA_real_, c(nd, nT, M, M))          # matriz de impacto, shock de 1 d.e.
  for (d in 1:nd) {
    if (d %% 100 == 0) cat("   draw", d, "de", nd, "\n")
    for (tt in 1:nT) {
      A_list <- lapply(1:p, function(l) A_d[d, tt, , , l])
      Psi <- coef_ma(A_list, H)
      P <- tryCatch(t(chol(S_d[d, tt, , ])), error = function(e) NULL)
      if (is.null(P)) next
      B0 <- rotar_y_verificar(P, Psi, h_signos, max_tries)
      if (is.null(B0)) next
      B0s[d, tt, , ] <- B0
      B0n <- normalizar(B0)
      for (h in 0:H) irf[d, tt, , , h + 1] <- Psi[, , h + 1] %*% B0n
    }
  }
  list(irf = irf, B0 = B0s, aceptacion = mean(!is.na(B0s[, , 1, 1])))
}

correr_modelo <- function(Y, fechas, k_W = K_W) {
  cat("\n>> Estimando TVP-VAR-SV (k_W =", k_W, ", T =", nrow(Y), ")...\n")
  t0 <- Sys.time()
  fit <- estimar_tvp(Y, k_W)
  cat("   listo en", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")
  ext <- extraer_draws(fit, ncol(Y), P_LAGS, N_DRAWS_ID)
  fechas_est <- tail(fechas, ext$nT)     # el modelo cubre los ultimos nT trimestres
  cat("   trimestres estimados:", ext$nT, "de", nrow(Y), "| draws guardados:", ext$n_total, "\n")
  cat(">> Identificando (", dim(ext$A)[1], "draws x", ext$nT, "trimestres)...\n")
  res <- identificar_todo(ext$A, ext$S, H, H_SIGNOS, MAX_TRIES)
  cat("   tasa de aceptacion:", round(100 * res$aceptacion, 1), "%\n")
  list(fit = fit, ext = ext, res = res, fechas_est = fechas_est)
}

## ---------------------------------------------------------------------------
## Funciones auxiliares para resultados
## ---------------------------------------------------------------------------
acumular <- function(x) aperm(apply(x, c(1, 2), cumsum), c(2, 3, 1))  # [draws, t, h] -> suma en h

banda <- function(x, draws_mat, main, ylab = "", verdad_linea = NULL) {
  q <- apply(draws_mat, 2, quantile, probs = c(0.16, 0.5, 0.84), na.rm = TRUE)
  ok <- !is.na(q[2, ])
  plot(x[ok], q[2, ok], type = "n", ylim = range(q[, ok], verdad_linea, na.rm = TRUE),
       main = main, xlab = "", ylab = ylab, cex.main = 0.9)
  polygon(c(x[ok], rev(x[ok])), c(q[1, ok], rev(q[3, ok])), col = "grey85", border = NA)
  lines(x[ok], q[2, ok], lwd = 2)
  if (!is.null(verdad_linea)) lines(x, verdad_linea, col = "red", lty = 2, lwd = 1.5)
  abline(h = 0, lty = 3)
}

etiqueta_trim <- function(f) sprintf("%dT%d", floor(f + 1e-6), round((f - floor(f + 1e-6)) * 4) + 1)

irf_verdadera <- function(verdad, H) {   # solo para datos sintéticos
  T0 <- dim(verdad$B0)[3]
  out <- array(NA_real_, c(T0, 3, 3, H + 1))
  Psi <- coef_ma(verdad$A, H)
  for (tt in 1:T0) {
    B0n <- normalizar(verdad$B0[, , tt])
    for (h in 0:H) out[tt, , , h + 1] <- Psi[, , h + 1] %*% B0n
  }
  out
}

## ---------------------------------------------------------------------------
## 3-5. CORRER EL MODELO BASE
## ---------------------------------------------------------------------------
base <- correr_modelo(Y, fechas)
fe   <- base$fechas_est
nT   <- base$ext$nT

# chequeo de que la extracción está bien alineada
bp <- base$fit$Beta.postmean
cat(sprintf("Chequeo: A1[1,1] ultimo trimestre = %.3f (draws) vs %.3f (Beta.postmean)\n",
            mean(base$ext$A[, nT, 1, 1, 1]), bp[1, 2, dim(bp)[3]]))

if (!is.null(verdad)) {
  irf_v <- irf_verdadera(verdad, H)
  idx_v <- match(round(fe, 2), round(fechas, 2))
}

## ---------------------------------------------------------------------------
## 6a. MATRIZ DE IDENTIFICACIÓN B0,t EN 3 FECHAS
## ---------------------------------------------------------------------------
for (f in FECHAS_SEL) {
  tt <- which.min(abs(fe - f))
  x  <- base$res$B0[, tt, , ]                                   # [draws, variable, shock]
  med <- apply(x, c(2, 3), median, na.rm = TRUE)
  lo  <- apply(x, c(2, 3), quantile, probs = 0.16, na.rm = TRUE)
  hi  <- apply(x, c(2, 3), quantile, probs = 0.84, na.rm = TRUE)
  tab <- matrix(sprintf("%6.2f [%5.2f, %5.2f]", med, lo, hi), 3, 3,
                dimnames = list(NOMBRES_V, NOMBRES_S))
  et <- etiqueta_trim(fe[tt])
  cat("\nMatriz de impacto B0,t (shock de 1 d.e.) en", et, "- mediana [16%, 84%]\n")
  print(noquote(tab))
  write.csv(tab, file.path(DIR, paste0("tabla_B0_", et, ".csv")))
  if (!is.null(verdad)) {
    tv <- idx_v[tt]
    cat("  Verdadera (datos sinteticos):\n")
    print(round(verdad$B0[, , tv] %*% diag(verdad$sig[tv, ]), 2))
  }
}

## ---------------------------------------------------------------------------
## 6b. IRF EN 3D: respuesta acumulada de la velocidad (nivel de V)
## ---------------------------------------------------------------------------
superficie_v <- function(res, choque) {
  cum <- acumular(res$irf[, , 3, choque, ])          # [draws, t, h]
  apply(cum, c(2, 3), median, na.rm = TRUE)           # [t, h]
}
png(file.path(DIR, "fig2_irf3d.png"), width = 2400, height = 1100, res = 200)
par(mfrow = c(1, 2), mar = c(1, 1, 3, 1))
for (s in 1:2) {
  persp(x = fe, y = 0:H, z = superficie_v(base$res, s), theta = 40, phi = 25, expand = 0.6,
        col = "lightblue", border = "grey40", ticktype = "detailed",
        xlab = "Tiempo", ylab = "Horizonte", zlab = "Resp. acum. de v",
        main = paste("Velocidad ante un shock de", c("oferta", "demanda")[s]),
        cex.axis = 0.6, cex.lab = 0.8)
}
dev.off()

# versión interactiva para la presentación (se gira con el mouse)
if (requireNamespace("plotly", quietly = TRUE) && requireNamespace("htmlwidgets", quietly = TRUE)) {
  fig <- plotly::plot_ly(x = 0:H, y = fe, z = superficie_v(base$res, 2), type = "surface")
  fig <- plotly::layout(fig, title = "Velocidad ante un shock de demanda",
                        scene = list(xaxis = list(title = "Horizonte"),
                                     yaxis = list(title = "Tiempo"),
                                     zaxis = list(title = "Resp. acum. de v")))
  htmlwidgets::saveWidget(fig, file.path(DIR, "irf3d_demanda.html"), selfcontained = FALSE)
}

## ---------------------------------------------------------------------------
## 6c. CORTES EN EL TIEMPO: respuesta acumulada de v a 4 y 8 trimestres, con bandas
## ---------------------------------------------------------------------------
png(file.path(DIR, "fig3_cortes.png"), width = 2000, height = 1400, res = 200)
par(mfrow = c(2, 2), mar = c(3, 4, 2.5, 1))
for (s in 1:2) for (h in c(4, 8)) {
  cum <- acumular(base$res$irf[, , 3, s, ])[, , h + 1]       # [draws, t]
  vl <- if (!is.null(verdad)) sapply(idx_v, function(i) sum(irf_v[i, 3, s, 1:(h + 1)])) else NULL
  banda(fe, cum, main = sprintf("v ante shock de %s, acumulada a %d trimestres", c("oferta", "demanda")[s], h),
        verdad_linea = vl)
}
dev.off()

## ---------------------------------------------------------------------------
## 6d. IRF COMPLETAS EN 3 FECHAS (PIB, inflación, V y M2 implícito)
## ---------------------------------------------------------------------------
## M2 sale de la identidad: dm2 = dy + pi - dv (exacta si pi es la inflación del deflactor)
respuestas <- function(res, tt, s) {
  x  <- res$irf[, tt, , s, ]                         # [draws, variable, h]
  cs <- function(m) t(apply(m, 1, cumsum))
  list(cs(x[, 1, ]), x[, 2, ], cs(x[, 3, ]), cs(x[, 1, ] + x[, 2, ] - x[, 3, ]))
}
idx_sel <- sapply(FECHAS_SEL, function(f) which.min(abs(fe - f)))
cols <- c("steelblue", "darkorange", "firebrick")
nombres_r <- c("PIB (nivel)", "Inflacion", "Velocidad (nivel)", "M2 (nivel)")
png(file.path(DIR, "fig4_irf_3fechas.png"), width = 2400, height = 2600, res = 200)
par(mfrow = c(4, 3), mar = c(3, 3.5, 2.5, 1))
for (r in 1:4) for (s in 1:3) {
  rs   <- lapply(idx_sel, function(tt) respuestas(base$res, tt, s)[[r]])
  meds <- sapply(rs, function(m) apply(m, 2, median, na.rm = TRUE))           # [H+1, 3]
  bnd  <- apply(rs[[3]], 2, quantile, probs = c(0.16, 0.84), na.rm = TRUE)   # banda de la ultima fecha
  plot(0:H, meds[, 1], type = "n", ylim = range(meds, bnd, na.rm = TRUE),
       main = paste(nombres_r[r], "-", NOMBRES_S[s]), xlab = "", ylab = "", cex.main = 0.9)
  polygon(c(0:H, H:0), c(bnd[1, ], rev(bnd[2, ])), col = adjustcolor(cols[3], 0.15), border = NA)
  for (k in 1:3) lines(0:H, meds[, k], col = cols[k], lwd = 2)
  abline(h = 0, lty = 3)
  if (r == 1 && s == 1) legend("topright", legend = etiqueta_trim(fe[idx_sel]), col = cols, lwd = 2, bty = "n", cex = 0.8)
}
dev.off()

## ---------------------------------------------------------------------------
## 6e. VOLATILIDADES: forma reducida y tamaño de cada shock estructural
## ---------------------------------------------------------------------------
png(file.path(DIR, "fig5_volatilidad.png"), width = 2400, height = 1400, res = 200)
par(mfrow = c(2, 3), mar = c(3, 4, 2.5, 1))
for (i in 1:3) {
  vl <- NULL
  if (!is.null(verdad)) vl <- sapply(idx_v, function(tv) {
    B <- verdad$B0[, , tv] %*% diag(verdad$sig[tv, ]); sqrt(sum(B[i, ]^2)) })
  banda(fe, sqrt(base$ext$S[, , i, i]), main = paste("Desv. estandar (forma reducida):", NOMBRES_V[i]),
        verdad_linea = vl)
}
tam <- list(base$res$B0[, , 1, 1], base$res$B0[, , 1, 2], -base$res$B0[, , 3, 3])
tam_v <- if (!is.null(verdad)) list(0.8 * verdad$sig[, 1], 0.6 * verdad$sig[, 2], 1.0 * verdad$sig[, 3]) else NULL
for (k in 1:3) {
  vl <- if (!is.null(verdad)) tam_v[[k]][idx_v] else NULL
  banda(fe, tam[[k]], main = paste("Tamano del shock:", c("oferta (en dy)", "demanda (en dy)", "dem. dinero (en dv)")[k]),
        verdad_linea = vl)
}
dev.off()

## ---------------------------------------------------------------------------
## 6f. CONVERGENCIA DEL MCMC (traza y autocorrelación de un parámetro)
## ---------------------------------------------------------------------------
x_conv <- parameter.draws(base$fit, type = "vcv", row = 2, col = 2)[, nT]
png(file.path(DIR, "fig6_convergencia.png"), width = 2000, height = 900, res = 200)
par(mfrow = c(1, 2))
plot(x_conv, type = "l", main = "Traza: varianza de pi (ultimo trimestre)", xlab = "draw", ylab = "")
acf(x_conv, main = "Autocorrelacion de los draws")
dev.off()
if (requireNamespace("coda", quietly = TRUE)) {
  cat("Tamano efectivo de muestra de ese parametro:", round(coda::effectiveSize(x_conv)), "\n")
}

## ---------------------------------------------------------------------------
## 7a. ROBUSTEZ: nuestro shock de demanda de dinero = 3er shock de Cholesky de bvarsv
## ---------------------------------------------------------------------------
ir_chol <- impulse.responses(base$fit, impulse.variable = 3, response.variable = 3,
                             t = NULL, nhor = H, scenario = 2, draw.plot = FALSE)
cat(sprintf("\nChequeo Cholesky (ultimo trimestre): impacto de v en v = %.3f | nuestro shock (con signo cambiado) = %.3f\n",
            median(ir_chol$contemporaneous), median(-base$res$B0[, nT, 3, 3], na.rm = TRUE)))

## ---------------------------------------------------------------------------
## 7b-c. ROBUSTEZ: k_W más alto y muestra hasta 2025T4
## ---------------------------------------------------------------------------
if (CORRER_ROBUSTEZ) {
  rob_kw    <- correr_modelo(Y, fechas, k_W = 0.05)
  corte     <- fechas <= 2025.75
  rob_corta <- correr_modelo(Y[corte, ], fechas[corte])
  med_cum_v <- function(m, s, h) apply(acumular(m$res$irf[, , 3, s, ])[, , h + 1], 2, median, na.rm = TRUE)
  png(file.path(DIR, "fig7_robustez.png"), width = 2200, height = 1000, res = 200)
  par(mfrow = c(1, 2), mar = c(3, 4, 2.5, 1))
  for (s in 1:2) {
    yb <- med_cum_v(base, s, 8); yk <- med_cum_v(rob_kw, s, 8); yc <- med_cum_v(rob_corta, s, 8)
    plot(fe, yb, type = "l", lwd = 2, ylim = range(yb, yk, yc, na.rm = TRUE),
         main = sprintf("v ante %s (acum. 8 trim.)", c("oferta", "demanda")[s]), xlab = "", ylab = "")
    lines(rob_kw$fechas_est, yk, col = "darkorange", lwd = 2)
    lines(rob_corta$fechas_est, yc, col = "steelblue", lwd = 2, lty = 2)
    abline(h = 0, lty = 3)
    legend("topleft", c("Base", "k_W = 0.05", "Hasta 2025T4"), col = c("black", "darkorange", "steelblue"),
           lty = c(1, 1, 2), lwd = 2, bty = "n", cex = 0.8)
  }
  dev.off()
}

## ---------------------------------------------------------------------------
## 7d. ROBUSTEZ: bsvarSIGNs (coeficientes constantes, misma identificación)
## ---------------------------------------------------------------------------
if (CORRER_BSVARSIGNS) {
  if (!requireNamespace("bsvarSIGNs", quietly = TRUE)) {
    cat("Para este chequeo: install.packages('bsvarSIGNs')\n")
  } else {
    library(bsvarSIGNs)
    # Arias, Rubio-Ramirez y Waggoner (2018): el shock j admite como maximo N - j ceros.
    # Por eso el shock con 2 ceros (demanda de dinero) va PRIMERO aqui.
    sign_irf <- array(NA, dim = c(3, 3, H_SIGNOS + 1))   # filas = variables, columnas = shocks
    sign_irf[1:2, 1, 1] <- 0; sign_irf[3, 1, 1] <- -1    # shock 1: demanda de dinero (cero + signo)
    sign_irf[1, 2, ] <-  1; sign_irf[2, 2, ] <- -1       # shock 2: oferta
    sign_irf[1, 3, ] <-  1; sign_irf[2, 3, ] <-  1       # shock 3: demanda
    spec_s <- specify_bsvarSIGN$new(Y, p = P_LAGS, sign_irf = sign_irf)
    post_s <- estimate(spec_s, S = if (RAPIDO) 1000 else 5000)
    irf_s  <- compute_impulse_responses(post_s, horizon = H)
    impacto <- apply(irf_s[, , 1, ], c(1, 2), median)[, c(2, 3, 1)]   # reordena: oferta, demanda, dem. dinero
    dimnames(impacto) <- list(NOMBRES_V, NOMBRES_S)
    cat("\nbsvarSIGNs (toda la muestra, coef. constantes) - impacto mediano, shock de 1 d.e.:\n")
    print(round(impacto, 2))
    png(file.path(DIR, "fig8_bsvarsigns.png"), width = 2000, height = 1600, res = 200)
    print(plot(irf_s))
    dev.off()
  }
}

saveRDS(list(res = base$res, fechas_est = fe), file.path(DIR, "resultados_base.rds"))
cat("\nListo. Figuras y tablas en la carpeta '", DIR, "'.\n", sep = "")
