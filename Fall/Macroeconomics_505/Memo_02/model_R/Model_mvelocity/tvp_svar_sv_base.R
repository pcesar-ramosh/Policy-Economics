## =============================================================================
##  TVP-SVAR-SV (Primiceri 2005) — VERSIÓN SIMPLE, solo restricciones de signo
##  Memo 2, Econ 505: velocidad del dinero en Bolivia
##
##  Pasos: 1) datos  2) estimación MCMC (bvarsv)  3) draws  4) identificación con signos
##         5) IRF que cambian en el tiempo (3D, cortes, 3 fechas)  6) matriz B0,t y volatilidad
##
##  Paquetes: install.packages(c("bvarsv", "readxl"))
##  Código escrito con ayuda de Claude (IA): decláralo en el memo si lo usas.
## =============================================================================

## ---------------------------------------------------------------------------
## 0. OPCIONES
## ---------------------------------------------------------------------------
RAPIDO        <- TRUE                      # TRUE para probar; FALSE para la versión final
ARCHIVO_DATOS <- "datos_trimestrales_empalmado.xlsx"
COL_M2        <- "m2_prom"                 # "m2_prom" (promedio) o "m2" (fin de trimestre)
P_LAGS        <- 2                         # rezagos
TAU           <- 40                        # muestra de entrenamiento (trimestres)
H             <- 12                        # horizonte de las IRF
H_SIGNOS      <- 1                         # signos en h = 0..H_SIGNOS
N_DRAWS_ID    <- 500                       # draws usados en la identificación
MAX_TRIES     <- 500                       # intentos de rotación por draw y trimestre
FECHAS_SEL    <- c(2005.00, 2015.00, 2025.25)
NREP  <- if (RAPIDO) 5000 else 20000
NBURN <- if (RAPIDO) 2000 else 5000

## RESTRICCIONES DE SIGNO (filas = variables, columnas = shocks; 1 = +, -1 = -, NA = libre)
##   Oferta:  dy+, pi-  |  Demanda: dy+, pi+  |  la respuesta de dv queda libre (es el resultado)
##   El tercer shock no se identifica: es el "residual" (lo que no es oferta ni demanda).
RESTR <- matrix(c( 1, -1, NA,     # Oferta
                   1,  1, NA),    # Demanda
                3, 2, dimnames = list(c("dy", "pi", "dv"), c("Oferta", "Demanda")))

set.seed(2026)
library(bvarsv)
DIR <- "salidas_simple"; dir.create(DIR, showWarnings = FALSE)
NOM_S <- c("Oferta", "Demanda", "Residual")

## ---------------------------------------------------------------------------
## 1. DATOS: crecimiento del PIB real, inflación del deflactor y crecimiento de la velocidad
## ---------------------------------------------------------------------------
d <- as.data.frame(readxl::read_excel(ARCHIVO_DATOS, sheet = "trimestral"))
d <- d[!is.na(d$pib_real) & !is.na(d$pib_nominal) & !is.na(d[[COL_M2]]), ]
d <- d[order(d$anio, d$trimestre), ]
fechas <- (d$anio + (d$trimestre - 1) / 4)[-1]
q <- d$trimestre[-1]

desest <- function(x, q) { m <- lm(x ~ factor(q)); as.numeric(residuals(m)) + mean(x) }
Y <- cbind(dy = desest(100 * diff(log(d$pib_real)), q),
           pi = desest(100 * diff(log(d$pib_nominal / d$pib_real)), q),
           dv = desest(100 * diff(log(d$pib_nominal / d[[COL_M2]])), q))
cat("Muestra:", min(fechas), "a", max(fechas), "-", nrow(Y), "trimestres\n")

png(file.path(DIR, "fig1_datos.png"), width = 1800, height = 1300, res = 200)
par(mfrow = c(2, 2), mar = c(3, 4, 2.5, 1))
plot(d$anio + (d$trimestre - 1) / 4, d$pib_nominal / d[[COL_M2]], type = "l", lwd = 2,
     main = "Velocidad de M2 (PIB nominal / M2)", xlab = "", ylab = "")
for (j in 1:3) { plot(fechas, Y[, j], type = "l", main = c("dy (% trim.)", "pi (% trim.)", "dv (% trim.)")[j],
                      xlab = "", ylab = ""); abline(h = 0, lty = 3) }
dev.off()

## ---------------------------------------------------------------------------
## 2. ESTIMACIÓN: Gibbs sampler de Primiceri (2005) con la corrección de Del Negro-Primiceri (2015)
## ---------------------------------------------------------------------------
cat("Estimando el TVP-VAR-SV...\n")
fit <- bvar.sv.tvp(Y, p = P_LAGS, tau = TAU, nf = 1, nrep = NREP, nburn = NBURN,
                   thinfac = 10, itprint = 2500, save.parameters = TRUE)

## ---------------------------------------------------------------------------
## 3. DRAWS: coeficientes B_l,t y covarianzas Omega_t de cada draw y trimestre
## ---------------------------------------------------------------------------
S11 <- parameter.draws(fit, type = "vcv", row = 1, col = 1)
nT  <- ncol(S11)
idx <- unique(round(seq(1, nrow(S11), length.out = min(N_DRAWS_ID, nrow(S11)))))
nd  <- length(idx)
fe  <- tail(fechas, nT)                              # trimestres estimados
A <- array(NA_real_, c(nd, nT, 3, 3, P_LAGS)); S <- array(NA_real_, c(nd, nT, 3, 3))
for (l in 1:P_LAGS) for (i in 1:3) for (j in 1:3)
  A[, , i, j, l] <- parameter.draws(fit, type = paste0("lag", l), row = i, col = j)[idx, , drop = FALSE]
for (i in 1:3) for (j in i:3) {
  x <- parameter.draws(fit, type = "vcv", row = i, col = j)[idx, , drop = FALSE]
  S[, , i, j] <- x; S[, , j, i] <- x
}

## ---------------------------------------------------------------------------
## 4. IDENTIFICACIÓN CON SIGNOS (Rubio-Ramírez, Waggoner y Zha 2010)
##    B0 = P Q, con P = Cholesky de Omega_t y Q ortogonal aleatoria (QR de una matriz normal)
## ---------------------------------------------------------------------------
coef_ma <- function(Al, H) {                      # Psi_h (respuestas de forma reducida)
  Psi <- array(0, c(3, 3, H + 1)); Psi[, , 1] <- diag(3)
  for (h in 1:H) for (l in 1:min(h, length(Al))) Psi[, , h + 1] <- Psi[, , h + 1] + Al[[l]] %*% Psi[, , h + 1 - l]
  Psi
}
cumple <- function(x, patron) all(is.na(patron) | sign(x) == patron)

identificar <- function(P, Psi) {
  for (k in 1:MAX_TRIES) {
    z <- qr(matrix(rnorm(9), 3, 3))
    Q <- qr.Q(z) %*% diag(sign(diag(qr.R(z))))     # rotación uniforme (Haar)
    B <- P %*% Q
    for (j in 1:3) if (B[1, j] < 0) B[, j] <- -B[, j]          # todas suben dy
    s <- which(B[2, ] < 0)[1]; dd <- which(B[2, ] > 0)[1]      # una baja pi (oferta), otra la sube (demanda)
    if (is.na(s) || is.na(dd)) next
    r <- setdiff(1:3, c(s, dd))
    B0 <- B[, c(s, dd, r)]
    if (B0[3, 3] > 0) B0[, 3] <- -B0[, 3]                     # residual normalizado: dv cae
    ok <- TRUE
    for (h in 0:H_SIGNOS) {
      Th <- Psi[, , h + 1] %*% B0
      if (!(cumple(Th[, 1], RESTR[, 1]) && cumple(Th[, 2], RESTR[, 2]))) { ok <- FALSE; break }
    }
    if (ok) return(B0)
  }
  NULL
}

cat("Identificando...\n")
irf <- array(NA_real_, c(nd, nT, 3, 3, H + 1))    # [draw, t, variable, shock, h], shocks normalizados
B0s <- array(NA_real_, c(nd, nT, 3, 3))           # impacto de un shock de 1 desviación estándar
for (dr in 1:nd) {
  if (dr %% 100 == 0) cat("  draw", dr, "de", nd, "\n")
  for (tt in 1:nT) {
    Psi <- coef_ma(lapply(1:P_LAGS, function(l) A[dr, tt, , , l]), H)
    P <- tryCatch(t(chol(S[dr, tt, , ])), error = function(e) NULL)
    if (is.null(P)) next
    B0 <- identificar(P, Psi); if (is.null(B0)) next
    B0s[dr, tt, , ] <- B0
    Bn <- B0 %*% diag(c(1 / B0[1, 1], 1 / B0[1, 2], 1 / abs(B0[3, 3])))   # oferta y demanda: +1 en dy
    for (h in 0:H) irf[dr, tt, , , h + 1] <- Psi[, , h + 1] %*% Bn
  }
}
cat("Tasa de aceptación:", round(100 * mean(!is.na(B0s[, , 1, 1])), 1), "%\n")

## ---------------------------------------------------------------------------
## 5. IRF QUE CAMBIAN EN EL TIEMPO
## ---------------------------------------------------------------------------
acum <- function(x) aperm(apply(x, c(1, 2), cumsum), c(2, 3, 1))   # [draw, t, h] acumulado en h
banda <- function(x, m, main) {
  qq <- apply(m, 2, quantile, probs = c(.16, .5, .84), na.rm = TRUE); ok <- !is.na(qq[2, ])
  plot(x[ok], qq[2, ok], type = "n", ylim = range(qq[, ok]), main = main, xlab = "", ylab = "", cex.main = 0.9)
  polygon(c(x[ok], rev(x[ok])), c(qq[1, ok], rev(qq[3, ok])), col = "grey85", border = NA)
  lines(x[ok], qq[2, ok], lwd = 2); abline(h = 0, lty = 3)
}

# 5a. Superficie 3D: respuesta acumulada de la velocidad (nivel de V)
png(file.path(DIR, "fig2_irf3d.png"), width = 2400, height = 1100, res = 200)
par(mfrow = c(1, 2), mar = c(1, 1, 3, 1))
for (s in 1:2) {
  z <- apply(acum(irf[, , 3, s, ]), c(2, 3), median, na.rm = TRUE)
  persp(fe, 0:H, z, theta = 40, phi = 25, expand = 0.6, col = "lightblue", border = "grey40",
        ticktype = "detailed", xlab = "Tiempo", ylab = "Horizonte", zlab = "Resp. acum. de v",
        main = paste("Velocidad ante un shock de", tolower(NOM_S[s])), cex.axis = 0.6, cex.lab = 0.8)
}
dev.off()

# 5b. Cortes: respuesta acumulada de v a 4 y 8 trimestres, con banda 16-84%
png(file.path(DIR, "fig3_cortes.png"), width = 2000, height = 1400, res = 200)
par(mfrow = c(2, 2), mar = c(3, 4, 2.5, 1))
for (s in 1:2) for (h in c(4, 8))
  banda(fe, acum(irf[, , 3, s, ])[, , h + 1], sprintf("v ante %s, acumulada a %d trim.", tolower(NOM_S[s]), h))
dev.off()

# 5c. IRF completas en 3 fechas (PIB, inflación, V y M2 = dy + pi - dv)
idx_sel <- sapply(FECHAS_SEL, function(f) which.min(abs(fe - f)))
etq <- function(f) sprintf("%dT%d", floor(f + 1e-6), round((f - floor(f + 1e-6)) * 4) + 1)
cols <- c("steelblue", "darkorange", "firebrick")
png(file.path(DIR, "fig4_irf_3fechas.png"), width = 2400, height = 2600, res = 200)
par(mfrow = c(4, 3), mar = c(3, 3.5, 2.5, 1))
for (r in 1:4) for (s in 1:3) {
  meds <- sapply(idx_sel, function(tt) {
    x <- irf[, tt, , s, ]
    m <- switch(r, t(apply(x[, 1, ], 1, cumsum)), x[, 2, ], t(apply(x[, 3, ], 1, cumsum)),
                t(apply(x[, 1, ] + x[, 2, ] - x[, 3, ], 1, cumsum)))
    apply(m, 2, median, na.rm = TRUE)
  })
  matplot(0:H, meds, type = "l", lty = 1, lwd = 2, col = cols, xlab = "", ylab = "", cex.main = 0.9,
          main = paste(c("PIB (nivel)", "Inflacion", "Velocidad (nivel)", "M2 (nivel)")[r], "-", NOM_S[s]))
  abline(h = 0, lty = 3)
  if (r == 1 && s == 1) legend("topright", etq(fe[idx_sel]), col = cols, lwd = 2, bty = "n", cex = 0.8)
}
dev.off()

## ---------------------------------------------------------------------------
## 6. MATRIZ DE IMPACTO B0,t EN 3 FECHAS Y VOLATILIDAD
## ---------------------------------------------------------------------------
for (tt in idx_sel) {
  x <- B0s[, tt, , ]
  f <- function(p) apply(x, c(2, 3), quantile, probs = p, na.rm = TRUE)
  tab <- matrix(sprintf("%6.2f [%5.2f, %5.2f]", f(.5), f(.16), f(.84)), 3, 3,
                dimnames = list(c("dy", "pi", "dv"), NOM_S))
  cat("\nB0,t (shock de 1 d.e.) en", etq(fe[tt]), "- mediana [16%, 84%]\n"); print(noquote(tab))
  write.csv(tab, file.path(DIR, paste0("tabla_B0_", etq(fe[tt]), ".csv")))
}

png(file.path(DIR, "fig5_volatilidad.png"), width = 2400, height = 800, res = 200)
par(mfrow = c(1, 3), mar = c(3, 4, 2.5, 1))
for (i in 1:3) banda(fe, sqrt(S[, , i, i]), paste("Desv. estandar de la forma reducida:", c("dy", "pi", "dv")[i]))
dev.off()

saveRDS(list(irf = irf, B0 = B0s, fechas = fe), file.path(DIR, "resultados_simple.rds"))
cat("\nListo. Resultados en la carpeta", DIR, "\n")
