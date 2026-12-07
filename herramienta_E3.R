# =============================================================================
# Examen E3 - Parte B: herramienta de riesgo (Programación en Finanzas, FIN443)
# Autora: Josefa Matus Zumarán
#
# Uso:   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Ej.:   Rscript herramienta_E3.R ../base_E3 21724656-3 salida
#
# Une las piezas de los desafíos 4, 5 y 6 en un solo comando:
#   datos crudos -> retornos (D4) -> riesgo y backtest (D4) -> cobertura y tasas (D5)
#   -> habilidad o suerte y modelos de volatilidad (D6)
# Escribe <carpeta_salida>/resultados_E3.csv (metrica,valor: 30 métricas) y, además,
# resultados_D4.csv, resultados_D5.csv, resultados_D6.csv, calidad_datos.csv y backtest_D4.csv.
# No modifica la carpeta de datos ni usa rutas fijas.
# Cada cifra del contrato se calcula en UNA línea que empieza con su nombre (p. ej. "BS_PUT <-").
# =============================================================================
t_inicio <- Sys.time()
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3)
  stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
DATOS  <- normalizePath(args[1], mustWork = TRUE)
RUT    <- trimws(args[2])
SALIDA <- args[3]
dir.create(SALIDA, recursive = TRUE, showWarnings = FALSE)
arch <- function(nombre) file.path(DATOS, nombre)          # archivo de la carpeta de datos
sal  <- function(nombre) file.path(SALIDA, nombre)         # archivo de la carpeta de salida

if (!requireNamespace("data.table", quietly = TRUE))
  install.packages("data.table", repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(library(data.table))
paso <- function(txt) cat(sprintf("[%5.0f s] %s\n", as.numeric(difftime(Sys.time(), t_inicio, units = "secs")), txt))

# =============================================================================
# 0. CARTERA DEL RUT
# =============================================================================
# El RUT se compara sin puntos, sin espacios y con la K en mayúscula: "21.724.656-3" = "21724656-3"
limpia_rut <- function(x) toupper(gsub("[^0-9kK-]", "", x))
carteras <- fread(arch("carteras_E3.csv"), colClasses = "character")
cart <- carteras[limpia_rut(rut) == limpia_rut(RUT), .(id = trimws(id), peso = as.numeric(peso))]
if (nrow(cart) == 0) stop("El RUT ", RUT, " no está en carteras_E3.csv")
paso(sprintf("Cartera de %s: %d emisores, pesos suman %.4f", RUT, nrow(cart), sum(cart$peso)))

# =============================================================================
# 1. LECTOR DE DATOS CRUDOS (reglas 1 a 8 del D4)
# =============================================================================
fecha_rapida <- function(x, formato) { u <- unique(x); as.IDate(u, format = formato)[match(x, u)] }

maestro <- fread(arch("maestro_emisores.csv"), colClasses = "character", na.strings = "")
maestro[, `:=`(desde = as.IDate(desde), hasta = as.IDate(hasta))]
scl <- fread(arch("precios_SCL.csv"), sep = ";", dec = ",", na.strings = "",
             colClasses = c("character", "character", "numeric", "numeric", "integer"))
scl[, fecha := fecha_rapida(fecha, "%d/%m/%Y")]
nyc <- fread(arch("precios_NYC.csv"), sep = ",", na.strings = "",
             colClasses = c("character", "character", "numeric", "numeric", "integer"))
setnames(nyc, c("fecha", "ticker", "cierre", "volumen", "version"))
nyc[, fecha := fecha_rapida(fecha, "%Y-%m-%d")]
tc <- fread(arch("tipo_cambio.csv"), sep = ";", dec = ",", colClasses = c("character", "numeric"))
tc[, fecha := as.IDate(fecha, format = "%d-%m-%Y")]
eventos <- fread(arch("eventos_corporativos.csv"), na.strings = "",
                 colClasses = c("character", "character", "character", "numeric"))
eventos[, `:=`(fecha = as.IDate(fecha), tipo = toupper(trimws(tipo)))]
salidas <- fread(arch("salidas_de_bolsa.csv"), sep = ";", dec = ",", na.strings = "",
                 colClasses = c("character", "character", "character", "numeric"))
salidas[, ultimo_dia := as.IDate(ultimo_dia)]
FILAS_SCL <- nrow(scl)
FILAS_NYC <- nrow(nyc)
paso("Datos leídos")

# Regla 1: días hábiles del fondo = todas las fechas de SCL o NYC
scl[, bolsa := "SCL"]; nyc[, bolsa := "NYC"]
precios <- rbind(scl, nyc); precios[, volumen := NULL]
rm(scl, nyc); invisible(gc())
dias <- sort(unique(precios$fecha))
DIAS_FONDO <- length(dias)

# Regla 2: filas corregidas -> vale la version más alta del par fecha-ticker
PARES_DUPLICADOS <- sum(duplicated(precios, by = c("fecha", "ticker")))
setorder(precios, ticker, fecha, -version)
precios <- unique(precios, by = c("fecha", "ticker"))

# Regla 3: ticker -> id vigente en esa fecha (desde <= fecha <= hasta); también para los eventos
precios[maestro, on = .(ticker, fecha >= desde, fecha <= hasta), id := i.id]
eventos[maestro, on = .(ticker, fecha >= desde, fecha <= hasta), id := i.id]
FILAS_SIN_EMISOR <- sum(is.na(precios$id))
precios <- precios[!is.na(id)]                       # un ticker sin emisor vigente no es parte del panel
EMISORES_CON_CAMBIO_TICKER <- maestro[, uniqueN(ticker), by = id][V1 > 1, .N]

# Regla 4: salidas de bolsa -> las filas posteriores a ultimo_dia no cuentan
precios[salidas, on = "id", ultimo_dia := i.ultimo_dia]
post <- !is.na(precios$ultimo_dia) & precios$fecha > precios$ultimo_dia
FILAS_POST_SALIDA <- uniqueN(precios[post], by = c("fecha", "ticker"))
precios <- precios[!post]
precios[, ultimo_dia := NULL]
setorder(precios, id, fecha)

# Regla 5: tipo de cambio del día (o el último anterior disponible)
DIAS_FONDO_SIN_TC <- sum(!dias %in% tc$fecha)
tc_dia <- tc[data.table(fecha = dias), on = "fecha", roll = TRUE]
precios[, X := 1]
precios[bolsa == "SCL", X := tc_dia$clp_por_usd[match(fecha, tc_dia$fecha)]]

# Regla 6: retorno total en USD (con split k y dividendo D) y retorno de precio (sin D, para el D5)
splits <- eventos[tipo == "SPLIT",     .(k = prod(valor)), by = .(id, fecha)]
divs   <- eventos[tipo == "DIVIDENDO", .(D = sum(valor)),  by = .(id, fecha)]
precios[, `:=`(k = 1, D = 0)]
precios[splits, on = .(id, fecha), k := i.k]
precios[divs,   on = .(id, fecha), D := i.D]
precios[, r_tot := ((cierre * k + D) / X) / shift(cierre / X) - 1, by = id]
precios[, r_pre := ((cierre * k)     / X) / shift(cierre / X) - 1, by = id]
SPLITS_CARTERA     <- eventos[tipo == "SPLIT"     & id %in% cart$id, .N]
DIVIDENDOS_CARTERA <- eventos[tipo == "DIVIDENDO" & id %in% cart$id, .N]

# Regla 4 (cont.): retorno_final el primer día hábil del fondo después de ultimo_dia
salidas[, dia_final := dias[findInterval(ultimo_dia, dias) + 1]]
rets <- rbind(precios[!is.na(r_tot), .(id, fecha, r_tot, r_pre)],
              salidas[!is.na(dia_final), .(id, fecha = dia_final, r_tot = retorno_final, r_pre = retorno_final)])
rm(precios); invisible(gc())

# Regla 8: índice de mercado equiponderado con TODOS los emisores que tienen retorno ese día (0 si ninguno)
mk <- rets[, .(r = mean(r_tot)), by = fecha]
RM_DIA <- mk$r[match(dias, mk$fecha)]; RM_DIA[is.na(RM_DIA)] <- 0

# Regla 7: cartera con pesos fijos; día sin retorno del emisor = 0
rets[, peso := cart$peso[match(id, cart$id)]]
pt <- rets[!is.na(peso), .(r_tot = sum(peso * r_tot), r_pre = sum(peso * r_pre)), by = fecha]
RP_DIA  <- pt$r_tot[match(dias, pt$fecha)]; RP_DIA[is.na(RP_DIA)]   <- 0   # retorno total
RPP_DIA <- pt$r_pre[match(dias, pt$fecha)]; RPP_DIA[is.na(RPP_DIA)] <- 0   # retorno de precio (cuota)
paso(sprintf("Retornos listos: %d días del fondo, %s a %s", DIAS_FONDO, min(dias), max(dias)))

# Funciones comunes de backtest (clase 4): 0 * ln 0 = 0
xlog <- function(x, p) ifelse(x == 0, 0, x * log(p))
kupiec <- function(I, alfa) {
  TT <- length(I); x <- sum(I); p <- 1 - alfa; pi <- x / TT
  lr <- -2 * ((xlog(TT - x, 1 - p) + xlog(x, p)) - (xlog(TT - x, 1 - pi) + xlog(x, pi)))
  c(lr = lr, p = pchisq(lr, 1, lower.tail = FALSE))
}
christoffersen <- function(I, alfa) {
  a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(!a & !b); n01 <- sum(!a & b); n10 <- sum(a & !b); n11 <- sum(a & b)
  p01 <- n01 / (n00 + n01); p11 <- n11 / (n10 + n11); p1 <- (n01 + n11) / (n00 + n01 + n10 + n11)
  l_ind <- xlog(n00, 1 - p01) + xlog(n01, p01) + xlog(n10, 1 - p11) + xlog(n11, p11)
  l_0   <- xlog(n00 + n10, 1 - p1) + xlog(n01 + n11, p1)
  lr_ind <- -2 * (l_0 - l_ind); lr_cc <- kupiec(I, alfa)[["lr"]] + lr_ind
  c(lr_ind = lr_ind, p_ind = pchisq(lr_ind, 1, lower.tail = FALSE),
    lr_cc = lr_cc, p_cc = pchisq(lr_cc, 2, lower.tail = FALSE))
}

# =============================================================================
# 2. PIEZA D4: RIESGO Y BACKTEST DEL VaR (parametros_riesgo.csv)
# =============================================================================
p4 <- read.csv(arch("parametros_riesgo.csv"), colClasses = c(inicio = "character"))
alfa4 <- p4$alfa; v4 <- p4$ventana; lam4 <- p4$lambda; ga4 <- p4$garch_alfa; gb4 <- p4$garch_beta
m4 <- dias >= as.IDate(p4$inicio)
f4 <- dias[m4]; rp <- RP_DIA[m4]; rmk <- RM_DIA[m4]; L <- -rp; n4 <- length(L)
z4 <- qnorm(alfa4)

N_DIAS     <- n4
RET_ACUM   <- prod(1 + rp) - 1
VAR_HIST   <- quantile(L, alfa4, names = FALSE)                  # interpolación lineal (tipo 7)
ES_HIST    <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(rp) + sd(rp) * z4
ES_NORMAL  <- -mean(rp) + sd(rp) * dnorm(z4) / (1 - alfa4)

# Backtest: días t = v+1..n con las v pérdidas anteriores
tt <- (v4 + 1):n4
var_h <- es_h <- var_n <- rep(NA_real_, n4)
for (t in tt) {
  w <- L[(t - v4):(t - 1)]
  var_h[t] <- quantile(w, alfa4, names = FALSE)
  es_h[t]  <- mean(w[w >= var_h[t]])
  var_n[t] <- mean(w) + sd(w) * z4
}
s2 <- rep(NA_real_, n4); s2[v4 + 1] <- var(rp[1:v4])            # RiskMetrics
for (t in (v4 + 2):n4) s2[t] <- lam4 * s2[t - 1] + (1 - lam4) * rp[t - 1]^2
om4 <- (1 - ga4 - gb4) * s2[v4 + 1]                              # GARCH con parámetros dados
g2 <- rep(NA_real_, n4); g2[v4 + 1] <- s2[v4 + 1]
for (t in (v4 + 2):n4) g2[t] <- om4 + ga4 * rp[t - 1]^2 + gb4 * g2[t - 1]
e4 <- L / sqrt(s2)                                               # FHS
tf <- (2 * v4 + 1):n4
var_f <- rep(NA_real_, n4)
for (t in tf) var_f[t] <- sqrt(s2[t]) * quantile(e4[(t - v4):(t - 1)], alfa4, names = FALSE)

I_hist <- L[tt] > var_h[tt]; I_norm <- L[tt] > var_n[tt]
I_rm   <- L[tt] > z4 * sqrt(s2[tt]); I_g <- L[tt] > z4 * sqrt(g2[tt]); I_f <- L[tf] > var_f[tf]
k_h <- kupiec(I_hist, alfa4); c_h <- christoffersen(I_hist, alfa4)

BT_INCUMPL_HIST  <- sum(I_hist)
KUPIEC_PVALOR    <- k_h[["p"]]
CHRIST_PVALOR_CC <- c_h[["p_cc"]]
BETA_MERCADO     <- cov(rp, rmk) / var(rmk)

s2_sig <- lam4 * s2[n4] + (1 - lam4) * rp[n4]^2
d4 <- c(VAR_HIST = VAR_HIST, ES_HIST = ES_HIST, VAR_NORMAL = VAR_NORMAL, ES_NORMAL = ES_NORMAL,
  VAR_RM_SIGUIENTE = z4 * sqrt(s2_sig), VAR_GARCH_SIGUIENTE = z4 * sqrt(om4 + ga4 * rp[n4]^2 + gb4 * g2[n4]),
  VAR_FHS_SIGUIENTE = sqrt(s2_sig) * quantile(e4[(n4 - v4 + 1):n4], alfa4, names = FALSE),
  N_DIAS = N_DIAS, RET_ACUM = RET_ACUM, BT_N_OBS = length(tt), BT_INCUMPL_HIST = BT_INCUMPL_HIST,
  BT_INCUMPL_NORMAL = sum(I_norm), BT_INCUMPL_RM = sum(I_rm), BT_INCUMPL_GARCH = sum(I_g),
  KUPIEC_LR = k_h[["lr"]], KUPIEC_PVALOR = KUPIEC_PVALOR, CHRIST_LR_IND = c_h[["lr_ind"]],
  CHRIST_PVALOR_IND = c_h[["p_ind"]], CHRIST_LR_CC = c_h[["lr_cc"]], CHRIST_PVALOR_CC = CHRIST_PVALOR_CC,
  KUPIEC_PVALOR_RM = kupiec(I_rm, alfa4)[["p"]], CHRIST_PVALOR_CC_RM = christoffersen(I_rm, alfa4)[["p_cc"]],
  KUPIEC_PVALOR_GARCH = kupiec(I_g, alfa4)[["p"]], CHRIST_PVALOR_CC_GARCH = christoffersen(I_g, alfa4)[["p_cc"]],
  BT_N_OBS_FHS = length(tf), BT_INCUMPL_FHS = sum(I_f), KUPIEC_PVALOR_FHS = kupiec(I_f, alfa4)[["p"]],
  ES_BT_Z2 = sum(L[tt] * I_hist / es_h[tt]) / (length(tt) * (1 - alfa4)) - 1,
  RET_ACUM_MERCADO = prod(1 + rmk) - 1, BETA_MERCADO = BETA_MERCADO,
  VAR_HIST_ACTIVO = quantile(rmk - rp, alfa4, names = FALSE))
bt <- data.frame(fecha = as.character(f4[tt]), perdida = L[tt], var_hist = var_h[tt], es_hist = es_h[tt],
  var_normal = var_n[tt], var_rm = z4 * sqrt(s2[tt]), var_garch = z4 * sqrt(g2[tt]), var_fhs = var_f[tt],
  incumpl_hist = as.integer(I_hist), incumpl_normal = as.integer(I_norm), incumpl_rm = as.integer(I_rm),
  incumpl_garch = as.integer(I_g), incumpl_fhs = c(rep(NA, v4), as.integer(I_f)))
paso("Pieza D4 lista (riesgo y backtest)")

# =============================================================================
# 3. PIEZA D5: COBERTURA CON OPCIONES Y RIESGO DE TASAS (parametros_D5.csv)
# =============================================================================
p5 <- read.csv(arch("parametros_D5.csv"), colClasses = c(fecha_valoracion = "character", inicio = "character"))
FV <- as.IDate(p5$fecha_valoracion); v5 <- p5$ventana; lam5 <- p5$lambda; ga5 <- p5$garch_alfa; gb5 <- p5$garch_beta
S0 <- p5$S0; K <- p5$k_put * S0; T5 <- p5$T; H <- p5$horizonte_dias; SHOCK <- p5$shock_pb / 10000
normaliza <- function(x) tolower(trimws(x))

# 3.1 Curva (regla A): versión más alta, solo estado ok, escala, plazo en años y convención -> z continua
tasas <- read.csv(arch("tasas_mercado.csv"), comment.char = "#", strip.white = TRUE, colClasses = "character")
for (col in c("plazo", "tasa", "version")) tasas[[col]] <- as.numeric(gsub(",", ".", tasas[[col]]))
o <- order(tasas$instrumento, -tasas$version)
antigua <- rep(FALSE, nrow(tasas)); antigua[o] <- duplicated(tasas$instrumento[o])
tasas <- tasas[!antigua & normaliza(tasas$estado) == "ok", ]
R_frac <- ifelse(tasas$tasa > 0.25, tasas$tasa / 100, tasas$tasa)  # una tasa > 25 % solo puede venir en porcentaje
un <- normaliza(tasas$unidad)
m_anos <- ifelse(startsWith(un, "d"), tasas$plazo / 365, ifelse(startsWith(un, "m"), tasas$plazo / 12, tasas$plazo))
cv <- normaliza(tasas$convencion)                    # manda la columna, no la nota del proveedor
z_obs <- ifelse(grepl("cont", cv), R_frac,
         ifelse(grepl("sem", cv), 2 * log(1 + R_frac / 2), log(1 + R_frac)))

f1 <- function(m, tau) (1 - exp(-m / tau)) / (m / tau)
X_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
mejor <- list(sse = Inf)
for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
  b <- lm.fit(X_nss(m_anos, t1, t2), z_obs)$coefficients
  sse <- sum((z_obs - X_nss(m_anos, t1, t2) %*% b)^2)
  if (!is.na(sse) && sse < mejor$sse) mejor <- list(sse = sse, b = b, t1 = t1, t2 = t2)
}
curva <- function(m) as.vector(X_nss(m, mejor$t1, mejor$t2) %*% mejor$b)
R_T <- curva(T5)
r5 <- R_T

# 3.2 Subyacente (regla B): retornos de precio de la cuota desde inicio hasta la fecha de valoración
u5 <- dias >= as.IDate(p5$inicio) & dias <= FV
x5 <- RPP_DIA[u5]; d5 <- RP_DIA[u5] - RPP_DIA[u5]; n5 <- length(x5)
Q_DIVIDENDOS <- log(1 + sum(d5[(n5 - 251):n5]))
q5 <- Q_DIVIDENDOS
SIGMA_HIST <- sd(x5[(n5 - v5 + 1):n5]) * sqrt(252)
e2 <- var(x5[1:v5])                                   # EWMA (RiskMetrics del D4)
for (t in (v5 + 2):n5) e2 <- lam5 * e2 + (1 - lam5) * x5[t - 1]^2
SIGMA_EWMA <- sqrt(252 * (lam5 * e2 + (1 - lam5) * x5[n5]^2))
om5 <- (1 - ga5 - gb5) * var(x5[1:v5]); h2 <- var(x5[1:v5])   # GARCH del D4, mismo arranque
for (t in (v5 + 2):n5) h2 <- om5 + ga5 * x5[t - 1]^2 + gb5 * h2
h_sig <- om5 + ga5 * x5[n5]^2 + gb5 * h2
VL <- om5 / (1 - ga5 - gb5)
SIGMA_GARCH_T <- sqrt(252 * mean(VL + (ga5 + gb5)^(0:(H - 1)) * (h_sig - VL)))
sig <- SIGMA_GARCH_T                                  # sigma de la valoración

# 3.3 Opciones (regla C): Black-Scholes-Merton con dividendo continuo
bs <- function(K, s, tipo) {
  d1 <- (log(S0 / K) + (r5 - q5 + s^2 / 2) * T5) / (s * sqrt(T5)); d2 <- d1 - s * sqrt(T5)
  if (tipo == "put") K * exp(-r5 * T5) * pnorm(-d2) - S0 * exp(-q5 * T5) * pnorm(-d1)
  else               S0 * exp(-q5 * T5) * pnorm(d1) - K * exp(-r5 * T5) * pnorm(d2)
}
d1 <- (log(S0 / K) + (r5 - q5 + sig^2 / 2) * T5) / (sig * sqrt(T5)); d2 <- d1 - sig * sqrt(T5)
BS_PUT    <- bs(K, sig, "put")
PUT_DELTA <- -exp(-q5 * T5) * pnorm(-d1)
COLLAR_K_CALL <- uniroot(function(Kc) bs(Kc, sig, "call") - BS_PUT, c(S0, 10 * S0), tol = 1e-12)$root
BS_CALL <- bs(K, sig, "call")
N_B <- p5$N_binomial; dt <- T5 / N_B; uu <- exp(sig * sqrt(dt)); dd <- 1 / uu   # binomial CRR
pp <- (exp((r5 - q5) * dt) - dd) / (uu - dd)
Vb <- pmax(K - S0 * uu^(0:N_B) * dd^(N_B:0), 0)
for (i in N_B:1) Vb <- exp(-r5 * dt) * (pp * Vb[-1] + (1 - pp) * Vb[-(i + 1)])
set.seed(p5$semilla_mc); Z <- rnorm(p5$n_mc / 2)     # Monte Carlo antitético
pago <- (pmax(K - S0 * exp((r5 - q5 - sig^2 / 2) * T5 + sig * sqrt(T5) * Z), 0) +
         pmax(K - S0 * exp((r5 - q5 - sig^2 / 2) * T5 - sig * sqrt(T5) * Z), 0)) / 2

# 3.4 Bonos (regla D): solo vigentes, cupones hacia atrás desde el vencimiento
bonos <- read.csv(arch("bonos_fondo.csv"), strip.white = TRUE, colClasses = c(bono = "character", vencimiento = "character"))
bonos$vencimiento <- as.Date(bonos$vencimiento)
FVd <- as.Date(p5$fecha_valoracion)
BONOS_VENCIDOS <- sum(bonos$vencimiento <= FVd)
bonos <- bonos[bonos$vencimiento > FVd, ]
suma_meses <- function(f, k) {                       # k meses; si el día no existe, último del mes
  a <- as.integer(format(f, "%Y")); m <- as.integer(format(f, "%m")) - 1 + k
  a <- a + m %/% 12; m <- m %% 12 + 1
  primero <- as.Date(sprintf("%04d-%02d-01", a, m))
  ultimo  <- as.Date(sprintf("%04d-%02d-01", a + (m == 12), m %% 12 + 1)) - 1
  primero + pmin(as.integer(format(f, "%d")), as.integer(format(ultimo, "%d"))) - 1
}
flujos <- do.call(rbind, lapply(seq_len(nrow(bonos)), function(i) {
  b <- bonos[i, ]; mes <- 12 / b$frecuencia; fechas <- as.Date(character(0)); k <- 0
  repeat { f <- suma_meses(b$vencimiento, -k * mes); if (f <= FVd) break; fechas <- c(fechas, f); k <- k + 1 }
  cf <- rep(b$nominal_usd_mm * b$cupon_anual_pct / 100 / b$frecuencia, length(fechas))
  cf[1] <- cf[1] + b$nominal_usd_mm
  data.frame(bono = b$bono, fecha = fechas, cf = cf)
}))
flujos$t <- as.numeric(flujos$fecha - FVd) / 365
valor_bonos <- function(h) sum(flujos$cf * exp(-(curva(flujos$t) + h) * flujos$t))
hb <- 0.0001; V0 <- valor_bonos(0); Vmas <- valor_bonos(hb); Vmenos <- valor_bonos(-hb)
VALOR_BONOS  <- V0
DURACION_MOD <- (Vmenos - Vmas) / (2 * V0 * hb)
CONVEXIDAD   <- (Vmas + Vmenos - 2 * V0) / (V0 * hb^2)
CAMBIO_SHOCK_REAL <- valor_bonos(SHOCK) / V0 - 1

d5out <- c(NSS_B0 = mejor$b[[1]], NSS_B1 = mejor$b[[2]], NSS_B2 = mejor$b[[3]], NSS_B3 = mejor$b[[4]],
  NSS_TAU1 = mejor$t1, NSS_TAU2 = mejor$t2, NSS_RMSE_PB = sqrt(mejor$sse / length(z_obs)) * 1e4,
  R_T = R_T, N_DIAS_HIST = n5, Q_DIVIDENDOS = Q_DIVIDENDOS, SIGMA_HIST = SIGMA_HIST, SIGMA_EWMA = SIGMA_EWMA,
  SIGMA_GARCH_T = SIGMA_GARCH_T, BS_PUT = BS_PUT, BS_CALL = BS_CALL,
  PARIDAD = BS_CALL - BS_PUT - (S0 * exp(-q5 * T5) - K * exp(-r5 * T5)), BIN_PUT = Vb[1],
  MC_PUT = exp(-r5 * T5) * mean(pago), MC_SE = exp(-r5 * T5) * sd(pago) / sqrt(p5$n_mc / 2),
  PUT_DELTA = PUT_DELTA, PUT_GAMMA = exp(-q5 * T5) * dnorm(d1) / (S0 * sig * sqrt(T5)),
  PUT_VEGA = S0 * exp(-q5 * T5) * dnorm(d1) * sqrt(T5) / 100, PROB_EJERCICIO = pnorm(-d2),
  BS_PUT_SIGMA_HIST = bs(K, SIGMA_HIST, "put"), BS_PUT_SIGMA_EWMA = bs(K, SIGMA_EWMA, "put"),
  PERDIDA_MAX_CUBIERTA = (S0 - K + BS_PUT * exp(r5 * T5)) / S0, COLLAR_K_CALL = COLLAR_K_CALL,
  N_BONOS_VIGENTES = nrow(bonos), VALOR_BONOS = VALOR_BONOS, DURACION_MOD = DURACION_MOD,
  CONVEXIDAD = CONVEXIDAD, DV01 = (Vmenos - Vmas) / 2, CAMBIO_SHOCK_REAL = CAMBIO_SHOCK_REAL,
  CAMBIO_SHOCK_DURACION = -DURACION_MOD * SHOCK,
  CAMBIO_SHOCK_DUR_CONV = -DURACION_MOD * SHOCK + 0.5 * CONVEXIDAD * SHOCK^2)
paso("Pieza D5 lista (curva, opciones y bonos)")

# =============================================================================
# 4. PIEZA D6: ¿HABILIDAD O SUERTE? Y PRONÓSTICO DE VOLATILIDAD (parametros_D6.csv)
# =============================================================================
p6 <- read.csv(arch("parametros_D6.csv"), colClasses = c(inicio = "character", fin_estimacion = "character"))
alfa6 <- p6$alfa; v6 <- p6$ventana; lam6 <- p6$lambda
m6 <- dias >= as.IDate(p6$inicio)
f6 <- dias[m6]; r6 <- RP_DIA[m6]; rm6 <- RM_DIA[m6]
dm <- f6 <= as.IDate(p6$fin_estimacion); n6 <- sum(dm); N6 <- length(r6)

# 4.1 Tasa libre de riesgo: DTB3 en % anual, fechas MM/DD/AAAA, "." = sin dato; última válida en o antes del día
tb_raw <- readLines(arch("tbill_3m.csv"), warn = FALSE)[-1]
tb_raw <- tb_raw[nzchar(trimws(tb_raw))]
sep_tb <- if (any(grepl(";", tb_raw))) ";" else ","
partes <- strsplit(tb_raw, sep_tb, fixed = TRUE)
txt_f <- trimws(gsub("\"", "", vapply(partes, `[`, "", 1)))
txt_t <- trimws(gsub("\"|%", "", vapply(partes, function(p) if (length(p) >= 2) p[2] else "", "")))
dtb3  <- suppressWarnings(as.numeric(gsub(",", ".", txt_t, fixed = TRUE)))
lee_fecha <- function(x) {
  f <- as.Date(rep(NA_character_, length(x)))
  iso <- grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$", x); f[iso] <- as.Date(x[iso])
  us  <- grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$", x)
  if (any(us)) {
    p <- do.call(rbind, strsplit(x[us], "/")); a <- as.integer(p[, 1]); b <- as.integer(p[, 2])
    dmy <- any(a > 12) && !any(b > 12)                # solo si el primer campo pasa de 12 es día/mes
    f[us] <- as.Date(sprintf("%s-%02d-%02d", p[, 3], if (dmy) b else a, if (dmy) a else b))
  }
  f
}
fecha_tb <- lee_fecha(txt_f)
ok_tb <- !is.na(fecha_tb) & !is.na(dtb3)
tb <- data.frame(fecha = fecha_tb[ok_tb], dtb3 = dtb3[ok_tb]); tb <- tb[order(tb$fecha), ]
idx <- findInterval(as.numeric(as.Date(f6)), as.numeric(tb$fecha)); idx[idx == 0] <- 1
rf <- tb$dtb3[idx] / 100 / 252
e6 <- r6 - rf; em6 <- rm6 - rf

# 4.2 Media del exceso: t clásico y Newey-West (Bartlett, L = floor(4 (n/100)^(2/9)))
eD <- e6[dm]; emD <- em6[dm]
NW_L <- floor(4 * (n6 / 100)^(2 / 9))
nw_var <- function(x, L) {
  m <- length(x); xc <- x - mean(x)
  g <- sapply(0:L, function(j) sum(xc[(j + 1):m] * xc[1:(m - j)]) / m)
  g[1] + 2 * sum((1 - seq_len(L) / (L + 1)) * g[-1])
}
T_CLASICO <- mean(eD) / (sd(eD) / sqrt(n6))
T_NW      <- mean(eD) / sqrt(nw_var(eD, NW_L) / n6)

# 4.3 Alfa contra el mercado: MCO y error estándar de Newey-West (sin corrección por g.l.)
Xr <- cbind(1, emD); XtXi <- solve(crossprod(Xr))
cf <- as.vector(XtXi %*% crossprod(Xr, eD)); ur <- as.vector(eD - Xr %*% cf)
S <- crossprod(Xr * ur)
for (j in seq_len(NW_L)) {
  A <- crossprod(Xr[(j + 1):n6, , drop = FALSE] * ur[(j + 1):n6], Xr[1:(n6 - j), , drop = FALSE] * ur[1:(n6 - j)])
  S <- S + (1 - j / (NW_L + 1)) * (A + t(A))
}
V_nw <- XtXi %*% S %*% XtXi; V_cl <- sum(ur^2) / (n6 - 2) * XtXi
ALFA_ANUAL <- 252 * cf[1]
T_ALFA_NW  <- cf[1] / sqrt(V_nw[1, 1])

# 4.4 GARCH(1,1) estimado por grilla (sobre r, media cero, dentro de muestra)
rD <- r6[dm]; s0 <- var(rD)
var_garch <- function(x, a, b) { om <- (1 - a - b) * s0; s <- numeric(length(x)); s[1] <- s0
  for (t in 2:length(x)) s[t] <- om + a * x[t - 1]^2 + b * s[t - 1]; s }
var_rm <- function(x, lam) { s <- numeric(length(x)); s[1] <- s0
  for (t in 2:length(x)) s[t] <- lam * s[t - 1] + (1 - lam) * x[t - 1]^2; s }
logver <- function(x, s) -0.5 * sum(log(2 * pi) + log(s) + x^2 / s)
mg <- list(ll = -Inf)
for (a in (1:30) / 100) for (b in (50:98) / 100) {
  if (a + b >= 0.995 - 1e-12) next
  ll <- logver(rD, var_garch(rD, a, b))
  if (ll > mg$ll) mg <- list(ll = ll, a = a, b = b)   # ">" estricto: en empate queda el primero
}
GARCH_ALFA <- mg$a
GARCH_BETA <- mg$b

# 4.5 Validación fuera de muestra: pronóstico de h_t solo con información hasta t-1
hg <- var_garch(c(r6, 0), GARCH_ALFA, GARCH_BETA); hr <- var_rm(c(r6, 0), lam6)
oos <- which(!dm); rO <- r6[oos]
hh <- sapply(oos, function(t) var(r6[(t - v6):(t - 1)]))
qlike <- function(h, x) mean(log(h) + x^2 / h)
QLIKE_HIST  <- qlike(hh, rO)
QLIKE_EWMA  <- qlike(hr[oos], rO)
QLIKE_GARCH <- qlike(hg[oos], rO)
MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))   # 1 histórica, 2 RiskMetrics, 3 GARCH
inc6 <- -rO > qnorm(alfa6) * sqrt(hg[oos])

d6 <- c(N_IS = n6, MEDIA_EXCESO = mean(eD), T_CLASICO = T_CLASICO, NW_LAGS = NW_L, T_NW = T_NW,
  ALFA_ANUAL = ALFA_ANUAL, BETA = cf[2], T_ALFA_CLASICO = cf[1] / sqrt(V_cl[1, 1]), T_ALFA_NW = T_ALFA_NW,
  T_BETA_NW = cf[2] / sqrt(V_nw[2, 2]), GARCH_ALFA = GARCH_ALFA, GARCH_BETA = GARCH_BETA,
  GARCH_PERSISTENCIA = GARCH_ALFA + GARCH_BETA, GARCH_VIDA_MEDIA = log(0.5) / log(GARCH_ALFA + GARCH_BETA),
  GARCH_LOGVER = mg$ll, LOGVER_D4 = logver(rD, var_garch(rD, p6$garch_alfa_d4, p6$garch_beta_d4)),
  LOGVER_RM = logver(rD, var_rm(rD, lam6)), N_OOS = length(oos), QLIKE_HIST = QLIKE_HIST,
  QLIKE_EWMA = QLIKE_EWMA, QLIKE_GARCH = QLIKE_GARCH, MEJOR_MODELO = MEJOR_MODELO,
  INCUMPL_GARCH_OOS = sum(inc6), KUPIEC_PVALOR_GARCH_OOS = kupiec(inc6, alfa6)[["p"]],
  VOL_GARCH_SIGUIENTE = sqrt(252 * hg[N6 + 1]))
paso("Pieza D6 lista (Newey-West, GARCH y QLIKE)")

# =============================================================================
# 5. ESCRIBIR: el contrato (30 métricas, en el orden de metricas_E3.csv) y las salidas completas
# =============================================================================
METRICAS <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
  "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO", "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT",
  "PUT_DELTA", "COLLAR_K_CALL", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL",
  "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA", "QLIKE_HIST",
  "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
escribe <- function(v, nombre, col = "metrica") {
  df <- data.frame(names(v), sprintf("%.15g", unname(v))); names(df) <- c(col, "valor")
  write.csv(df, sal(nombre), row.names = FALSE, quote = FALSE)
}
res <- sapply(METRICAS, function(m) as.numeric(get(m)))
escribe(res, "resultados_E3.csv")
escribe(d4, "resultados_D4.csv"); escribe(d5out, "resultados_D5.csv"); escribe(d6, "resultados_D6.csv")
escribe(c(FILAS_SCL = FILAS_SCL, FILAS_NYC = FILAS_NYC, DIAS_FONDO = DIAS_FONDO,
  PARES_DUPLICADOS = PARES_DUPLICADOS, EMISORES_CON_CAMBIO_TICKER = EMISORES_CON_CAMBIO_TICKER,
  DIAS_FONDO_SIN_TC = DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA = FILAS_POST_SALIDA,
  SPLITS_CARTERA = SPLITS_CARTERA, DIVIDENDOS_CARTERA = DIVIDENDOS_CARTERA,
  FILAS_SIN_EMISOR = FILAS_SIN_EMISOR, BONOS_VENCIDOS = BONOS_VENCIDOS,
  TBILL_FALTANTES = sum(is.na(dtb3))), "calidad_datos.csv", col = "indicador")
write.csv(bt, sal("backtest_D4.csv"), row.names = FALSE, na = "")
paso(sprintf("Listo: %s", sal("resultados_E3.csv")))
