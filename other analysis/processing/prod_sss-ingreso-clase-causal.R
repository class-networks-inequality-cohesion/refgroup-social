# Evento "conocer (nuevas) personas de clase X" y estatus social subjetivo ---------------
# Uso: Rscript processing/prod_sss-ingreso-clase-causal.R [baja|media|alta] [clase|ocupacion]
#      (por defecto: baja, ocupacion)
# Dos niveles de evento:
#   - nivel = "clase" (pregunta principal): elegibles = 0 conocidos en TODAS las ocupaciones de
#     la clase en t-1; tratado = conoce a >= 1 persona de la clase en t (alguna ocupacion pasa a
#     >= 1); control = sigue sin conocer a nadie de la clase. Sensibilidad: tratado = conoce
#     >= 2 ocupaciones de la clase en t (se excluye a quien conoce exactamente 1).
#   - nivel = "ocupacion": eventos por ocupacion dentro de la clase (detalle abajo).
#   En nivel clase, el n de items en 0, las salidas y el volumen de la clase son constantes
#   (todos parten en 0) y salen automaticamente de los pesos y de la regresion.
# Diseno apilado por transicion (target trial secuencial) con entropy balancing (ATT). Pesos:
#   nivel ocupacion, dentro de cada transicion; nivel clase, sobre la muestra apilada con la
#   transicion como covariable a balancear (hay muy pocos controles por transicion).
#   - Generador de posiciones (ISEI-08, Tabla A3). Ocupaciones bajas: mozo (r01_11), mecanico
#     (r01_04), taxista (r01_10), vendedor ambulante (r01_02), aseador (r01_07). Ocupaciones
#     altas: medico (r01_08), abogado (r01_06), profesor universitario (r01_13), gerente de gran
#     empresa (r01_01). Ocupaciones medias: contador (r01_12), secretaria (r01_03), vendedor de
#     tienda (r01_05), parvularia (r01_09). Categoria 1 = no conoce a nadie. Abajo, "items" =
#     items de la clase elegida.
#   - Ingreso de un item: 0 conocidos en t-1 -> >= 1 en t. Salida: >= 1 -> 0.
#   - Transiciones consecutivas entre olas con generador: 2016-2018, 2018-2021, 2021-2023
#     (se excluyen las transiciones que saltan una ola). Muestra original.
#   - Nivel ocupacion: tratamiento principal: >= 2 ingresos; elegibles: >= 2 items en 0 en
#     t-1. Control: 0 ingresos. Las transiciones con exactamente 1 ingreso se excluyen.
#     Sensibilidad: >= 1 ingreso vs 0 (elegibles: >= 1 item en 0).
#   - Resultado: SSS propio (d01_01) en t. Estimador principal: dependiente rezagada
#     (SSS en t-1 en el balanceo y en la regresion).
#   - Pesos: entropy balancing (WeightIt, "ebal", ATT) dentro de cada transicion; controles
#     reescalados a la suma de tratados de su transicion; estimacion doblemente robusta (MCO
#     ponderado con las mismas covariables + efectos fijos de transicion); EE agrupados por
#     persona; E-values (Ding & VanderWeele 2016).
#   - Covariables en t-1: sexo, edad y edad^2, pueblo indigena, migrante, educacion de los
#     padres, educacion propia, clase Oesch (con NEET), SSS, n items en 0, volumen de
#     conocidos en ocupaciones altas, medias y bajas (log).
#   - Antes de estimar: distribucion del evento por transicion y diagnostico (el SSS en t-1
#     predice el evento?; tendencia previa del SSS por grupo).
#   - Especificaciones:
#     (1) Base: covariables en t-1.
#     (2) Principal: + cambios entre t-1 y t tratados como causas comunes: clase Oesch en t,
#         cambio de comuna, n de salidas de items.
#     (3) Restringida a quienes no cambian de clase Oesch ni de comuna.
#     (4) Trayectoria previa: transiciones 2018-2021 y 2021-2023, + cambio del SSS entre la
#         ola anual previa y t-1 (2017-2018, 2020-2021); (4a) misma submuestra sin ella.
#     (5) DiD doblemente robusto: resultado = cambio del SSS (t - t-1), sin SSS en t-1.
#     (6) Resultado adelantado: SSS en la ola anual siguiente a t (2019, 2022).
#     (7) + SSS promedio de las olas anuales previas a t-1 (reduce el error de medicion de
#         la dependiente rezagada; solo 2018-2021 y 2021-2023); (7d) su version DiD.
#     (8) + ingreso del hogar equivalente real (log) en t-1 y su cambio t-1 a t (causa comun
#         variable en el tiempo); (8a) principal en la misma submuestra; (8d) DiD.
#     (9) + ambos; (9d) DiD.
#     Por transicion, sensibilidad >= 1 ingreso. Anclaje: SSS de la familia de origen (d01_02).
#     No es un control negativo limpio: se reporta de nuevo en cada ola y sus cambios siguen a
#     los del SSS propio (r ~ 0,5); version LDV (con su valor en t-1) y DiD.
# Output (suf = {clase} en nivel ocupacion; {clase}_nivelclase en nivel clase):
#         output/tables/table_causal_ingreso_{suf}.html, table_causal_ingreso_{suf}_balance.html,
#         output/images/figure_causal_ingreso_{suf}.png

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, sandwich, lmtest, ggplot2, WeightIt, knitr)
arg   <- commandArgs(trailingOnly = TRUE)
clase <- if (length(arg) >= 1) arg[1] else "baja"
nivel <- if (length(arg) >= 2) arg[2] else "ocupacion"
stopifnot(clase %in% c("baja", "media", "alta"), nivel %in% c("clase", "ocupacion"))
etq  <- c(baja = "bajas", media = "medias", alta = "altas")[[clase]]
ocup_txt <- c(baja = "mozo, mecanico, taxista, ambulante, aseador",
              media = "contador, secretaria, vendedor de tienda, parvularia",
              alta = "medico, abogado, profesor universitario, gerente de gran empresa")[[clase]]
suf <- if (nivel == "clase") paste0(clase, "_nivelclase") else clase
if (nivel == "clase") {
  titulo  <- paste("Efecto de conocer (nuevas) personas de clase", clase, "sobre el SSS")
  g_princ <- "Principal (0 -> >= 1 conocido de la clase)"
  lab_sen <- "Sensibilidad: 0 -> >= 2 ocupaciones de la clase"
  txt_tr  <- paste0("Tratamiento: no conocia a nadie en ocupaciones ", etq, " (", ocup_txt, ") en t-1 y conoce a >= 1 en t, ",
                    "entre olas con generador consecutivas (2016-2018, 2018-2021, 2021-2023); control: sigue sin conocer a nadie. ",
                    "Elegibles: 0 conocidos en esas ocupaciones en t-1. Sensibilidad: conoce >= 2 de esas ocupaciones en t.")
} else {
  titulo  <- paste("Efecto de que ingresen ocupaciones", etq, "a la red sobre el SSS")
  g_princ <- "Principal (>= 2 ingresos vs 0)"
  lab_sen <- "Sensibilidad: >= 1 ingreso vs 0"
  txt_tr  <- paste0("Tratamiento: >= 2 ocupaciones ", etq, " (", ocup_txt, ") pasan de 0 a >= 1 conocido entre olas con ",
                    "generador consecutivas (2016-2018, 2018-2021, 2021-2023); control: ninguna. Elegibles: >= 2 de esas ",
                    "ocupaciones en 0 en t-1. Sensibilidad: >= 1 ingreso vs 0.")
}
cat("===", titulo, "| nivel:", nivel, "===\n\n")

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
load(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))
df <- elsoc_long_2016_2023
miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))
yr   <- c(`1` = 2016, `3` = 2018, `5` = 2021, `7` = 2023)

# 1. Persona-ola con generador -----------------------------------------------------------
d <- df[df$ola %in% c(1, 3, 5, 7) & df$muestra == 1, ]
vol <- function(items) { m <- c(0, 1, 3, 6, 9, 13, 16); rowSums(sapply(items, function(v) m[lim(d[[v]])])) }
it_baja <- c(mozo = "r01_11", mecanico = "r01_04", taxista = "r01_10", ambulante = "r01_02", aseador = "r01_07")
it_alta <- c(medico = "r01_08", abogado = "r01_06", prof_univ = "r01_13", gerente = "r01_01")
d$vol_alta  <- vol(it_alta)
it_media <- c(contador = "r01_12", secretaria = "r01_03", vendedor_tienda = "r01_05", parvularia = "r01_09")
d$vol_media <- vol(it_media)
d$vol_baja  <- vol(it_baja)
it_ev <- list(baja = it_baja, media = it_media, alta = it_alta)[[clase]]
K <- sapply(it_ev, function(v) lim(d[[v]]) > 1)                # conoce >= 1
d$sss     <- lim(d$d01_01)
d$sss_fam <- lim(d$d01_02)
d$educ    <- lim(d$m01)
d$comuna  <- d$comuna_cod
oe <- oesch_long[, c("id", "ola", "vert3")]
d$ocup <- factor(c("NEET", "Bajo", "Medio", "Alto")[oe$vert3[match(paste(d$idencuesta, d$ola), paste(oe$id, oe$ola))]],
                 levels = c("Bajo", "Medio", "Alto", "NEET"))
okK <- complete.cases(K); d <- d[okK, ]; K <- K[okK, ]

# 2. Transiciones consecutivas -----------------------------------------------------------
kd <- paste(d$idencuesta, d$ola)
pr <- match(paste(d$idencuesta, d$ola - 2), kd)                 # fila de la ola anterior con generador
tr_i <- which(!is.na(pr)); ip <- pr[tr_i]
Kp <- K[ip, ]; Kt <- K[tr_i, ]
x <- data.frame(idencuesta = d$idencuesta[tr_i], ola_prev = d$ola[ip], ola = d$ola[tr_i],
                n_riesgo = rowSums(!Kp), n_ingresos = rowSums(!Kp & Kt), n_salidas = rowSums(Kp & !Kt))
x$transicion <- factor(paste0(yr[as.character(x$ola_prev)], "-", yr[as.character(x$ola)]),
                       levels = c("2016-2018", "2018-2021", "2021-2023"))
# covariables en t-1
x$sss_prev     <- d$sss[ip]
x$sss_fam_prev <- d$sss_fam[ip]
x$edad   <- (lim(d$m0_edad[ip]) - 45) / 10
x$mujer  <- as.integer(lim(d$m0_sexo[ip]) == 2)
x$educ_c <- cut(d$educ[ip], c(0, 3, 5, 7, 10), labels = c("Basica o menos", "Media", "Tecnica", "Universitaria"))
x$ocup_prev  <- d$ocup[ip]
x$lvol_alta  <- log1p(d$vol_alta[ip]); x$lvol_media <- log1p(d$vol_media[ip]); x$lvol_baja <- log1p(d$vol_baja[ip])
# persona
pers <- function(v, f = function(z) z[!is.na(z)][1]) tapply(lim(df[[v]]), df$idencuesta, f)[as.character(x$idencuesta)]
x$indigena <- as.integer(pers("m53", function(z) any(z %in% 1:9)) == 1)
x$migrante <- as.integer(pers("m45", function(z) any(z != 1, na.rm = TRUE)) == 1)
ep <- pers("m27"); em <- pers("m28")
edp <- rowMeans(cbind(ep, em), na.rm = TRUE); edp[is.nan(edp)] <- NA
x$educ_padres <- factor(ifelse(is.na(edp), "Sin dato", ifelse(edp <= 3, "Basica o menos", ifelse(edp <= 5, "Media", "Superior"))),
                        levels = c("Basica o menos", "Media", "Superior", "Sin dato"))
# cambios entre t-1 y t
x$ocup_t        <- d$ocup[tr_i]
x$cambio_comuna <- as.integer(d$comuna[tr_i] != d$comuna[ip])
# resultados
x$sss_t     <- d$sss[tr_i]
x$d_sss     <- x$sss_t - x$sss_prev
x$sss_fam_t <- d$sss_fam[tr_i]
x$d_fam     <- x$sss_fam_t - x$sss_fam_prev
kf <- paste(df$idencuesta, df$ola)
x$sss_pre  <- lim(df$d01_01)[match(paste(x$idencuesta, x$ola_prev - 1), kf)]   # 2017, 2020 (ola 2, 4)
x$sss_lead <- lim(df$d01_01)[match(paste(x$idencuesta, x$ola + 1), kf)]        # 2019, 2022 (ola 4, 6)
x$d_pre    <- x$sss_prev - x$sss_pre
# SSS promedio de todas las olas (anuales) anteriores a t-1: 2018 -> olas 1-2; 2021 -> olas 1-4
ssw <- tapply(lim(df$d01_01), list(df$idencuesta, df$ola), mean)
x$sss_hist <- sapply(seq_len(nrow(x)), function(i) if (x$ola_prev[i] == 1) NA_real_ else
  mean(ssw[as.character(x$idencuesta[i]), seq_len(x$ola_prev[i] - 1)], na.rm = TRUE))
x$sss_hist[is.nan(x$sss_hist)] <- NA
# Ingreso del hogar equivalente real (como en prod_prep-micro.Rmd): m29; si falta, punto medio
# de los tramos m30 (2016-2018) o m30b (2021); en 2023 solo m29 (m30 de 2023 no verificado).
# Escala (n + 1) / 2; IPC 2023 = 100. Se usa en log: nivel en t-1 y cambio t-1 a t.
m30_mid  <- c(110000, 251000, 305000, 355000, 400000, 445000, 490000, 535000, 585000, 640000, 700000,
              765000, 845000, 935000, 1040000, 1180000, 1375000, 1670000, 2275000, 3897232)
m30b_mid <- c(125000, 300000, 400000, 575000, 2941412)
inc <- lim(df$m29)
f30  <- is.na(inc) & df$ola %in% c(1, 3) & lim(df$m30) %in% 1:20
inc[f30] <- m30_mid[lim(df$m30)[f30]]
f30b <- is.na(inc) & df$ola == 5 & lim(df$m30b) %in% 1:5
inc[f30b] <- m30b_mid[lim(df$m30b)[f30b]]
nh  <- ifelse(df$ola == 1, lim(df$nhogar1), lim(df$m54))
cpi <- c(`1` = 74.54, `3` = 78.31, `5` = 82.75, `7` = 100)[as.character(df$ola)]
linc <- log(inc / ((nh + 1) / 2) / cpi * 100)
linc[!is.finite(linc)] <- NA
x$linc_prev <- linc[match(paste(x$idencuesta, x$ola_prev), kf)]
x$linc_t    <- linc[match(paste(x$idencuesta, x$ola), kf)]
x$d_linc    <- x$linc_t - x$linc_prev

X1 <- c("mujer", "edad", "I(edad^2)", "indigena", "migrante", "educ_padres", "educ_c", "ocup_prev",
        "sss_prev", "n_riesgo", "lvol_alta", "lvol_media", "lvol_baja")
X2 <- c(X1, "ocup_t", "cambio_comuna", "n_salidas")
need <- c("mujer", "edad", "indigena", "migrante", "educ_padres", "educ_c", "ocup_prev", "sss_prev",
          "ocup_t", "cambio_comuna", "sss_t")
flujo <- c(nrow(x)); names(flujo) <- paste("Transiciones consecutivas con los", length(it_ev), "items", etq, "validos en ambas olas")

# Distribucion del evento por transicion (antes de exigir covariables completas)
pct <- function(z) round(100 * mean(z, na.rm = TRUE), 1)
cat("### Distribucion del evento por transicion ###\n")
print(do.call(rbind, lapply(split(x, x$transicion), function(s) c(
  n = nrow(s), pct_riesgo_1 = pct(s$n_riesgo >= 1), pct_riesgo_2 = pct(s$n_riesgo >= 2),
  pct_ingreso_1 = pct(s$n_ingresos >= 1), pct_ingreso_2 = pct(s$n_ingresos >= 2),
  pct_ingreso_2_si_riesgo_2 = pct(s$n_ingresos[s$n_riesgo >= 2] >= 2), pct_salida_1 = pct(s$n_salidas >= 1),
  pct_neto_2 = pct(s$n_ingresos - s$n_salidas >= 2)))))
cat("\nAlcance en t-1 (n ocupaciones", etq, "conocidas, % por transicion):\n")
print(round(100 * prop.table(table(x$transicion, length(it_ev) - x$n_riesgo), 1), 1))
cat("\nn de ingresos (% por transicion):\n")
print(round(100 * prop.table(table(x$transicion, x$n_ingresos), 1), 1))
J <- length(it_ev)
cat("\n### Evento a nivel clase: no conocia a nadie de la clase en t-1 ###\n")
print(do.call(rbind, lapply(split(x, x$transicion), function(s) { z <- s[s$n_riesgo == J, ]; c(
  n = nrow(s), pct_sin_contacto_t1 = pct(s$n_riesgo == J), n_sin_contacto_t1 = nrow(z),
  pct_conoce_1mas_en_t = pct(z$n_ingresos >= 1), pct_conoce_2mas_en_t = pct(z$n_ingresos >= 2),
  n_siguen_en_0 = sum(z$n_ingresos == 0)) })))
cat("Contrario (perder todo contacto con la clase): % de quienes tenian >= 1 en t-1 que pasan a 0 en t:\n")
print(sapply(split(x, x$transicion), function(s) pct((J - s$n_riesgo + s$n_ingresos - s$n_salidas)[s$n_riesgo < J] == 0)))

x <- x[complete.cases(x[, need]), ]
flujo["Con SSS (t-1, t), clase Oesch (t-1, t) y covariables completas"] <- nrow(x)

muestra <- function(minrisk, mintreat) {
  s <- x[x$n_riesgo >= minrisk & (x$n_ingresos == 0 | x$n_ingresos >= mintreat), ]
  s$tr <- as.integer(s$n_ingresos >= mintreat); s
}
if (nivel == "clase") {
  S2 <- muestra(J, 1); S1 <- muestra(J, 2)       # elegibles: los J items en 0 en t-1
  flujo["Principal: 0 conocidos de la clase en t-1 (tratado: >= 1 en t)"] <- nrow(S2)
  flujo["Sensibilidad: 0 conocidos en t-1 y 0 o >= 2 ocupaciones en t"] <- nrow(S1)
} else {
  S2 <- muestra(2, 2); S1 <- muestra(1, 1)
  flujo["Principal: >= 2 items en 0 en t-1 y 0 o >= 2 ingresos"] <- nrow(S2)
  flujo["Sensibilidad: >= 1 item en 0 en t-1 y 0 o >= 1 ingreso"] <- nrow(S1)
}
cat("Flujo de la muestra (transiciones):\n"); print(flujo)
cat("\nPrincipal, tratados / controles por transicion:\n"); print(table(S2$transicion, tratado = S2$tr))
cat("Personas distintas (principal):", length(unique(S2$idencuesta)), "\n")

# Diagnostico: seleccion segun el SSS previo y tendencia previa (principal, sin ponderar)
cat("\n### Diagnostico (principal, sin ponderar; EE agrupados por persona) ###\n")
cat("SSS en t-1 por grupo:\n"); print(round(tapply(S2$sss_prev, list(S2$transicion, tratado = S2$tr), mean), 2))
for (f in c("tr ~ sss_prev + transicion",
            paste("tr ~ sss_prev + transicion", if (length(unique(S2$n_riesgo)) > 1) "+ n_riesgo",
                  "+ educ_c + ocup_prev + edad + I(edad^2) + mujer"))) {
  m <- glm(as.formula(f), binomial, S2); ct <- coeftest(m, vcov = vcovCL(m, cluster = S2$idencuesta))
  cat(sprintf("Logit %-8s: b(SSS t-1) = %6.3f (EE %5.3f, p = %.3f)\n", ifelse(grepl("educ_c", f), "ajust.", "crudo"),
              ct["sss_prev", 1], ct["sss_prev", 2], ct["sss_prev", 4]))
}
sp <- S2[!is.na(S2$d_pre), ]
m <- lm(d_pre ~ tr + transicion, sp); ct <- coeftest(m, vcov = vcovCL(m, cluster = sp$idencuesta))
cat(sprintf("Tendencia previa (cambio SSS ola anual previa -> t-1), tratados - controles = %.3f (EE %.3f, p = %.3f), n = %d\n",
            ct["tr", 1], ct["tr", 2], ct["tr", 4], nrow(sp)))

# 3. ATT apilado con entropy balancing ---------------------------------------------------------
smd <- function(v, g, w = rep(1, length(v))) {
  (weighted.mean(v[g == 1], w[g == 1]) - weighted.mean(v[g == 0], w[g == 0])) / sqrt((var(v[g == 1]) + var(v[g == 0])) / 2) }
evalue <- function(b, se, sd_y) { calc <- function(est) { rr <- exp(0.91 * est / sd_y); rr <- ifelse(rr < 1, 1 / rr, rr)
  rr + sqrt(rr * (rr - 1)) }
  lo <- b - 1.96 * se; hi <- b + 1.96 * se
  c(calc(b), ifelse(lo <= 0 & hi >= 0, 1, calc(ifelse(b > 0, lo, hi)))) }
fac <- c("educ_padres", "educ_c", "ocup_prev", "ocup_t", "indigena", "migrante", "cambio_comuna", "mujer")

att <- function(s, X, y, lab, grupo) {
  s <- s[complete.cases(s[, c(y, setdiff(gsub("I\\((.*)\\^2\\)", "\\1", X), character(0)))]), ]
  X <- X[sapply(gsub("I\\((.*)\\^2\\)", "\\1", X), function(v) length(unique(s[[v]])) > 1)]   # sin constantes
  out <- data.frame(grupo = grupo, esp = lab, n_trat = NA, n_ctrl = NA, fuera = 0, bruto = NA, est = NA, ee = NA,
                    smd_max = NA, n_ef = NA, E = NA, E_ic = NA)
  partes <- list(); bal <- list()
  # Estratos de pesos: cada transicion (nivel ocupacion) o la muestra apilada completa con la
  # transicion como covariable a balancear (nivel clase: pocos controles por transicion).
  s$estrato <- if (nivel == "clase") "apilado" else as.character(s$transicion)
  for (tt in unique(s$estrato)) {
    ss <- s[s$estrato == tt, ]
    Xw <- if (nivel == "clase" && length(unique(ss$transicion)) > 1) c(X, "transicion") else X
    n0 <- sum(ss$tr == 1)
    for (f in intersect(c(fac, "transicion"), Xw)) {  # soporte comun en categoricas
      sin <- setdiff(unique(as.character(ss[[f]][ss$tr == 1])), unique(as.character(ss[[f]][ss$tr == 0])))
      ss <- ss[!(ss$tr == 1 & as.character(ss[[f]]) %in% sin), ]
    }
    out$fuera <- out$fuera + n0 - sum(ss$tr == 1)
    ss <- droplevels(ss)
    Xs <- Xw[sapply(gsub("I\\((.*)\\^2\\)", "\\1", Xw), function(v) length(unique(ss[[v]])) > 1)]
    W <- tryCatch(suppressWarnings(weightit(as.formula(paste("tr ~", paste(Xs, collapse = " + "))), data = ss,
                                            method = "ebal", estimand = "ATT")), error = function(e) NULL)
    if (is.null(W) || !all(is.finite(W$weights)) || sum(W$weights[ss$tr == 0]) <= 0) return(out)   # EB no converge
    ss$w <- W$weights
    ss$w[ss$tr == 0] <- ss$w[ss$tr == 0] * sum(ss$tr == 1) / sum(ss$w[ss$tr == 0])
    B <- as.data.frame(model.matrix(as.formula(paste("~", paste(Xs, collapse = " + "))), ss)[, -1, drop = FALSE])
    B <- B[, sapply(B, function(v) var(v[ss$tr == 1]) > 0 & var(v[ss$tr == 0]) > 0), drop = FALSE]
    bal[[tt]] <- data.frame(transicion = tt, var = names(B), smd_antes = sapply(B, smd, g = ss$tr),
                            smd_despues = sapply(B, smd, g = ss$tr, w = ss$w))
    partes[[tt]] <- ss
  }
  s <- do.call(rbind, partes); bal <- do.call(rbind, bal)
  nt <- length(unique(s$transicion))
  fy <- as.formula(paste(y, "~ tr +", paste(X, collapse = " + "), if (nt > 1) "+ transicion" else ""))
  m <- lm(fy, s, weights = w)
  out$n_trat <- sum(s$tr == 1); out$n_ctrl <- sum(s$tr == 0)
  out$bruto <- mean(s[[y]][s$tr == 1]) - mean(s[[y]][s$tr == 0])
  out$smd_max <- max(abs(bal$smd_despues))
  out$n_ef <- sum(sapply(split(s$w[s$tr == 0], s$estrato[s$tr == 0]), function(w) sum(w)^2 / sum(w^2)))
  if (is.na(coef(m)["tr"])) return(out)             # tratamiento colineal con las covariables
  r <- coeftest(m, vcov = vcovCL(m, cluster = s$idencuesta))["tr", 1:2]
  if (out$smd_max <= 0.1) {                         # solo se reporta si el balance se logro
    out$est <- r[[1]]; out$ee <- r[[2]]
    ev <- evalue(r[[1]], r[[2]], sd(s[[y]])); out$E <- ev[1]; out$E_ic <- ev[2]
  }
  attr(out, "bal") <- bal
  out
}

X2_did <- setdiff(X2, "sss_prev")
res <- list()
res[["1"]]  <- att(S2, X1, "sss_t", "(1) Base: covariables en t-1", g_princ)
res[["2"]]  <- att(S2, X2, "sss_t", "(2) + cambios t-1 a t (clase, comuna, salidas) [principal]", g_princ)
bal_principal <- attr(res[["2"]], "bal")
S2r <- S2[as.character(S2$ocup_t) == as.character(S2$ocup_prev) & S2$cambio_comuna == 0, ]
res[["3"]]  <- att(S2r, c(X1, "n_salidas"), "sss_t", "(3) Sin cambio de clase ni de comuna", g_princ)
S2p <- S2[!is.na(S2$d_pre), ]
res[["4a"]] <- att(S2p, X2, "sss_t", "(4a) Principal, transiciones 2018-2021 y 2021-2023", g_princ)
res[["4b"]] <- att(S2p, c(X2, "d_pre"), "sss_t", "(4b) + trayectoria previa del SSS", g_princ)
res[["5"]]  <- att(S2, X2_did, "d_sss", "(5) DiD doblemente robusto (cambio del SSS)", g_princ)
res[["6"]]  <- att(S2[!is.na(S2$sss_lead), ], X2, "sss_lead", "(6) SSS en la ola anual siguiente (2019, 2022)", g_princ)
ga <- "Ajustes adicionales: historia del SSS e ingreso"
S2h <- S2[!is.na(S2$sss_hist), ]
res[["7"]]  <- att(S2h, c(X2, "sss_hist"), "sss_t", "(7) + SSS promedio de olas previas a t-1 (2018-2023)", ga)
res[["7d"]] <- att(S2h, c(X2_did, "sss_hist"), "d_sss", "(7d) DiD + SSS promedio de olas previas", ga)
S2i <- S2[!is.na(S2$linc_prev) & !is.na(S2$linc_t), ]
res[["8a"]] <- att(S2i, X2, "sss_t", "(8a) Principal, muestra con ingreso en t-1 y t", ga)
res[["8"]]  <- att(S2i, c(X2, "linc_prev", "d_linc"), "sss_t", "(8) + ingreso del hogar en t-1 y su cambio", ga)
res[["8d"]] <- att(S2i, c(X2_did, "linc_prev", "d_linc"), "d_sss", "(8d) DiD + ingreso", ga)
S2hi <- S2i[!is.na(S2i$sss_hist), ]
res[["9"]]  <- att(S2hi, c(X2, "sss_hist", "linc_prev", "d_linc"), "sss_t", "(9) + historia del SSS e ingreso (2018-2023)", ga)
res[["9d"]] <- att(S2hi, c(X2_did, "sss_hist", "linc_prev", "d_linc"), "d_sss", "(9d) DiD + historia del SSS e ingreso", ga)
for (tt in levels(S2$transicion))
  res[[tt]] <- att(S2[S2$transicion == tt, ], X2, "sss_t", paste("Transicion", sub("-", " a ", tt)), "Por transicion (principal)")
res[["s1"]] <- att(S1, X2, "sss_t", lab_sen, "Sensibilidad y placebo")
res[["s1d"]] <- att(S1, X2_did, "d_sss", paste0(lab_sen, ", DiD"), "Sensibilidad y placebo")
res[["pl"]] <- att(S2[!is.na(S2$sss_fam_t) & !is.na(S2$sss_fam_prev), ], c(X2, "sss_fam_prev"), "sss_fam_t",
                   "Anclaje: SSS de la familia de origen (LDV)", "Sensibilidad y placebo")
res[["pld"]] <- att(S2[!is.na(S2$sss_fam_t) & !is.na(S2$sss_fam_prev), ], X2_did, "d_fam",
                    "Anclaje: SSS de la familia de origen (DiD)", "Sensibilidad y placebo")
res <- do.call(rbind, lapply(res, function(z) { attr(z, "bal") <- NULL; z }))

# 4. Tabla y figura ------------------------------------------------------------------------------
st <- function(b, se) ifelse(is.na(b), "sin estimar", {
  pv <- 2 * pnorm(-abs(b / se))
  paste0(sprintf("%.2f", b), ifelse(pv < .001, "***", ifelse(pv < .01, "**", ifelse(pv < .05, "*", ifelse(pv < .1, "+", "")))), sprintf(" (%.2f)", se)) })
tab <- data.frame(Grupo = res$grupo, `Especificacion` = res$esp,
                  `N tratados / controles` = paste(res$n_trat, res$n_ctrl, sep = " / "), `Fuera de soporte` = res$fuera,
                  `Dif. bruta` = sprintf("%.2f", res$bruto), `ATT (EB doblemente robusto)` = st(res$est, res$ee),
                  `IC 95%` = sprintf("[%.2f; %.2f]", res$est - 1.96 * res$ee, res$est + 1.96 * res$ee),
                  `SMD max. / N ef. controles` = sprintf("%.3f / %.0f", res$smd_max, res$n_ef),
                  `E-value (punto / IC)` = sprintf("%.2f / %.2f", res$E, res$E_ic), check.names = FALSE)
cat("\n###", titulo, "(ATT) ###\n")
print(tab[, -1], right = FALSE, row.names = FALSE)
writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE,
             caption = paste0(titulo, " (generador de posiciones; SSS propio). ATT, transiciones apiladas, ",
                              "entropy balancing doblemente robusto."))),
             paste("<p><small>Coef. (EE agrupados por persona). + p<0,1; * p<0,05; ** p<0,01; *** p<0,001.", txt_tr,
                   "Pesos de entropy balancing (ATT) dentro de cada transicion sobre covariables en t-1:",
                   "sexo, edad y edad^2, pueblo indigena, migrante, educacion de los padres y propia, clase Oesch (con NEET), SSS,",
                   "n de ocupaciones", etq, "en 0, volumen de conocidos en ocupaciones altas, medias y bajas (log); la especificacion",
                   "principal agrega clase Oesch en t, cambio de comuna y n de ocupaciones", etq, "que salen de la red",
                   if (nivel == "clase") paste("(en nivel clase, el n en 0, las salidas y el volumen de ocupaciones", etq,
                                               "son constantes y no entran)."), "Regresion",
                   "ponderada con las mismas covariables y efectos fijos de transicion. DiD: resultado = cambio del SSS, sin SSS en t-1.",
                   "(7)-(9): + SSS promedio de las olas anuales previas a t-1 y/o ingreso del hogar equivalente real (log) en t-1",
                   "y su cambio entre t-1 y t. Anclaje: SSS de la familia de origen (d01_02), con su valor en t-1 (LDV) o en",
                   "cambios (DiD). ELSOC, muestra original.</small></p>")),
           here::here(paste0("other analysis/output/tables/table_causal_ingreso_", suf, ".html")))

res$grupo <- factor(res$grupo, levels = unique(res$grupo))
res$esp   <- factor(res$esp, levels = rev(res$esp))
res$sig   <- ifelse(2 * pnorm(-abs(res$est / res$ee)) < .05, "p < 0,05", "n.s.")
g <- ggplot(res[!is.na(res$est), ], aes(x = est, y = esp)) +
  geom_vline(xintercept = 0, color = "#8a8985", linewidth = 0.4) +
  geom_linerange(aes(xmin = est - 1.96 * ee, xmax = est + 1.96 * ee), color = "#2a78d6", linewidth = 0.9) +
  geom_point(aes(fill = sig), shape = 21, size = 3, color = "#2a78d6", stroke = 1.4) +
  geom_text(aes(x = est + 1.96 * ee, label = sprintf("%.2f  (n = %d / %d)", est, n_trat, n_ctrl)), hjust = -0.1, size = 2.8, color = "#52514e") +
  facet_grid(grupo ~ ., scales = "free_y", space = "free_y") +
  scale_fill_manual(values = c("p < 0,05" = "#2a78d6", "n.s." = "#fcfcfb"), name = NULL, drop = FALSE) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.45))) +
  labs(x = "Efecto sobre el SSS (puntos de la escala 0–10), IC 95%", y = NULL,
       title = titulo,
       subtitle = paste0("ATT; transiciones apiladas 2016–2018, 2018–2021, 2021–2023; entropy balancing doblemente robusto;\n",
                         "EE agrupados por persona. Etiqueta: estimación (n tratados / controles). ELSOC, muestra original.")) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#e6e5e1", linewidth = 0.3),
        strip.text.y = element_text(face = "bold", angle = 0, hjust = 0), axis.text.y = element_text(color = "#0b0b0b"),
        legend.position = "top", legend.justification = "left", plot.title = element_text(face = "bold"),
        plot.title.position = "plot", plot.background = element_rect(fill = "#fcfcfb", color = NA))
if (any(!is.na(res$est))) {
  ggsave(here::here(paste0("other analysis/output/images/figure_causal_ingreso_", suf, ".png")), g, width = 12, height = 10, dpi = 300, bg = "#fcfcfb")
} else cat("\nNinguna especificacion logro balance: no se genera figura.\n")

# 5. Balance de la especificacion principal --------------------------------------------------------
if (is.null(bal_principal)) cat("\nEspecificacion principal sin pesos de EB: no hay tabla de balance.\n") else {
bp <- bal_principal
bp$celda <- sprintf("%.2f → %.3f", bp$smd_antes, bp$smd_despues)
det <- reshape(bp[, c("var", "transicion", "celda")], idvar = "var", timevar = "transicion", direction = "wide")
names(det) <- sub("celda.", "", names(det))
rs <- do.call(rbind, lapply(split(bp, bp$transicion), function(z) { i <- which.max(abs(z$smd_antes))
  data.frame(Transicion = z$transicion[1], `SMD max. antes` = sprintf("%.2f", max(abs(z$smd_antes))),
             `Mayor desbalance antes` = sprintf("%s (%.2f)", z$var[i], z$smd_antes[i]),
             `SMD max. despues` = sprintf("%.3f", max(abs(z$smd_despues))), check.names = FALSE) }))
cat("\n### Balance, especificacion principal: resumen por transicion ###\n"); print(rs, right = FALSE, row.names = FALSE)
cat("\n### SMD por covariable (antes -> despues) ###\n"); print(det, right = FALSE, row.names = FALSE)
writeLines(c(as.character(kable(rs, format = "html", row.names = FALSE, caption = "Balance por transicion (especificacion principal).")),
             as.character(kable(det, format = "html", row.names = FALSE,
                                caption = "Diferencias estandarizadas de medias (tratados - controles), antes → después de ponderar.")),
             "<p><small>SMD: diferencia de medias dividida por la desviación estándar combinada sin ponderar.</small></p>"),
           here::here(paste0("other analysis/output/tables/table_causal_ingreso_", suf, "_balance.html")))
}
