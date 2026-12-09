# Experimento causal: trayectorias de red de clase y estatus social subjetivo ---------
# Enfoque de Breen & Ermisch (2024, Sociological Science 11: 467-488): efecto de la red
# de destino condicional a la red de origen, para quienes llegaron a ese destino (ATT):
#   ATT = E[ Y(destino) - Y(origen) | origen = j, destino = k ]
# Comparacion intra-persona hipotetica: como seria el SSS de quien cambio de red si su
# red se hubiera mantenido en la posicion de origen.
#
# Red de clase (conocidos en 13 ocupaciones; conteo con puntos medios 0,1,3,6,9,13,16;
# sin desempleados). Cuatro posiciones por ola:
#   baja        : clase baja > 0,5 de los conocidos ocupacionales
#   media       : clase media > 0,5, o mixta inferior (dos principales media y baja)
#   alta        : clase alta > 0,5, o mixta superior (dos principales alta y media)
#   heterogenea : ninguna > 0,5 y tri-clase (las tres >= 0,25) o polarizada (alta-baja)
# Destino = posicion en 2023 (ultima ola) para todos; el resultado se mide en 2023.
# Origen = posicion en la primera ola previa con generador (2016, 2018 o 2021); la ola de
# origen entra como covariable (largo de la ventana). Tratamiento dentro de cada origen: Estable (referencia),
# Ascendente, Descendente, Heterogenea (destino heterogeneo). Origen heterogeneo: solo
# descriptivo (no hay contraste con la permanencia).
#
# Parte 1: probabilidad de cada trayectoria (logit multinomial por origen) segun
#   variables previas al destino: sexo, edad, pueblo indigena, maximo educacional de los
#   padres, y en la ola de origen: SSS (dependiente rezagada), educacion, clase Oesch
#   (3 niveles + NEET), posicion politica, volumen de la red; ola de origen. El SSS de la
#   familia de origen (d01_02) no se usa: no se considera confusor de la movilidad de red.
# Parte 2: efecto sobre el SSS propio (d01_01) en la ola de
#   destino: diferencia bruta, MCO ajustado e IPW doblemente robusto (pesos ATT del
#   modelo de la Parte 1 + covariables en la regresion). EE agrupados por comuna de
#   entrada. Balance de covariables y E-values (Ding & VanderWeele 2016).
# Muestra: ELSOC muestra original (la muestra refresco respondio el generador solo en
#   2018); personas con posicion de red y SSS en 2023 y en al menos una ola previa con generador.
# Output: output/tables/table_causal_selection.html, table_causal_effects.html,
#         output/images/figure_causal_effects.png

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, nnet, sandwich, lmtest, texreg, ggplot2, WeightIt)

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
load(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))
df <- elsoc_long_2016_2023

miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))
yr   <- c(`1` = 2016, `3` = 2018, `5` = 2021, `7` = 2023)

# 1. Posicion de red por ola ---------------------------------------------------------
d <- df[df$ola %in% c(1, 3, 5, 7) & df$muestra == 1, ]
vol <- function(items) { m <- c(0, 1, 3, 6, 9, 13, 16); rowSums(sapply(items, function(v) m[lim(d[[v]])])) }
S3 <- cbind(alta  = vol(c("r01_08", "r01_06", "r01_13", "r01_01")),            # medico, abogado, prof. universitario, gerente (ISEI-08, Tabla A3)
            media = vol(c("r01_12", "r01_03", "r01_05", "r01_09")),            # contador, secretaria, vendedor tienda, parvularia
            baja  = vol(c("r01_11", "r01_04", "r01_10", "r01_02", "r01_07"))) # mozo, mecanico, taxista, ambulante, aseador
d$vol_total <- rowSums(S3)
S3 <- S3 / rowSums(S3)
mx  <- apply(S3, 1, max); okS <- !is.na(mx)
dom <- rep(NA_character_, nrow(S3)); dom[okS] <- colnames(S3)[apply(S3[okS, ], 1, which.max)]
top2 <- rep(NA_character_, nrow(S3))
top2[okS] <- apply(S3[okS, ], 1, function(s) paste(sort(names(sort(s, decreasing = TRUE))[1:2]), collapse = "-"))
tri <- okS & apply(S3, 1, min) >= 0.25
d$red4 <- ifelse(!okS, NA, ifelse(mx > 0.5, dom,
                 ifelse(tri | top2 == "alta-baja", "heterogenea", ifelse(top2 == "baja-media", "media", "alta"))))
niv <- c(baja = 1, media = 2, alta = 3)

d$sss       <- lim(d$d01_01)
d$educ      <- lim(d$m01)
c15 <- as.numeric(d$c15)
d$ideol <- ifelse(c15 %in% 0:4, "Izquierda", ifelse(c15 == 5, "Centro", ifelse(c15 %in% 6:10, "Derecha", "Ninguna/NS")))
oe <- oesch_long[, c("id", "ola", "vert3")]
d$ocup <- c("NEET", "Bajo", "Medio", "Alto")[oe$vert3[match(paste(d$idencuesta, d$ola), paste(oe$id, oe$ola))]]
d$ocup[is.na(d$ocup)] <- "Sin info"

# 2. Origen, destino y tratamiento (nivel persona) --------------------------------------
o <- d[order(d$idencuesta, d$ola), ]
flujo <- c("Personas de la muestra original en olas con generador" = length(unique(o$idencuesta)))
o <- o[!is.na(o$red4) & !is.na(o$sss), ]
flujo["Con posicion de red y SSS en >= 1 ola"] <- length(unique(o$idencuesta))
o <- o[o$idencuesta %in% o$idencuesta[o$ola == 7], ]
flujo["Con posicion de red y SSS en 2023 (destino)"] <- length(unique(o$idencuesta))
o <- o[o$idencuesta %in% names(which(table(o$idencuesta) >= 2)), ]
flujo["  y en al menos una ola previa (origen)"] <- length(unique(o$idencuesta))
first <- o[!duplicated(o$idencuesta), ]   # primera ola con red y SSS (2016, 2018 o 2021)
last  <- o[o$ola == 7, ]                  # destino: 2023 para todos
p <- data.frame(idencuesta = first$idencuesta, origen = first$red4, destino = last$red4[match(first$idencuesta, last$idencuesta)],
                ola_o = first$ola)
p$tratamiento <- with(p, ifelse(destino == origen, "Estable", ifelse(destino == "heterogenea", "Heterogenea",
                       ifelse(origen == "heterogenea", "Desde heterogenea",
                              ifelse(niv[destino] > niv[origen], "Ascendente", "Descendente")))))

# Resultado en la ola de destino; covariables en la ola de origen o fijas
ylast <- last[match(p$idencuesta, last$idencuesta), ]
yfirst <- first[match(p$idencuesta, first$idencuesta), ]
p$sss_d   <- ylast$sss
p$sss_o   <- yfirst$sss
p$educ_o  <- factor(cut(yfirst$educ, c(0, 3, 5, 7, 10), labels = c("Basica o menos", "Media", "Tecnica", "Universitaria")))
# Clase Oesch 3 niveles + NEET (prod_prep-oesch.R). "Sin info" (ocupacion no codificable o
# sin actividad principal; no son NEET) queda como NA y se excluye.
p$ocup_o  <- factor(ifelse(yfirst$ocup == "Sin info", NA, yfirst$ocup), levels = c("Bajo", "Medio", "Alto", "NEET"))
p$ideol_o <- factor(yfirst$ideol, levels = c("Ninguna/NS", "Izquierda", "Centro", "Derecha"))
p$lvol_o  <- log1p(yfirst$vol_total)
p$edad_o  <- (lim(yfirst$m0_edad) - 45) / 10   # decadas, centrada en 45 anos
p$mujer   <- as.integer(lim(yfirst$m0_sexo) == 2)
p$ola_o   <- factor(ifelse(p$ola_o == 1, "2016", "2018/2021"))   # largo de la ventana hasta 2023 (2018: 72, 2021: 11)

pers <- function(v, f = function(x) x[!is.na(x)][1]) tapply(lim(df[[v]]), df$idencuesta, f)[as.character(p$idencuesta)]
educ_par <- function(x) factor(ifelse(is.na(x), "Sin dato", ifelse(x <= 3, "Basica o menos", ifelse(x <= 5, "Media", "Superior"))),
                               levels = c("Basica o menos", "Media", "Superior", "Sin dato"))
ep <- pers("m27"); em <- pers("m28")
p$educ_padres <- educ_par(ifelse(is.na(ep) & is.na(em), NA, pmax(ep, em, na.rm = TRUE)))   # maximo educacional de los padres
p$indigena   <- as.integer(pers("m53", function(x) any(x %in% 1:9)) == 1)
com <- tapply(df$comuna_cod, df$idencuesta, function(x) x[!is.na(x)][1])
p$comuna0 <- com[as.character(p$idencuesta)]

X <- c("mujer", "edad_o", "I(edad_o^2)", "indigena", "educ_padres",
       "sss_o", "educ_o", "ocup_o", "ideol_o", "lvol_o", "ola_o")
xvars <- c("mujer", "edad_o", "indigena", "educ_padres", "sss_o", "educ_o", "ocup_o", "ideol_o", "lvol_o", "ola_o")
perdidos <- colSums(is.na(p[, c(xvars, "sss_d")])); perdidos <- perdidos[perdidos > 0]
p <- p[complete.cases(p[, c(xvars, "sss_d")]), ]
flujo["Con covariables completas"] <- nrow(p)
# Soporte comun: ninguna persona estable en red baja tiene clase Oesch media o alta en el
# origen (0 casos), por lo que no hay contrafactual observable para esos tratados (positividad).
# Se excluyen; el ATT desde red baja es para personas de clase baja o NEET.
sop <- !(p$origen == "baja" & p$ocup_o %in% c("Medio", "Alto"))
p <- p[sop, ]
flujo["Sin red baja + clase Oesch media/alta (soporte comun; muestra analitica)"] <- nrow(p)
flujo["  de ellas, con origen baja, media o alta (contrastes)"] <- sum(p$origen != "heterogenea")
cat("Flujo de la muestra (personas):\n"); print(flujo)
cat("Casos perdidos por covariable antes del filtro:\n"); print(perdidos)

cat("Ola de origen:\n"); print(table(p$ola_o))
cat("Personas:", nrow(p), "\n\nOrigen x destino:\n")
print(addmargins(table(origen = factor(p$origen, levels = c(names(niv), "heterogenea")),
                       destino = factor(p$destino, levels = c(names(niv), "heterogenea")))))
cat("\nTratamiento por origen:\n"); print(table(origen = p$origen, tratamiento = p$tratamiento))
cat("\nSSS en la ola de destino por origen y tratamiento (bruto):\n")
print(round(tapply(p$sss_d, list(p$origen, p$tratamiento), mean), 2))

# Parte 1: probabilidad de cada trayectoria, por origen -------------------------------------
origenes <- c("baja", "media", "alta")
trat_lv  <- c(baja = list(c("Estable", "Ascendente", "Heterogenea")),
              media = list(c("Estable", "Ascendente", "Descendente", "Heterogenea")),
              alta = list(c("Estable", "Descendente", "Heterogenea")))
fx <- as.formula(paste("trat ~", paste(X, collapse = " + ")))
sel <- list(); dat <- list()
for (j in origenes) {
  s <- p[p$origen == j, ]
  s$trat <- factor(s$tratamiento, levels = trat_lv[[j]])
  s$ocup_o <- droplevels(s$ocup_o)
  m <- multinom(fx, data = s, trace = FALSE, maxit = 1000, Hess = TRUE, model = TRUE, decay = 0.01)   # penalizacion leve
  pr <- predict(m, newdata = s, type = "probs")
  s$p_ref <- pr[, "Estable"]
  for (t in trat_lv[[j]][-1]) s[[paste0("p_", t)]] <- pr[, t]
  sel[[j]] <- m; dat[[j]] <- s
}
lab_x <- c(mujer = "Mujer", edad_o = "Edad (decadas, centrada)", `I(edad_o^2)` = "Edad^2", indigena = "Pueblo indigena",
           educ_padresMedia = "Padres: media", educ_padresSuperior = "Padres: superior", `educ_padresSin dato` = "Padres: sin dato",
           sss_o = "SSS propio (origen)",
           educ_oMedia = "Educacion: media", educ_oTecnica = "Educacion: tecnica", educ_oUniversitaria = "Educacion: universitaria",
           ocup_oMedio = "Clase Oesch: medio", ocup_oAlto = "Clase Oesch: alto", ocup_oNEET = "Clase Oesch: NEET", ideol_oIzquierda = "Pol.: izquierda", ideol_oCentro = "Pol.: centro",
           ideol_oDerecha = "Pol.: derecha", lvol_o = "Volumen de la red (log, origen)",
           `ola_o2018/2021` = "Origen 2018 o 2021 (ref. 2016)", `(Intercept)` = "Intercepto")
# multinom -> un modelo texreg por contraste (vs Estable), coeficientes en log-odds
tr_mn <- function(m, t) { cf <- summary(m)$coefficients; se <- summary(m)$standard.errors
  if (is.null(dim(cf))) { cf <- t(as.matrix(cf)); se <- t(as.matrix(se)); rownames(cf) <- rownames(se) <- levels(m$model[[1]])[2] }
  b <- cf[t, ]; e <- se[t, ]
  createTexreg(coef.names = names(b), coef = b, se = e, pvalues = 2 * pnorm(-abs(b / e)),
               gof.names = c("Num. personas (origen)"), gof = nrow(m$model), gof.decimal = FALSE) }
mods_sel <- list(); nm_sel <- character()
for (j in origenes) for (t in trat_lv[[j]][-1]) {
  mods_sel[[length(mods_sel) + 1]] <- tr_mn(sel[[j]], t); nm_sel <- c(nm_sel, paste0(t, " (desde ", j, ")")) }
args_sel <- list(l = mods_sel, custom.model.names = nm_sel, custom.coef.map = as.list(lab_x), digits = 2,
                 stars = c(.001, .01, .05, .1), symbol = "+",
                 custom.note = paste("%stars. Logit multinomial por red de origen; log-odds de cada trayectoria frente a mantener la red",
                                     "de origen (Estable). Variables previas al destino. Muestra original ELSOC 2016-2023."))
cat("\n\n### PARTE 1: probabilidad de cada trayectoria de red (vs. Estable), por origen ###\n")
do.call(screenreg, args_sel)
do.call(htmlreg, c(args_sel, file = here::here("other analysis/output/tables/table_causal_selection.html"),
                   caption = "Probabilidad de cada trayectoria de red segun variables previas (logit multinomial por origen).",
                   caption.above = TRUE))
cat("\nProbabilidad predicha promedio de cada trayectoria, por origen:\n")
for (j in origenes) { s <- dat[[j]]; pc <- grep("^p_", names(s), value = TRUE)
  cat(" ", j, ":", paste(sub("p_ref", "Estable", sub("p_", "", pc)), round(colMeans(s[, pc]), 3), sep = " = ", collapse = " | "), "\n") }

# Parte 2: efecto de cada trayectoria vs Estable, por origen ---------------------------------
smd <- function(x, g, w = rep(1, length(x))) {  # diferencia estandarizada (tratados vs ref)
  m1 <- weighted.mean(x[g == 1], w[g == 1]); m0 <- weighted.mean(x[g == 0], w[g == 0])
  (m1 - m0) / sqrt((var(x[g == 1]) + var(x[g == 0])) / 2) }
evalue <- function(b, se, sd_y) { calc <- function(est) { rr <- exp(0.91 * est / sd_y); rr <- ifelse(rr < 1, 1 / rr, rr)
  rr + sqrt(rr * (rr - 1)) }
  lo <- b - 1.96 * se; hi <- b + 1.96 * se
  c(E_punto = calc(b), E_ic = ifelse(lo <= 0 & hi >= 0, 1, calc(ifelse(b > 0, lo, hi)))) }
fy <- function(y, w = FALSE) as.formula(paste(y, "~ tr +", paste(X, collapse = " + ")))
res <- list(); bal <- list(); pesos_diag <- list()
for (j in origenes) for (t in trat_lv[[j]][-1]) for (y in "sss_d") {
  s <- dat[[j]][dat[[j]]$tratamiento %in% c("Estable", t) & !is.na(dat[[j]][[y]]), ]
  s$tr <- as.integer(s$tratamiento == t)
  ps <- s[[paste0("p_", t)]]
  s$w <- ifelse(s$tr == 1, 1, ps / s$p_ref)                                   # pesos ATT
  w_raw <- s$w[s$tr == 0]
  cap <- quantile(s$w[s$tr == 0], .99); s$w[s$tr == 0] <- pmin(s$w[s$tr == 0], cap)   # recorte p99
  s$w[s$tr == 0] <- s$w[s$tr == 0] * sum(s$tr == 1) / sum(s$w[s$tr == 0])     # normalizar
  if (y == "sss_d") {
    wr <- s$w[s$tr == 0]
    pesos_diag[[length(pesos_diag) + 1]] <- data.frame(origen = j, tratamiento = t, n_trat = sum(s$tr == 1), n_ref = sum(s$tr == 0),
      ps_trat_media = mean(ps[s$tr == 1]), ps_ref_media = mean(ps[s$tr == 0]),
      ps_ref_min = min(ps[s$tr == 0]), ps_ref_max = max(ps[s$tr == 0]),
      w_bruto_min = min(w_raw), w_bruto_mediana = median(w_raw), w_bruto_max = max(w_raw),
      corte_p99 = cap, n_recortados = sum(w_raw > cap),
      w_final_min = min(wr), w_final_mediana = median(wr), w_final_max = max(wr),
      n_efectivo_ref = sum(wr)^2 / sum(wr^2))
  }
  # Entropy balancing (Hainmueller 2012): estables reponderados para igualar las medias de X
  # de los tratados (ATT), sin modelo de propension; mismo contraste binario Estable vs t
  W <- weightit(as.formula(paste("tr ~", paste(X, collapse = " + "))), data = s, method = "ebal", estimand = "ATT")
  s$w_eb <- W$weights
  s$w_eb[s$tr == 0] <- s$w_eb[s$tr == 0] * sum(s$tr == 1) / sum(s$w_eb[s$tr == 0])   # normalizar igual que IPW
  raw <- lm(as.formula(paste(y, "~ tr")), s)
  ols <- lm(fy(y), s)
  dr  <- lm(fy(y), s, weights = w)
  ebr <- lm(fy(y), s, weights = w_eb)
  cl  <- function(m) coeftest(m, vcov = vcovCL(m, cluster = ~comuna0))["tr", 1:2]
  r <- rbind(bruto = cl(raw), mco = cl(ols), ipw_dr = cl(dr), eb_dr = cl(ebr))
  ev  <- evalue(r["ipw_dr", 1], r["ipw_dr", 2], sd(s[[y]]))
  evb <- evalue(r["eb_dr", 1], r["eb_dr", 2], sd(s[[y]]))
  res[[length(res) + 1]] <- data.frame(origen = j, tratamiento = t, resultado = ifelse(y == "sss_d", "SSS propio", "SSS hijos"),
    n_trat = sum(s$tr == 1), n_ref = sum(s$tr == 0), bruto = r[1, 1], ee_bruto = r[1, 2], mco = r[2, 1], ee_mco = r[2, 2],
    ipw = r[3, 1], ee_ipw = r[3, 2], E_punto = ev[1], E_ic = ev[2],
    eb = r[4, 1], ee_eb = r[4, 2], E_eb = evb[1], E_eb_ic = evb[2], row.names = NULL)
  if (y == "sss_d") {
    num <- c("mujer", "edad_o", "indigena", "sss_o", "lvol_o")
    mm <- model.matrix(~ educ_padres + educ_o + ocup_o + ideol_o + ola_o, s)[, -1]
    B <- cbind(s[, num], mm)
    B <- B[, sapply(B, function(x) var(x[s$tr == 1]) > 0 & var(x[s$tr == 0]) > 0), drop = FALSE]
    bal[[length(bal) + 1]] <- data.frame(origen = j, tratamiento = t,
      smd_max_antes = max(abs(sapply(B, smd, g = s$tr))), smd_max_despues = max(abs(sapply(B, smd, g = s$tr, w = s$w))),
      smd_sss_o_antes = smd(s$sss_o, s$tr), smd_sss_o_despues = smd(s$sss_o, s$tr, s$w),
      peso_max = max(s$w), n_efectivo_ref = sum(s$w[s$tr == 0])^2 / sum(s$w[s$tr == 0]^2),
      smd_max_eb = max(abs(sapply(B, smd, g = s$tr, w = s$w_eb))), peso_max_eb = max(s$w_eb),
      n_efectivo_ref_eb = sum(s$w_eb[s$tr == 0])^2 / sum(s$w_eb[s$tr == 0]^2))
  }
}
res <- do.call(rbind, res); bal <- do.call(rbind, bal); pesos_diag <- do.call(rbind, pesos_diag)
cat("\nDiagnostico de pesos ATT (grupo de referencia = Estable; tratados con peso 1):\n")
print(cbind(pesos_diag[, 1:4], round(pesos_diag[, -(1:4)], 3)), row.names = FALSE)
cat("\nN por resultado (personas con dependiente observada en la ola de destino):\n")
print(res[, c("origen", "tratamiento", "resultado", "n_trat", "n_ref")], row.names = FALSE)
st <- function(b, se) { p <- 2 * pnorm(-abs(b / se)); paste0(sprintf("%.2f", b), ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", "")))), sprintf(" (%.2f)", se)) }
tab <- data.frame(Origen = res$origen, Trayectoria = res$tratamiento,
                  `N tratados / estables` = paste(res$n_trat, res$n_ref, sep = " / "),
                  Bruto = st(res$bruto, res$ee_bruto), `MCO ajustado` = st(res$mco, res$ee_mco),
                  `IPW doblemente robusto` = st(res$ipw, res$ee_ipw),
                  `E-value IPW (punto / IC)` = sprintf("%.2f / %.2f", res$E_punto, res$E_ic),
                  `Entropy balancing doblemente robusto` = st(res$eb, res$ee_eb),
                  `E-value EB (punto / IC)` = sprintf("%.2f / %.2f", res$E_eb, res$E_eb_ic), check.names = FALSE)
cat("\n\n### PARTE 2: efecto de la trayectoria de red sobre el SSS (ATT vs. mantener la red de origen) ###\n")
print(tab, right = FALSE, row.names = FALSE)
cat("\nBalance de covariables (diferencias estandarizadas; < 0,1 = buen balance):\n"); print(cbind(bal[, 1:2], round(bal[, -(1:2)], 3)), row.names = FALSE)
writeLines(c(as.character(knitr::kable(tab, format = "html", caption = paste("Efecto de la trayectoria de red sobre el estatus social subjetivo propio",
             "(ATT frente a mantener la red de origen). ELSOC 2016-2023."))),
             paste("<p><small>Coeficientes con EE agrupados por comuna. + p<0,1; * p<0,05; ** p<0,01; *** p<0,001. Bruto: diferencia",
                   "simple; MCO: ajustado por covariables previas; IPW doblemente robusto: regresion ponderada con pesos ATT del",
                   "logit multinomial (recortados en p99) y covariables; entropy balancing doblemente robusto: pesos que igualan",
                   "exactamente las medias de las covariables de los estables a las de los tratados (Hainmueller 2012; WeightIt,",
                   "method = 'ebal', estimand = 'ATT') y covariables en la regresion. E-value: fuerza minima de un confusor no medido (razon de",
                   "riesgo) para anular el efecto puntual / el limite del IC.</small></p>")),
           here::here("other analysis/output/tables/table_causal_effects.html"))

# Figura: efectos IPW-DR
trat_es <- c(Ascendente = "Ascendente", Descendente = "Descendente", Heterogenea = "Hacia red heterogénea")
res$contraste <- paste0(trat_es[res$tratamiento], "\n(desde red ", res$origen, ")")
res$contraste <- factor(res$contraste, levels = rev(unique(res$contraste)))
res$tipo <- factor(res$tratamiento, levels = c("Ascendente", "Descendente", "Heterogenea"),
                   labels = c("Ascendente", "Descendente", "Hacia red heterogénea"))
fig <- rbind(data.frame(res[, c("contraste", "tipo")], est = res$ipw, ee = res$ee_ipw, metodo = "IPW"),
             data.frame(res[, c("contraste", "tipo")], est = res$eb, ee = res$ee_eb, metodo = "Entropy balancing"))
fig$metodo <- factor(fig$metodo, levels = c("Entropy balancing", "IPW"))
dg <- position_dodge(width = 0.55)
g <- ggplot(fig, aes(x = est, y = contraste, color = tipo, shape = metodo, group = metodo)) +
  geom_vline(xintercept = 0, color = "#8a8985", linewidth = 0.4) +
  geom_linerange(aes(xmin = est - 1.96 * ee, xmax = est + 1.96 * ee), linewidth = 0.8, position = dg) +
  geom_point(size = 2.6, fill = "#fcfcfb", stroke = 1.3, position = dg) +
  geom_text(aes(x = est + 1.96 * ee, label = sprintf("%.2f", est)), hjust = -0.2, size = 2.8, color = "#52514e",
            position = dg, show.legend = FALSE) +
  scale_shape_manual(values = c("IPW" = 21, "Entropy balancing" = 16), name = NULL) +
  scale_color_manual(values = c("Ascendente" = "#2a78d6", "Descendente" = "#eb6834", "Hacia red heterogénea" = "#1baf7a"), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(x = "Efecto sobre el SSS propio en 2023 (puntos de la escala 0–10), IC 95%", y = NULL,
       title = "Efecto de la trayectoria de red sobre el estatus social subjetivo",
       subtitle = paste("ATT frente a mantener la red de origen (Breen y Ermisch 2024).",
                        "\nIPW y entropy balancing doblemente robustos; covariables en la ola",
                        "\nde origen, incluido el SSS. ELSOC 2016–2023.")) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#e6e5e1", linewidth = 0.3), strip.text = element_text(face = "bold", hjust = 0),
        axis.text.y = element_text(color = "#0b0b0b"), legend.position = "top", legend.justification = "left",
        plot.title = element_text(face = "bold"), plot.title.position = "plot",
        plot.background = element_rect(fill = "#fcfcfb", color = NA))
ggsave(here::here("other analysis/output/images/figure_causal_effects.png"), g, width = 7.5, height = 6, dpi = 300, bg = "#fcfcfb")

# Analisis complementario: pasos de un nivel hacia red media (destino especifico) ---------
# "Ascendente desde baja" junta baja->media y baja->alta; "Descendente desde alta" junta
# alta->media y alta->baja. Aqui se separa el paso de un nivel (destino = media), como en
# Breen & Ermisch (tratamiento = destino k dado origen j). Contraste binario: destino media
# vs Estable en el mismo origen. IPW con logit binario (pesos ATT p/(1-p), recorte p99) y
# entropy balancing, ambos doblemente robustos. Los saltos largos (baja->alta, alta->baja)
# tienen muy pocos casos y solo se describen.
pasos <- list(c("baja", "media"), c("alta", "media"))
comp <- list(); bal_c <- list()
fps <- as.formula(paste("tr ~", paste(X, collapse = " + ")))
for (pp in pasos) for (y in "sss_d") {
  j <- pp[1]; k <- pp[2]
  s <- droplevels(p[p$origen == j & p$destino %in% c(j, k) & !is.na(p[[y]]), ])
  s$tr <- as.integer(s$destino == k)
  ps <- fitted(glm(fps, s, family = binomial))
  s$w <- ifelse(s$tr == 1, 1, ps / (1 - ps))
  cap <- quantile(s$w[s$tr == 0], .99); s$w[s$tr == 0] <- pmin(s$w[s$tr == 0], cap)
  s$w[s$tr == 0] <- s$w[s$tr == 0] * sum(s$tr == 1) / sum(s$w[s$tr == 0])
  s$w_eb <- weightit(fps, data = s, method = "ebal", estimand = "ATT")$weights
  s$w_eb[s$tr == 0] <- s$w_eb[s$tr == 0] * sum(s$tr == 1) / sum(s$w_eb[s$tr == 0])
  cl <- function(m) coeftest(m, vcov = vcovCL(m, cluster = ~comuna0))["tr", 1:2]
  r <- rbind(cl(lm(as.formula(paste(y, "~ tr")), s)), cl(lm(fy(y), s)),
             cl(lm(fy(y), s, weights = w)), cl(lm(fy(y), s, weights = w_eb)))
  comp[[length(comp) + 1]] <- data.frame(Contraste = paste0(j, " -> ", k, " vs. ", j, " estable"),
    `N tratados / estables` = paste(sum(s$tr == 1), sum(s$tr == 0), sep = " / "),
    Bruto = st(r[1, 1], r[1, 2]), `MCO ajustado` = st(r[2, 1], r[2, 2]),
    `IPW doblemente robusto` = st(r[3, 1], r[3, 2]),
    `Entropy balancing doblemente robusto` = st(r[4, 1], r[4, 2]),
    `E-value EB (punto / IC)` = do.call(sprintf, c("%.2f / %.2f", as.list(evalue(r[4, 1], r[4, 2], sd(s[[y]]))))),
    check.names = FALSE)
  if (y == "sss_d") {
    mm <- model.matrix(~ educ_padres + educ_o + ocup_o + ideol_o + ola_o, s)[, -1]
    B <- cbind(s[, c("mujer", "edad_o", "indigena", "sss_o", "lvol_o")], mm)
    B <- B[, sapply(B, function(x) var(x[s$tr == 1]) > 0 & var(x[s$tr == 0]) > 0), drop = FALSE]
    bal_c[[length(bal_c) + 1]] <- data.frame(contraste = paste(j, "->", k),
      smd_max_antes = max(abs(sapply(B, smd, g = s$tr))), smd_max_ipw = max(abs(sapply(B, smd, g = s$tr, w = s$w))),
      smd_max_eb = max(abs(sapply(B, smd, g = s$tr, w = s$w_eb))),
      n_ef_ipw = sum(s$w[s$tr == 0])^2 / sum(s$w[s$tr == 0]^2), n_ef_eb = sum(s$w_eb[s$tr == 0])^2 / sum(s$w_eb[s$tr == 0]^2))
  }
}
comp <- do.call(rbind, comp); bal_c <- do.call(rbind, bal_c)
cat("\n\n### COMPLEMENTARIO: pasos de un nivel hacia red media (vs. mantener la red de origen) ###\n")
print(comp, right = FALSE, row.names = FALSE)
cat("\nBalance y N efectivo de los estables:\n"); print(cbind(bal_c[1], round(bal_c[-1], 3)), row.names = FALSE)
cat("\nSaltos largos (solo descriptivo): SSS medio en 2023 y N\n")
for (pp in list(c("baja", "alta"), c("alta", "baja"))) {
  a <- p[p$origen == pp[1] & p$destino == pp[2], ]; b <- p[p$origen == pp[1] & p$destino == pp[1], ]
  cat(sprintf("  %s -> %s: SSS propio %.2f (n = %d) vs. %s estable %.2f (n = %d)\n", pp[1], pp[2],
              mean(a$sss_d), nrow(a), pp[1], mean(b$sss_d), nrow(b)))
}
writeLines(c(as.character(knitr::kable(comp, format = "html", caption = paste("Analisis complementario: efecto del paso de un nivel",
             "hacia red media (destino especifico), ATT frente a mantener la red de origen. ELSOC 2016-2023."))),
             paste("<p><small>Coeficientes con EE agrupados por comuna. + p<0,1; * p<0,05; ** p<0,01; *** p<0,001. IPW: logit binario",
                   "destino media vs. estable, pesos ATT recortados en p99; entropy balancing: WeightIt, method = 'ebal', estimand = 'ATT'.",
                   "Ambos con covariables en la regresion (doblemente robusto). Origen baja: solo clase Oesch baja o NEET (soporte comun).</small></p>")),
           here::here("other analysis/output/tables/table_causal_effects_steps.html"))
