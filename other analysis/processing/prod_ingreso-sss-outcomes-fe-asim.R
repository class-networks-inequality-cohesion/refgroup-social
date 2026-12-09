# FE simetrico y asimetrico (Allison 2019): estatus objetivo (ingreso del hogar o ISEI de la ----
# ocupacion) y estatus social subjetivo como predictores de confianza interpersonal, confianza en
# instituciones politicas, donacion, prestamo y voluntariado.
# Uso (desde la raiz): Rscript processing/prod_ingreso-sss-outcomes-fe-asim.R [linc|isei] [pond] [desbal]
#   Por defecto: sin ponderar y con panel balanceado. Para cada outcome se usan solo las olas en que
#     el outcome cubre al menos al 80% de los encuestados de la ola (p. ej., se excluye 2021 cuando el
#     item se aplico a una submuestra) y se retienen solo las personas con datos completos (outcome,
#     estatus objetivo, SSS, controles y predictor adicional) en todas esas olas desde su ingreso al
#     panel (2016 en la muestra original; 2018 en la de refresco).
#   desbal: panel desbalanceado (todas las olas con datos; personas con >= 2 olas validas); los
#     archivos de salida llevan el sufijo _desbal (table_<pre>_desbal_...).
#   pond: pondera todos los modelos con el ponderador longitudinal de la muestra completa
#     (ponderador_long_total); los archivos de salida llevan el sufijo _pond (table_<pre>_pond_...).
#   linc (default): ingreso del hogar equivalente real (log): m29; si falta, punto medio de
#     m30/m30b; tamano del hogar nhogar1 (2016), m46_nhogar (2017), m54 (2018-2023; 2022 imputado
#     de 2021 o 2023); escala (n + 1) / 2; IPC 2023 = 100. Olas 2016-2023.
#   isei: ISEI-08 de la ocupacion actual del entrevistado (oesch_long$isei, en unidades de 10
#     puntos). Solo existe para quienes trabajan (m02 = 1, 2, 3) y en las olas con ocupacion
#     codificada (2016, 2018, 2021, 2023); la variacion intra-persona proviene de cambios de
#     ocupacion entre olas en que la persona trabaja.
# Outcomes (mismas definiciones que prod_sss-ingreso-fe-asim.R):
#   confianza  : indice de confianza interpersonal (1-3), promedio de c02, c03, c04 (1 = baja
#                confianza, 2 = depende, 3 = alta confianza); se exigen los tres items
#   inst_pol   : confianza en instituciones politicas (1-5), promedio de gobierno, partidos,
#                Congreso y Presidente/a (c05_01, c05_02, c05_07, c05_08); se exigen los cuatro
#   ayuda_econ : dono dinero a caridad (c07_05; 1 = nunca, 2 = una o dos veces, 3 = mas de dos)
#   presta     : presto $10.000 o mas (c07_06; misma escala)
#   volunt     : hizo voluntariado (c07_04; misma escala). La bateria c07 no se aplico en 2022.
#   mjp        : preferencias por justicia de mercado (1-5) = promedio de "es justo que personas de
#                mayores ingresos tengan mejores pensiones (d02_01), educacion (d02_02) y salud
#                (d02_03)" (1 = totalmente en desacuerdo, 5 = totalmente de acuerdo); se exigen los
#                tres items. mjp_pen, mjp_edu, mjp_sal: cada item por separado. No se aplico en 2021.
#   desig      : "las diferencias de ingreso son demasiado grandes" (c18_11; 1 = totalmente en
#                desacuerdo, 5 = totalmente de acuerdo). Todas las olas.
#   merit      : percepcion de meritocracia (1-5) = promedio de "las personas son recompensadas por
#                sus esfuerzos" (c18_09) y "... por su inteligencia y habilidad" (c18_10); se exigen
#                ambos. merit_esf, merit_int: cada item por separado. Todas las olas.
#   Cohesion horizontal (relaciones entre individuos y grupos), ademas de confianza, ayuda_econ,
#   presta y volunt:
#   Actitudes
#     conf_vec   : confianza en los vecinos (t01; 1 = muy poco, 5 = mucho). Todas las olas.
#     pert_barr  : pertenencia al barrio (1-5), promedio de t02_01-t02_04 (barrio ideal, integrado,
#                  identificacion con la gente, parte de mi); se exigen los cuatro. Sin 2021.
#     sociab_barr: sociabilidad percibida del barrio (1-5), promedio de t03_01-t03_04 (facil hacer
#                  amigos, gente sociable, cordial, colaboradora); se exigen los cuatro. Sin 2021.
#     conf_exo   : confianza en exogrupos (1-5), promedio de c06_04-c06_06 (homosexuales, mapuche,
#                  inmigrantes); se exigen los tres. Solo 2016, 2018 y 2022.
#     simp_mig   : simpatia por migrantes peruanos/haitianos/venezolanos (r09; 1-5). Todas las olas.
#     amen_mig   : amenaza percibida por migrantes (1-5), promedio de r12_03 (Chile pierde su
#                  identidad) y r12_04 (aumenta el desempleo); mayor = mas amenaza. Todas las olas.
#   Conductas (bateria c07: 1 = nunca, 2 = una o dos veces, 3 = mas de dos veces; sin 2022)
#     sociab     : sociabilidad informal (1-3), promedio de c07_01 (visito a un vecino) y c07_03
#                  (amigos lo visitaron); se exigen ambos.
#     apoyo      : apoyo interpersonal (1-3), promedio de c07_07 (converso con una persona con
#                  problemas) y c07_08 (ayudo a alguien a conseguir trabajo); se exigen ambos.
#     reunion    : asistio a reunion sobre temas comunitarios (c07_02; 1-3).
#     memb       : n de membresias activas en organizaciones (c12_01-c12_08 = 3; 0-8). Solo 2016,
#                  2018, 2022 y 2023.
#     cont_mig   : frecuencia de contacto con migrantes (r06; 1 = nunca, 5 = siempre). Sin 2021.
# Estatus social subjetivo (SSS, d01_01, 0-10).
# Controles: universitaria completa o mas (m01 = 9, 10); con ingreso, ademas fuera del mercado
#   laboral (m02 = 4, 5, 7, 8, 9; ref.: trabaja o desempleado buscando). Con ISEI todos trabajan,
#   por lo que ese control no aplica.
# Descomposicion asimetrica (estatus objetivo y SSS): D = x_t - x_t-1 (ola previa observada; 0 en
#   la primera); G+ = suma acumulada de max(D, 0); G- = suma acumulada de max(-D, 0). Simetria:
#   b+ + b- = 0.
# Modelos (EF de persona y ola; EE agrupados por persona; todos con controles y en la misma muestra:
#   outcome, estatus objetivo, SSS y controles validos; personas con >= 2 olas validas; muestras
#   original y refresco):
#   (1) estatus objetivo simetrico
#   (2) estatus objetivo simetrico + SSS
#   (3) estatus objetivo asimetrico
#   (4) estatus objetivo asimetrico + SSS
#   (5) estatus objetivo asimetrico + SSS asimetrico
# Prueba de leads del SSS (causalidad inversa) para donacion e instituciones politicas: se agrega
#   el cambio del SSS hacia la ola siguiente observada (simetrico) o la subida y bajada futuras
#   (asimetrico). Si el SSS futuro predice el outcome actual, el outcome anticipa o produce el SSS.
#   Muestra con ola siguiente (se pierde la ultima ola de cada persona); modelos sin leads
#   reestimados en la misma muestra.
# Interaccion estatus objetivo x SSS para meritocracia (merit, merit_esf, merit_int), misma muestra:
#   (1) simetrico sin interaccion; (2) simetrico con interaccion (ambos centrados en la media de la
#   muestra); (3) asimetrico sin interaccion (= modelo 5); (4) asimetrico con los cuatro productos
#   G+/G- de estatus objetivo x G+/G- de SSS. Wald conjunto de los cuatro productos = 0.
# Leads de estatus objetivo y SSS para meritocracia (merit, merit_esf, merit_int), muestra con ola
#   siguiente: (1) simetrico; (2) + cambio futuro de estatus objetivo y de SSS; (3) asimetrico;
#   (4) + subida y bajada futuras de estatus objetivo y de SSS. Wald de leads por separado para
#   estatus objetivo y SSS.
# Meritocracia percibida (merit) como predictor de justicia de mercado (mjp, mjp_pen, mjp_edu,
#   mjp_sal); muestra comun con merit valido (sin 2021):
#   (1) merit simetrico; (2) estatus objetivo + SSS + merit simetricos; (3) merit asimetrico;
#   (4) estatus objetivo, SSS y merit asimetricos.
#   Leads de merit (muestra con ola siguiente observada; 2020 -> 2022 porque 2021 no tiene mjp):
#   (1) simetrico; (2) + cambio futuro de merit; (3) asimetrico; (4) + subida y bajada futuras de
#   merit. Todos con estatus objetivo y SSS (simetricos en 1-2, asimetricos en 3-4).
#   Output: table_<pre>_sss_merit_<outcome>.html y table_<pre>_sss_merit_leads_<outcome>.html
# Output (pre = ingreso | isei): output/tables/table_<pre>_sss_fe_asim_<outcome>.html,
#   table_<pre>_sss_fe_asim_resumen.html, table_<pre>_sss_leads_<outcome>.html y
#   table_<pre>_sss_interaccion_<outcome>.html

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, fixest, knitr)
args <- commandArgs(trailingOnly = TRUE)
X <- args[1]; if (is.na(X)) X <- "linc"
stopifnot(X %in% c("linc", "isei"), all(args[-1] %in% c("pond", "desbal")))
W   <- "pond" %in% args
BAL <- !"desbal" %in% args
wt <- if (W) ~pond else NULL

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
d0 <- elsoc_long_2016_2023
miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))

# Estatus objetivo ----------------------------------------------------------------------------
if (X == "linc") {
  m30_mid  <- c(110000, 251000, 305000, 355000, 400000, 445000, 490000, 535000, 585000, 640000, 700000,
                765000, 845000, 935000, 1040000, 1180000, 1375000, 1670000, 2275000, 3897232)
  m30b_mid <- c(125000, 300000, 400000, 575000, 2941412)
  inc  <- lim(d0$m29)
  f30  <- is.na(inc) & lim(d0$m30) %in% 1:20;  inc[f30]  <- m30_mid[lim(d0$m30)[f30]]
  f30b <- is.na(inc) & lim(d0$m30b) %in% 1:5;  inc[f30b] <- m30b_mid[lim(d0$m30b)[f30b]]
  nh <- ifelse(d0$ola == 1, lim(d0$nhogar1), ifelse(d0$ola == 2, lim(d0$m46_nhogar), lim(d0$m54)))
  nh[nh <= 0] <- NA
  key <- function(o) match(paste(d0$idencuesta, o), paste(d0$idencuesta, d0$ola))
  i6 <- which(d0$ola == 6 & is.na(nh))
  nh[i6] <- nh[key(5)[i6]]; i6 <- i6[is.na(nh[i6])]; nh[i6] <- nh[key(7)[i6]]
  cpi <- c(74.54, 76.56, 78.31, 78.31, 82.75, 88.69, 100)[d0$ola]
  d0$linc <- log(inc / ((nh + 1) / 2) / cpi * 100); d0$linc[!is.finite(d0$linc)] <- NA
} else {
  load(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))
  d0 <- d0[d0$ola %in% c(1, 3, 5, 7), ]
  d0$isei <- oesch_long$isei[match(paste(d0$idencuesta, d0$ola), paste(oesch_long$id, oesch_long$ola))] / 10
}

# SSS, outcomes y controles -------------------------------------------------------------------
d0$sss  <- lim(d0$d01_01)
d0$pond <- d0$ponderador_long_total
rec <- function(v, a) { z <- lim(d0[[v]]); a[match(z, 1:3)] }
d0$confianza  <- rowMeans(cbind(rec("c02", c(3, 1, 2)), rec("c03", c(3, 1, 2)), rec("c04", c(1, 3, 2))))
d0$inst_pol   <- rowMeans(sapply(c("c05_01", "c05_02", "c05_07", "c05_08"), function(v) lim(d0[[v]])))
d0$ayuda_econ <- lim(d0$c07_05)
d0$presta     <- lim(d0$c07_06)
d0$volunt     <- lim(d0$c07_04)
d0$mjp_pen <- lim(d0$d02_01); d0$mjp_edu <- lim(d0$d02_02); d0$mjp_sal <- lim(d0$d02_03)
d0$mjp     <- rowMeans(d0[, c("mjp_pen", "mjp_edu", "mjp_sal")])
d0$desig   <- lim(d0$c18_11)
d0$merit_esf <- lim(d0$c18_09); d0$merit_int <- lim(d0$c18_10)
d0$merit     <- rowMeans(d0[, c("merit_esf", "merit_int")])
idx <- function(v) rowMeans(sapply(v, function(x) lim(d0[[x]])))
d0$conf_vec    <- lim(d0$t01)
d0$pert_barr   <- idx(paste0("t02_0", 1:4))
d0$sociab_barr <- idx(paste0("t03_0", 1:4))
d0$conf_exo    <- idx(paste0("c06_0", 4:6))
d0$simp_mig    <- lim(d0$r09)
d0$amen_mig    <- idx(c("r12_03", "r12_04"))
d0$sociab      <- idx(c("c07_01", "c07_03"))
d0$apoyo       <- idx(c("c07_07", "c07_08"))
d0$reunion     <- lim(d0$c07_02)
d0$memb        <- rowSums(sapply(paste0("c12_0", 1:8), function(x) lim(d0[[x]]) == 3))
d0$cont_mig    <- lim(d0$r06)
m01 <- lim(d0$m01); d0$univ <- ifelse(m01 %in% 1:10, as.integer(m01 >= 9), NA)
m02 <- lim(d0$m02); d0$fuera_lab <- ifelse(m02 %in% c(1, 2, 3, 6), 0L, ifelse(m02 %in% c(4, 5, 7, 8, 9), 1L, NA))
ctl_v <- if (X == "linc") c("univ", "fuera_lab") else "univ"
ctl   <- paste(ctl_v, collapse = " + ")

ys <- c(confianza = "Índice de confianza interpersonal (1-3)", inst_pol = "Confianza en instituciones políticas (1-5)",
        ayuda_econ = "Ayuda económica: donó dinero a caridad (1-3)", presta = "Prestó $10.000 o más (1-3)",
        volunt = "Voluntariado (1-3)", mjp = "Preferencias por justicia de mercado (1-5)",
        mjp_pen = "Justicia de mercado: pensiones (1-5)", mjp_edu = "Justicia de mercado: educación (1-5)",
        mjp_sal = "Justicia de mercado: salud (1-5)",
        desig = "Diferencias de ingreso demasiado grandes (1-5)",
        merit = "Percepción de meritocracia (1-5)",
        merit_esf = "Meritocracia: recompensa al esfuerzo (1-5)",
        merit_int = "Meritocracia: recompensa a la inteligencia (1-5)",
        conf_vec = "Confianza en los vecinos (1-5)", pert_barr = "Pertenencia al barrio (1-5)",
        sociab_barr = "Sociabilidad percibida del barrio (1-5)", conf_exo = "Confianza en exogrupos (1-5)",
        simp_mig = "Simpatía por migrantes (1-5)", amen_mig = "Amenaza percibida por migrantes (1-5)",
        sociab = "Sociabilidad informal: visitas (1-3)", apoyo = "Apoyo interpersonal (1-3)",
        reunion = "Asistió a reunión comunitaria (1-3)", memb = "Membresías activas en organizaciones (0-8)",
        cont_mig = "Contacto con migrantes (1-5)")
coh <- list(Actitudes = c("confianza", "conf_vec", "pert_barr", "sociab_barr", "conf_exo", "simp_mig", "amen_mig"),
            Conductas = c("sociab", "apoyo", "ayuda_econ", "presta", "volunt", "reunion", "memb", "cont_mig"))
pre   <- paste0(c(linc = "ingreso", isei = "isei")[[X]], if (W) "_pond" else "", if (!BAL) "_desbal" else "")
nomX  <- c(linc = "Ingreso del hogar (log)", isei = "ISEI de la ocupación (/10)")[[X]]
cortoX <- c(linc = "ingreso", isei = "ISEI")[[X]]

prepara <- function(y, extra = NULL) {
  d <- d0[complete.cases(d0[, c(y, X, "sss", extra, ctl_v)]), ]
  if (BAL) {                                                               # panel balanceado
    cob <- tapply(complete.cases(d0[, c(y, extra)]), d0$ola, mean)          # cobertura del outcome por ola
    olas_y <- as.numeric(names(cob)[cob >= .8])
    d <- d[d$ola %in% olas_y, ]
    req <- sapply(ifelse(d$muestra == 1, 1, 3), function(e) sum(olas_y >= e))  # olas exigidas segun ingreso
    d <- d[ave(d$ola, d$idencuesta, FUN = length) == req & req >= 2, ]
  } else {
    d <- d[d$idencuesta %in% names(which(table(d$idencuesta) >= 2)), ]
  }
  d <- d[order(d$idencuesta, d$ola), ]
  first <- c(TRUE, d$idencuesta[-1] != d$idencuesta[-nrow(d)])
  last  <- c(d$idencuesta[-1] != d$idencuesta[-nrow(d)], TRUE)
  for (x in c(X, "sss", extra)) {
    dk <- c(NA, diff(d[[x]])); dk[first] <- 0
    d[[paste0("gp_", x)]] <- ave(pmax(dk, 0), d$idencuesta, FUN = cumsum)
    d[[paste0("gm_", x)]] <- ave(pmax(-dk, 0), d$idencuesta, FUN = cumsum)
    nx <- c(dk[-1], NA); nx[last] <- NA                                  # cambio hacia la ola siguiente observada
    d[[paste0("ld_", x)]] <- nx
    d[[paste0("lp_", x)]] <- pmax(nx, 0); d[[paste0("lm_", x)]] <- pmax(-nx, 0)
  }
  d
}

star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
sim  <- function(z, x) {
  a <- paste0("gp_", x); b <- paste0("gm_", x)
  if (!a %in% names(coef(z))) return(c(NA, NA, NA))
  V <- vcov(z); s <- coef(z)[a] + coef(z)[b]; e <- sqrt(V[a, a] + V[b, b] + 2 * V[a, b])
  c(s, e, 2 * pnorm(-abs(s / e)))
}
vars <- c(X, paste0("gp_", X), paste0("gm_", X), "sss", "gp_sss", "gm_sss", ctl_v)
lab  <- c(nomX, paste("Ganancias de", cortoX), paste("Pérdidas de", cortoX),
          "Estatus social subjetivo (0-10)", "Ganancias de SSS", "Pérdidas de SSS",
          c(univ = "Universitaria completa o más", fuera_lab = "Fuera del mercado laboral")[ctl_v])
txtX <- c(linc = paste("Ingreso del hogar equivalente real en log (m29; si falta, punto medio de tramos m30/m30b; escala",
                       "(n + 1) / 2; IPC 2023 = 100). Olas 2016-2023 con el outcome disponible (donación, préstamo y",
                       "voluntariado sin 2022; justicia de mercado sin 2021). Controles: universitaria completa o más; fuera del mercado laboral (ref.:",
                       "ocupado o desempleado buscando trabajo)."),
          isei = paste("ISEI-08 de la ocupación actual (en unidades de 10 puntos); solo personas que trabajan, en las",
                       "olas con ocupación codificada (2016, 2018, 2021, 2023). Control: universitaria completa o más."))[[X]]
if (W) txtX <- paste(txtX, "Modelos ponderados con el ponderador longitudinal de la muestra completa (ponderador_long_total).")
txtX <- paste(txtX, if (BAL) paste("Panel balanceado: olas en que el outcome cubre al menos al 80% de los encuestados; personas",
                                   "con datos completos en todas esas olas desde su ingreso al panel (2016 muestra original; 2018 refresco).")
                    else "Panel desbalanceado: personas con al menos dos olas válidas.")
nota <- paste("<p><small>Coeficientes con EE agrupados por persona entre paréntesis. + p<0,1; * p<0,05; ** p<0,01;",
  "*** p<0,001.", txtX, "Estatus social subjetivo: d01_01 (0-10). Ganancias (pérdidas) = suma acumulada de",
  "los aumentos (disminuciones, en valor absoluto) respecto de la ola previa observada; 0 en la primera ola válida",
  "(Allison 2019); un coeficiente negativo de pérdidas indica que perder baja el outcome. Simetría: prueba de",
  "b+ + b- = 0. Muestras original y refresco; muestra común a los cinco modelos.</small></p>")

res <- list()
for (y in names(ys)) {
  d <- prepara(y)
  f <- function(rhs) as.formula(paste(y, "~", rhs, "+", ctl, "| idencuesta + ola"))
  gX <- paste0("gp_", X, " + gm_", X)
  m <- list(`(1)` = feols(f(X), d, cluster = ~idencuesta, weights = wt),
            `(2)` = feols(f(paste(X, "+ sss")), d, cluster = ~idencuesta, weights = wt),
            `(3)` = feols(f(gX), d, cluster = ~idencuesta, weights = wt),
            `(4)` = feols(f(paste(gX, "+ sss")), d, cluster = ~idencuesta, weights = wt),
            `(5)` = feols(f(paste(gX, "+ gp_sss + gm_sss")), d, cluster = ~idencuesta, weights = wt))
  cat("\n\n==================== ", y, " ====================\n")
  cat("Muestra: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")
  print(table(ola = d$ola))
  dw <- function(v) sd(d[[v]] - ave(d[[v]], d$idencuesta))
  cat("DE intra-persona: outcome =", round(dw(y), 3), "|", X, "=", round(dw(X), 3), "| SSS =", round(dw("sss"), 3),
      "| r intra", X, "-SSS =", round(cor(d[[X]] - ave(d[[X]], d$idencuesta), d$sss - ave(d$sss, d$idencuesta)), 3),
      "| % personas con cambio en", X, "=", round(100 * mean(tapply(d[[X]], d$idencuesta, function(z) length(unique(z)) > 1)), 1), "\n")
  print(etable(m, digits = 4, se.below = TRUE))
  cat(sprintf("Cambio del coef. de %s al agregar SSS: %.4f -> %.4f (%.0f%%)\n", X,
              coef(m[[1]])[X], coef(m[[2]])[X], 100 * (coef(m[[2]])[X] / coef(m[[1]])[X] - 1)))
  for (nm in c("(3)", "(4)", "(5)")) for (x in c(X, "sss")) {
    r <- sim(m[[nm]], x); if (!is.na(r[1])) cat(sprintf("  simetria %s %-4s: %.4f (%.4f) p = %.3f\n", nm, x, r[1], r[2], r[3]))
  }
  filas <- do.call(rbind, lapply(seq_along(vars), function(i) {
    v <- vars[i]
    b <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
    s <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
    rbind(c(lab[i], b), c("", s))
  }))
  ps <- function(x) sapply(m, function(z) { r <- sim(z, x); if (is.na(r[1])) "" else sprintf("%.3f", r[3]) })
  pie <- rbind(c(cortoX, "Simétrico", "Simétrico", "Asimétrico", "Asimétrico", "Asimétrico"),
               c("SSS", "No", "Simétrico", "No", "Simétrico", "Asimétrico"),
               c("Controles", rep("Sí", 5)),
               c("EF persona y ola", rep("Sí", 5)),
               c(paste("Simetría", cortoX, "(p)"), ps(X)),
               c("Simetría SSS (p)", ps("sss")),
               c("Media del outcome", rep(sprintf("%.3f", mean(d[[y]])), 5)),
               c("Observaciones", sapply(m, nobs)),
               c("Personas", sapply(m, function(z) length(unique(d$idencuesta[obs(z)])))),
               c("R2 intra", sapply(m, function(z) sprintf("%.4f", r2(z, "wr2")))))
  tab <- as.data.frame(rbind(filas, pie)); names(tab) <- c("", names(m))
  writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE, align = c("l", rep("c", 5)),
               caption = paste0(ys[[y]], ", ", tolower(nomX), " y estatus social subjetivo: efectos fijos simétricos y asimétricos (persona y ola)."))),
               nota), here::here(paste0("other analysis/output/tables/table_", pre, "_sss_fe_asim_", y, ".html")))
  res[[y]] <- m
}

# Resumen -------------------------------------------------------------------------------------
cel <- function(z, v) if (v %in% names(coef(z))) sprintf("%.3f%s<br>(%.3f)", coef(z)[v], star(pvalue(z)[v]), se(z)[v]) else ""
rs <- do.call(rbind, lapply(names(ys), function(y) {
  m <- res[[y]]
  c(ys[[y]], cel(m[[1]], X), cel(m[[2]], X), cel(m[[2]], "sss"),
    cel(m[[4]], paste0("gp_", X)), cel(m[[4]], paste0("gm_", X)), sprintf("%.3f", sim(m[[4]], X)[3]),
    cel(m[[5]], "gp_sss"), cel(m[[5]], "gm_sss"), sprintf("%.3f", sim(m[[5]], "sss")[3]), nobs(m[[1]]))
}))
colnames(rs) <- c("Outcome", paste("(1)", cortoX), paste("(2)", cortoX, "| SSS"), paste("(2) SSS |", cortoX),
                  paste("(4) Ganancias", cortoX), paste("(4) Pérdidas", cortoX), paste("(4) Simetría", cortoX, "(p)"),
                  "(5) Ganancias SSS", "(5) Pérdidas SSS", "(5) Simetría SSS (p)", "N")
writeLines(c(as.character(kable(as.data.frame(rs), format = "html", row.names = FALSE, escape = FALSE,
             caption = paste("Resumen:", tolower(nomX), "y estatus social subjetivo sobre confianza y ayuda (EF de persona y ola; con controles)."))),
             nota), here::here(paste0("other analysis/output/tables/table_", pre, "_sss_fe_asim_resumen.html")))

# Resumen cohesion horizontal (actitudes y conductas) -------------------------------------------
fila <- function(y) {
  m <- res[[y]]; d <- prepara(y)
  c(ys[[y]], cel(m[[2]], X), cel(m[[2]], "sss"),
    cel(m[[5]], paste0("gp_", X)), cel(m[[5]], paste0("gm_", X)), sprintf("%.3f", sim(m[[5]], X)[3]),
    cel(m[[5]], "gp_sss"), cel(m[[5]], "gm_sss"), sprintf("%.3f", sim(m[[5]], "sss")[3]),
    sprintf("%.2f", sd(d[[y]] - ave(d[[y]], d$idencuesta))), nobs(m[[1]]), paste(sort(unique(d$ola)), collapse = ","))
}
rc <- do.call(rbind, lapply(names(coh), function(g) rbind(c(paste0("<b>", g, "</b>"), rep("", 11)), t(sapply(coh[[g]], fila)))))
colnames(rc) <- c("Outcome", paste("(2)", cortoX), "(2) SSS", paste("(5) Ganancias", cortoX), paste("(5) Pérdidas", cortoX),
                  paste("(5) Simetría", cortoX, "(p)"), "(5) Ganancias SSS", "(5) Pérdidas SSS", "(5) Simetría SSS (p)",
                  "DE intra outcome", "N", "Olas")
cat("\n\n==================== RESUMEN COHESION HORIZONTAL ====================\n")
print(gsub("<br>", " ", gsub("</?b>", "", rc[, c(1:9, 11)])), quote = FALSE)
writeLines(c(as.character(kable(as.data.frame(rc), format = "html", row.names = FALSE, escape = FALSE,
             caption = paste("Cohesión social horizontal:", tolower(nomX), "y estatus social subjetivo (EF de persona y ola; con controles)."))),
             sub("</small></p>", paste("Modelo (2): ", tolower(nomX), " y SSS simétricos; modelo (5): ambos asimétricos.",
                 "Olas: 1 = 2016 ... 7 = 2023. Definiciones de los outcomes en el encabezado del script.</small></p>"), nota)),
           here::here(paste0("other analysis/output/tables/table_", pre, "_sss_cohesion_horizontal.html")))

# Prueba de leads del SSS: donacion e instituciones politicas -----------------------------------
nota_l <- paste("<p><small>Coeficientes con EE agrupados por persona entre paréntesis. + p<0,1; * p<0,05; ** p<0,01;",
  "*** p<0,001. Prueba de leads: se agrega el cambio del SSS hacia la ola siguiente observada (simétrico) o la subida",
  "y la bajada futuras del SSS (asimétrico). Si el SSS futuro predice el outcome actual, el outcome anticipa o produce",
  "el SSS (causalidad inversa). Muestra: personas-ola con una ola siguiente observada (se pierde la última ola de cada",
  "persona); los modelos sin leads se reestiman en la misma muestra. Todos los modelos incluyen",
  paste0(tolower(nomX), ","), "controles y EF de persona y ola. Subidas (bajadas) de SSS = suma acumulada de los aumentos",
  "(disminuciones, en valor absoluto) respecto de la ola previa observada.", txtX, "</small></p>")
vl <- c("sss", "ld_sss", "gp_sss", "gm_sss", "lp_sss", "lm_sss", X)
ll <- c("SSS (0-10)", "Lead: cambio futuro de SSS", "Subidas de SSS", "Bajadas de SSS",
        "Lead: subida futura de SSS", "Lead: bajada futura de SSS", nomX)
for (y in c("ayuda_econ", "inst_pol")) {
  d <- prepara(y); d <- d[!is.na(d$ld_sss), ]
  f <- function(rhs) as.formula(paste(y, "~", rhs, "+", X, "+", ctl, "| idencuesta + ola"))
  m <- list(`(1)` = feols(f("sss"), d, cluster = ~idencuesta, weights = wt),
            `(2)` = feols(f("sss + ld_sss"), d, cluster = ~idencuesta, weights = wt),
            `(3)` = feols(f("gp_sss + gm_sss"), d, cluster = ~idencuesta, weights = wt),
            `(4)` = feols(f("gp_sss + gm_sss + lp_sss + lm_sss"), d, cluster = ~idencuesta, weights = wt))
  cat("\n\n==================== LEADS SSS:", y, "====================\n")
  cat("Muestra con ola siguiente: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")
  print(table(ola = d$ola))
  print(etable(m, digits = 4, se.below = TRUE, keep = paste0("sss|", X)))
  w <- function(z, pat) if (any(grepl(pat, names(coef(z))))) sprintf("%.3f", wald(z, keep = pat, print = FALSE)$p) else ""
  cat("Wald leads = 0: simetrico", w(m[[2]], "^ld_sss"), "| asimetrico", w(m[[4]], "^l[pm]_sss"), "\n")
  filas <- do.call(rbind, lapply(seq_along(vl), function(i) {
    v <- vl[i]
    b <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
    s <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
    rbind(c(ll[i], b), c("", s))
  }))
  pie <- rbind(c("SSS", "Simétrico", "Simétrico + lead", "Asimétrico", "Asimétrico + leads"),
               c("Wald leads = 0 (p)", "", w(m[[2]], "^ld_sss"), "", w(m[[4]], "^l[pm]_sss")),
               c("Observaciones", sapply(m, nobs)),
               c("Personas", sapply(m, function(z) length(unique(d$idencuesta[obs(z)])))),
               c("R2 intra", sapply(m, function(z) sprintf("%.4f", r2(z, "wr2")))))
  tab <- as.data.frame(rbind(filas, pie)); names(tab) <- c("", names(m))
  writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE, align = c("l", rep("c", 4)),
               caption = paste(ys[[y]], "y estatus social subjetivo: prueba de leads (EF de persona y ola)."))),
               nota_l), here::here(paste0("other analysis/output/tables/table_", pre, "_sss_leads_", y, ".html")))
}

# Interaccion estatus objetivo x SSS: meritocracia ----------------------------------------------
pX <- paste0("gp_", X); mX <- paste0("gm_", X)
vi <- c(X, "sss", paste0(X, ":sss"), pX, mX, "gp_sss", "gm_sss",
        paste0(pX, ":gp_sss"), paste0(pX, ":gm_sss"), paste0(mX, ":gp_sss"), paste0(mX, ":gm_sss"))
li <- c(paste(nomX, "(centrado)"), "SSS (centrado)", paste(cortoX, "x SSS"),
        paste("Ganancias de", cortoX), paste("Pérdidas de", cortoX), "Ganancias de SSS", "Pérdidas de SSS",
        paste("Ganancias", cortoX, "x ganancias SSS"), paste("Ganancias", cortoX, "x pérdidas SSS"),
        paste("Pérdidas", cortoX, "x ganancias SSS"), paste("Pérdidas", cortoX, "x pérdidas SSS"))
nota_i <- paste("<p><small>Coeficientes con EE agrupados por persona entre paréntesis. + p<0,1; * p<0,05; ** p<0,01;",
  "*** p<0,001. Modelos (1)-(2):", tolower(nomX), "y SSS centrados en la media de la muestra, por lo que los efectos",
  "principales de (2) se leen en el promedio de la otra variable. Modelos (3)-(4): ganancias (pérdidas) = suma",
  "acumulada de los aumentos (disminuciones, en valor absoluto) respecto de la ola previa observada; 0 en la primera",
  "ola válida, por lo que los efectos principales de (4) se leen cuando la otra variable no ha cambiado. Wald: prueba",
  "conjunta de que los cuatro productos son 0.", txtX, "</small></p>")
for (y in c("merit", "merit_esf", "merit_int")) {
  d <- prepara(y)
  d[[X]] <- d[[X]] - mean(d[[X]]); d$sss <- d$sss - mean(d$sss)
  f <- function(rhs) as.formula(paste(y, "~", rhs, "+", ctl, "| idencuesta + ola"))
  g <- paste(pX, "+", mX, "+ gp_sss + gm_sss")
  m <- list(`(1)` = feols(f(paste(X, "+ sss")), d, cluster = ~idencuesta, weights = wt),
            `(2)` = feols(f(paste0(X, " * sss")), d, cluster = ~idencuesta, weights = wt),
            `(3)` = feols(f(g), d, cluster = ~idencuesta, weights = wt),
            `(4)` = feols(f(paste0("(", pX, " + ", mX, ") * (gp_sss + gm_sss)")), d, cluster = ~idencuesta, weights = wt))
  wi <- wald(m[[4]], keep = ":", print = FALSE)
  cat("\n\n==================== INTERACCION:", y, "====================\n")
  cat("Muestra: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")
  print(etable(m, digits = 4, se.below = TRUE, drop = paste(ctl_v, collapse = "|")))
  cat(sprintf("Wald 4 productos = 0: F = %.3f, p = %.3f\n", wi$stat, wi$p))
  filas <- do.call(rbind, lapply(seq_along(vi), function(i) {
    v <- vi[i]
    b <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
    s <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
    rbind(c(li[i], b), c("", s))
  }))
  pie <- rbind(c("Especificación", "Simétrico", "Simétrico x", "Asimétrico", "Asimétrico x"),
               c("Wald productos = 0 (p)", "", sprintf("%.3f", pvalue(m[[2]])[paste0(X, ":sss")]), "", sprintf("%.3f", wi$p)),
               c("Controles", rep("Sí", 4)),
               c("EF persona y ola", rep("Sí", 4)),
               c("Observaciones", sapply(m, nobs)),
               c("Personas", sapply(m, function(z) length(unique(d$idencuesta[obs(z)])))),
               c("R2 intra", sapply(m, function(z) sprintf("%.4f", r2(z, "wr2")))))
  tab <- as.data.frame(rbind(filas, pie)); names(tab) <- c("", names(m))
  writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE, align = c("l", rep("c", 4)),
               caption = paste0(ys[[y]], ": interacción entre ", tolower(nomX), " y estatus social subjetivo (EF de persona y ola)."))),
               nota_i), here::here(paste0("other analysis/output/tables/table_", pre, "_sss_interaccion_", y, ".html")))
}

# Leads de estatus objetivo y SSS: meritocracia -------------------------------------------------
dX <- paste0("ld_", X); upX <- paste0("lp_", X); dnX <- paste0("lm_", X)
vm <- c(X, dX, pX, mX, upX, dnX, "sss", "ld_sss", "gp_sss", "gm_sss", "lp_sss", "lm_sss")
lm_ <- c(nomX, paste("Lead: cambio futuro de", cortoX), paste("Ganancias de", cortoX), paste("Pérdidas de", cortoX),
         paste("Lead: subida futura de", cortoX), paste("Lead: bajada futura de", cortoX),
         "SSS (0-10)", "Lead: cambio futuro de SSS", "Ganancias de SSS", "Pérdidas de SSS",
         "Lead: subida futura de SSS", "Lead: bajada futura de SSS")
nota_m <- sub("Prueba de leads: se agrega el cambio del SSS hacia la ola siguiente observada \\(simétrico\\) o la subida",
              paste("Prueba de leads: se agrega el cambio de", cortoX, "y del SSS hacia la ola siguiente observada (simétrico) o la subida"),
              nota_l)
for (y in c("merit", "merit_esf", "merit_int")) {
  d <- prepara(y); d <- d[!is.na(d$ld_sss), ]
  f <- function(rhs) as.formula(paste(y, "~", rhs, "+", ctl, "| idencuesta + ola"))
  g <- paste(pX, "+", mX, "+ gp_sss + gm_sss")
  m <- list(`(1)` = feols(f(paste(X, "+ sss")), d, cluster = ~idencuesta, weights = wt),
            `(2)` = feols(f(paste(X, "+ sss +", dX, "+ ld_sss")), d, cluster = ~idencuesta, weights = wt),
            `(3)` = feols(f(g), d, cluster = ~idencuesta, weights = wt),
            `(4)` = feols(f(paste(g, "+", upX, "+", dnX, "+ lp_sss + lm_sss")), d, cluster = ~idencuesta, weights = wt))
  w <- function(z, pat) if (any(grepl(pat, names(coef(z))))) sprintf("%.3f", wald(z, keep = pat, print = FALSE)$p) else ""
  cat("\n\n==================== LEADS MERITOCRACIA:", y, "====================\n")
  cat("Muestra con ola siguiente: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")
  print(etable(m, digits = 4, se.below = TRUE, drop = paste(ctl_v, collapse = "|")))
  cat("Wald leads", X, "= 0: simetrico", w(m[[2]], paste0("^", dX)), "| asimetrico", w(m[[4]], paste0("^l[pm]_", X)), "\n")
  cat("Wald leads SSS = 0: simetrico", w(m[[2]], "^ld_sss"), "| asimetrico", w(m[[4]], "^l[pm]_sss"), "\n")
  for (nm in c("(3)", "(4)")) for (x in c(X, "sss")) {
    r <- sim(m[[nm]], x); cat(sprintf("  simetria %s %-4s: %.4f (%.4f) p = %.3f\n", nm, x, r[1], r[2], r[3]))
  }
  filas <- do.call(rbind, lapply(seq_along(vm), function(i) {
    v <- vm[i]
    b <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
    s <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
    rbind(c(lm_[i], b), c("", s))
  }))
  pie <- rbind(c("Especificación", "Simétrico", "Simétrico + leads", "Asimétrico", "Asimétrico + leads"),
               c(paste("Wald leads", cortoX, "= 0 (p)"), "", w(m[[2]], paste0("^", dX)), "", w(m[[4]], paste0("^l[pm]_", X))),
               c("Wald leads SSS = 0 (p)", "", w(m[[2]], "^ld_sss"), "", w(m[[4]], "^l[pm]_sss")),
               c("Controles", rep("Sí", 4)),
               c("EF persona y ola", rep("Sí", 4)),
               c("Observaciones", sapply(m, nobs)),
               c("Personas", sapply(m, function(z) length(unique(d$idencuesta[obs(z)])))),
               c("R2 intra", sapply(m, function(z) sprintf("%.4f", r2(z, "wr2")))))
  tab <- as.data.frame(rbind(filas, pie)); names(tab) <- c("", names(m))
  writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE, align = c("l", rep("c", 4)),
               caption = paste0(ys[[y]], ": prueba de leads de ", tolower(nomX), " y estatus social subjetivo (EF de persona y ola)."))),
               nota_m), here::here(paste0("other analysis/output/tables/table_", pre, "_sss_leads_", y, ".html")))
}

# Meritocracia como predictor de justicia de mercado (con prueba de leads) -----------------------
gS <- paste(pX, "+", mX, "+ gp_sss + gm_sss")
vk <- c("merit", "ld_merit", "gp_merit", "gm_merit", "lp_merit", "lm_merit", X, pX, mX, "sss", "gp_sss", "gm_sss")
lk <- c("Meritocracia percibida (1-5)", "Lead: cambio futuro de meritocracia", "Ganancias de meritocracia",
        "Pérdidas de meritocracia", "Lead: subida futura de meritocracia", "Lead: bajada futura de meritocracia",
        nomX, paste("Ganancias de", cortoX), paste("Pérdidas de", cortoX),
        "SSS (0-10)", "Ganancias de SSS", "Pérdidas de SSS")
nota_k <- paste("<p><small>Coeficientes con EE agrupados por persona entre paréntesis. + p<0,1; * p<0,05; ** p<0,01;",
  "*** p<0,001. Meritocracia percibida: promedio de c18_09 (recompensa al esfuerzo) y c18_10 (a la inteligencia).",
  "Ganancias (pérdidas) = suma acumulada de los aumentos (disminuciones, en valor absoluto) respecto de la ola previa",
  "observada; 0 en la primera ola válida (Allison 2019). Simetría: prueba de b+ + b- = 0. Prueba de leads: se agrega el",
  "cambio de la meritocracia hacia la ola siguiente observada (simétrico) o su subida y bajada futuras (asimétrico); si",
  "la meritocracia futura predice la justicia de mercado actual, la preferencia anticipa o produce la percepción",
  "(causalidad inversa). La muestra de leads excluye la última ola de cada persona; como 2021 no tiene justicia de",
  "mercado, la ola siguiente de 2019 es 2022.", txtX, "</small></p>")
tabk <- function(m, d, pie1, caption, file) {
  filas <- do.call(rbind, lapply(seq_along(vk), function(i) {
    v <- vk[i]
    if (!any(sapply(m, function(z) v %in% names(coef(z))))) return(NULL)
    b <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
    s <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
    rbind(c(lk[i], b), c("", s))
  }))
  ps <- function(x) sapply(m, function(z) { r <- sim(z, x); if (is.na(r[1])) "" else sprintf("%.3f", r[3]) })
  pie <- rbind(pie1,
               c("Simetría meritocracia (p)", ps("merit")),
               c("Controles", rep("Sí", 4)),
               c("EF persona y ola", rep("Sí", 4)),
               c("Media del outcome", rep(sprintf("%.3f", mean(d[[all.vars(formula(m[[1]]))[1]]])), 4)),
               c("Observaciones", sapply(m, nobs)),
               c("Personas", sapply(m, function(z) length(unique(d$idencuesta[obs(z)])))),
               c("R2 intra", sapply(m, function(z) sprintf("%.4f", r2(z, "wr2")))))
  tab <- as.data.frame(rbind(filas, pie)); names(tab) <- c("", names(m))
  writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE, align = c("l", rep("c", 4)), caption = caption)),
               nota_k), here::here(paste0("other analysis/output/tables/", file)))
}
for (y in c("mjp", "mjp_pen", "mjp_edu", "mjp_sal")) {
  d <- prepara(y, extra = "merit")
  f <- function(rhs) as.formula(paste(y, "~", rhs, "+", ctl, "| idencuesta + ola"))
  m <- list(`(1)` = feols(f("merit"), d, cluster = ~idencuesta, weights = wt),
            `(2)` = feols(f(paste(X, "+ sss + merit")), d, cluster = ~idencuesta, weights = wt),
            `(3)` = feols(f("gp_merit + gm_merit"), d, cluster = ~idencuesta, weights = wt),
            `(4)` = feols(f(paste(gS, "+ gp_merit + gm_merit")), d, cluster = ~idencuesta, weights = wt))
  cat("\n\n==================== MERITOCRACIA -> ", y, " ====================\n")
  cat("Muestra: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")
  dw <- function(v) sd(d[[v]] - ave(d[[v]], d$idencuesta))
  cat("DE intra-persona: outcome =", round(dw(y), 3), "| merit =", round(dw("merit"), 3), "\n")
  print(etable(m, digits = 4, se.below = TRUE, drop = paste(ctl_v, collapse = "|")))
  for (nm in c("(3)", "(4)")) for (x in c("merit", X, "sss")) {
    r <- sim(m[[nm]], x); if (!is.na(r[1])) cat(sprintf("  simetria %s %-5s: %.4f (%.4f) p = %.3f\n", nm, x, r[1], r[2], r[3]))
  }
  tabk(m, d, c("Especificación", "Merit. simétrica", "Todo simétrico", "Merit. asimétrica", "Todo asimétrico"),
       paste0(ys[[y]], ": meritocracia percibida, ", tolower(nomX), " y estatus social subjetivo (EF de persona y ola)."),
       paste0("table_", pre, "_sss_merit_", y, ".html"))
  # Leads de meritocracia
  dl <- d[!is.na(d$ld_merit), ]
  ml <- list(`(1)` = feols(f(paste(X, "+ sss + merit")), dl, cluster = ~idencuesta, weights = wt),
             `(2)` = feols(f(paste(X, "+ sss + merit + ld_merit")), dl, cluster = ~idencuesta, weights = wt),
             `(3)` = feols(f(paste(gS, "+ gp_merit + gm_merit")), dl, cluster = ~idencuesta, weights = wt),
             `(4)` = feols(f(paste(gS, "+ gp_merit + gm_merit + lp_merit + lm_merit")), dl, cluster = ~idencuesta, weights = wt))
  w <- function(z, pat) if (any(grepl(pat, names(coef(z))))) sprintf("%.3f", wald(z, keep = pat, print = FALSE)$p) else ""
  cat("\n---- Leads de meritocracia:", y, "| personas-ola =", nrow(dl), "----\n")
  print(etable(ml, digits = 4, se.below = TRUE, keep = "merit"))
  cat("Wald leads merit = 0: simetrico", w(ml[[2]], "^ld_merit"), "| asimetrico", w(ml[[4]], "^l[pm]_merit"), "\n")
  tabk(ml, dl, rbind(c("Especificación", "Simétrico", "Simétrico + lead", "Asimétrico", "Asimétrico + leads"),
                     c("Wald leads meritocracia = 0 (p)", "", w(ml[[2]], "^ld_merit"), "", w(ml[[4]], "^l[pm]_merit"))),
       paste0(ys[[y]], ": prueba de leads de la meritocracia percibida (EF de persona y ola)."),
       paste0("table_", pre, "_sss_merit_leads_", y, ".html"))
}
