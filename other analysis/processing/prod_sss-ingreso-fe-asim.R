# FE simetrico y asimetrico (Allison 2019): ingreso del hogar y SSS / confianza ----------------
# Uso (desde la raiz):
#   Rscript processing/prod_sss-ingreso-fe-asim.R [sss|confianza|inst_pol|ayuda_econ|volunt]
#   sss       : estatus social subjetivo (d01_01, 0-10)
#   confianza : indice de confianza interpersonal (1-3) = promedio de tres items recodificados en
#               1 = respuesta de baja confianza, 2 = "depende", 3 = respuesta de alta confianza:
#               c02: cuidado = 1, depende = 2, "se puede confiar en las personas" = 3 (confianza)
#               c03: "se preocupan solo de si mismas" = 1, depende = 2, "tratan de ayudar" = 3
#               c04: "intentaria aprovecharse" = 1, depende = 2, "trataria de ser justa" = 3
#               Se exige que los tres items sean validos.
#   inst_pol  : indice de confianza en instituciones politicas (1-5: nada, poca, algo, bastante,
#               mucha) = promedio de gobierno (c05_01), partidos politicos (c05_02), Congreso
#               (c05_07) y Presidente/a (c05_08); se exigen los cuatro items. El Presidente no se
#               pregunto a la muestra refresco en 2021, por lo que esas observaciones quedan fuera.
#   ayuda_econ: ayuda economica = "dono dinero a caridad" (c07_05) en los ultimos 12 meses:
#               1 = nunca, 2 = una o dos veces, 3 = mas de dos veces (sin el prestamo, c07_06).
#   volunt    : "hizo voluntariado" (c07_04) en los ultimos 12 meses, misma escala 1-3.
#   La bateria c07 no se aplico en 2022 (ola 6): esas dos VD usan olas 2016-2021 y 2023.
# Panel persona-ola, olas 1-7 (2016-2023), muestras original y refresco; personas con >= 2 olas
# validas en la muestra comun.
# Ingreso del hogar equivalente real (log):
#   - m29 (monto); si falta, punto medio del tramo m30 (20 tramos) o m30b (5 tramos, 2021-22)
#   - tamano del hogar: nhogar1 (2016), m46_nhogar (2017), m54 (2018-2023; en 2022 se imputa
#     el de 2021 y, si falta, el de 2023), escala (n + 1) / 2
#   - deflactado por IPC (2023 = 100), como en prod_prep-micro.Rmd / 00-main_analysis.Rmd
# Controles: educacion universitaria (m01: universitaria completa o posgrado = 1; resto = 0) y
#   situacion laboral (m02): dentro del mercado laboral = trabaja (1, 2, 3) o desempleado
#   buscando (6); fuera = solo estudia, jubilado, tareas no remuneradas, enfermo, no
#   estudia/trabaja/busca (4, 5, 7, 8, 9).
# Descomposicion asimetrica: D_it = linc_it - linc_i,t-1 (ola previa observada; 0 en la primera)
#   G+ = suma acumulada de max(D, 0); G- = suma acumulada de max(-D, 0) (en valor absoluto).
#   Simetria: b+ + b- = 0.
# Modelos (EF de persona y ola; EE agrupados por persona), todos en la misma muestra:
#   (1) simetrico  (2) simetrico + controles  (3) asimetrico  (4) asimetrico + controles
#   Indices: ademas, cada indicador por separado (simetrico y asimetrico, con controles).
# Output: output/tables/table_ingreso_fe_asim[_<vd>].html; indices: ..._<vd>_items.html

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, fixest, knitr)
y <- commandArgs(trailingOnly = TRUE)[1]; if (is.na(y)) y <- "sss"
stopifnot(y %in% c("sss", "confianza", "inst_pol", "ayuda_econ", "volunt"))

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
d <- elsoc_long_2016_2023
miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))

# Ingreso del hogar ---------------------------------------------------------------------------
m30_mid  <- c(110000, 251000, 305000, 355000, 400000, 445000, 490000, 535000, 585000, 640000, 700000,
              765000, 845000, 935000, 1040000, 1180000, 1375000, 1670000, 2275000, 3897232)
m30b_mid <- c(125000, 300000, 400000, 575000, 2941412)
inc  <- lim(d$m29); fuente <- ifelse(is.na(inc), NA, "m29")
f30  <- is.na(inc) & lim(d$m30) %in% 1:20;  inc[f30]  <- m30_mid[lim(d$m30)[f30]];   fuente[f30]  <- "m30"
f30b <- is.na(inc) & lim(d$m30b) %in% 1:5;  inc[f30b] <- m30b_mid[lim(d$m30b)[f30b]]; fuente[f30b] <- "m30b"
nh <- ifelse(d$ola == 1, lim(d$nhogar1), ifelse(d$ola == 2, lim(d$m46_nhogar), lim(d$m54)))
nh[nh <= 0] <- NA
key <- function(o) match(paste(d$idencuesta, o), paste(d$idencuesta, d$ola))
i6 <- which(d$ola == 6 & is.na(nh))
nh[i6] <- nh[key(5)[i6]]; i6 <- i6[is.na(nh[i6])]; nh[i6] <- nh[key(7)[i6]]
cpi <- c(74.54, 76.56, 78.31, 78.31, 82.75, 88.69, 100)[d$ola]
d$linc <- log(inc / ((nh + 1) / 2) / cpi * 100); d$linc[!is.finite(d$linc)] <- NA

# Variables dependientes y controles ----------------------------------------------------------
d$sss  <- lim(d$d01_01)
rec <- function(v, a) { z <- lim(d[[v]]); a[match(z, 1:3)] }           # a = valor para codigos 1, 2, 3
d$conf_c02 <- rec("c02", c(3, 1, 2)); d$conf_c03 <- rec("c03", c(3, 1, 2)); d$conf_c04 <- rec("c04", c(1, 3, 2))
d$confianza <- rowMeans(d[, c("conf_c02", "conf_c03", "conf_c04")])   # NA si falta algun item
d$inst_gob <- lim(d$c05_01); d$inst_par <- lim(d$c05_02); d$inst_con <- lim(d$c05_07); d$inst_pre <- lim(d$c05_08)
d$inst_pol <- rowMeans(d[, c("inst_gob", "inst_par", "inst_con", "inst_pre")])
d$ayuda_econ <- lim(d$c07_05); d$volunt <- lim(d$c07_04)
items <- list(sss = character(0), confianza = c("conf_c02", "conf_c03", "conf_c04"),
              inst_pol = c("inst_gob", "inst_par", "inst_con", "inst_pre"),
              ayuda_econ = character(0), volunt = character(0))[[y]]
lab_items <- c(conf_c02 = "Se puede confiar (c02)", conf_c03 = "Tratan de ayudar (c03)", conf_c04 = "Tratan de ser justos (c04)",
               inst_gob = "Gobierno", inst_par = "Partidos políticos", inst_con = "Congreso", inst_pre = "Presidente/a")
m01 <- lim(d$m01)
d$univ <- ifelse(m01 %in% 1:10, as.integer(m01 >= 9), NA)
m02 <- lim(d$m02)
d$fuera_lab <- ifelse(m02 %in% c(1, 2, 3, 6), 0L, ifelse(m02 %in% c(4, 5, 7, 8, 9), 1L, NA))

cat("Fuente del ingreso por ola:\n"); print(table(fuente, ola = d$ola, useNA = "ifany"))
cat("\nTamano del hogar valido por ola:\n"); print(tapply(!is.na(nh), d$ola, sum))

# Muestra comun -------------------------------------------------------------------------------
d <- d[complete.cases(d[, c(y, "linc", "univ", "fuera_lab")]), ]
d <- d[d$idencuesta %in% names(which(table(d$idencuesta) >= 2)), ]
d <- d[order(d$idencuesta, d$ola), ]
cat("\nMuestra comun: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")
print(table(ola = d$ola, muestra = d$muestra))
cat("Olas por persona:\n"); print(table(table(d$idencuesta)))

first <- c(TRUE, d$idencuesta[-1] != d$idencuesta[-nrow(d)])
dk <- c(NA, diff(d$linc)); dk[first] <- 0
d$d_linc  <- dk
d$gp_linc <- ave(pmax(dk, 0), d$idencuesta, FUN = cumsum)
d$gm_linc <- ave(pmax(-dk, 0), d$idencuesta, FUN = cumsum)
x1 <- ave(d$linc, d$idencuesta, FUN = function(z) z[1])
cat("Chequeo de reconstruccion (debe ser 0):", max(abs(x1 + d$gp_linc - d$gm_linc - d$linc)), "\n")
dd <- d[!first, ]
cat("\nCambios de log ingreso entre olas observadas:\n")
print(round(c(ganancia = mean(dd$d_linc > 0), perdida = mean(dd$d_linc < 0), sin_cambio = mean(dd$d_linc == 0)) * 100, 1))
print(round(quantile(dd$d_linc, c(.05, .25, .5, .75, .95)), 2))
cat("DE intra-persona de log ingreso:", round(sd(d$linc - ave(d$linc, d$idencuesta)), 3), "\n")
cat("Media de la VD por ola:\n"); print(round(tapply(d[[y]], d$ola, mean), 3))
cat("% universitario:", round(100 * mean(d$univ), 1), "; personas que cambian universitario:",
    sum(tapply(d$univ, d$idencuesta, function(z) length(unique(z)) > 1)),
    "; que cambian situacion laboral:", sum(tapply(d$fuera_lab, d$idencuesta, function(z) length(unique(z)) > 1)), "\n")

# Modelos -------------------------------------------------------------------------------------
ctl <- "univ + fuera_lab"
f <- function(rhs, dv = y) as.formula(paste(dv, "~", rhs, "| idencuesta + ola"))
m <- list(
  `(1)` = feols(f("linc"), d, cluster = ~idencuesta),
  `(2)` = feols(f(paste("linc +", ctl)), d, cluster = ~idencuesta),
  `(3)` = feols(f("gp_linc + gm_linc"), d, cluster = ~idencuesta),
  `(4)` = feols(f(paste("gp_linc + gm_linc +", ctl)), d, cluster = ~idencuesta))
cat("\n### FE simetrico y asimetrico:", y, "e ingreso ###\n"); print(etable(m, digits = 4, se.below = TRUE))
sim <- function(z) {
  if (!"gp_linc" %in% names(coef(z))) return(c(NA, NA, NA))
  V <- vcov(z); s <- coef(z)["gp_linc"] + coef(z)["gm_linc"]
  e <- sqrt(V["gp_linc", "gp_linc"] + V["gm_linc", "gm_linc"] + 2 * V["gp_linc", "gm_linc"])
  c(s, e, 2 * pnorm(-abs(s / e)))
}
cat("\nSimetria (b+ + b- = 0): suma, EE, p\n")
for (nm in names(m)[3:4]) { r <- sim(m[[nm]]); cat(sprintf("  %s: %.4f (%.4f) p = %.3f\n", nm, r[1], r[2], r[3])) }

# Indicadores por separado (indices) ----------------------------------------------------------
mi <- list()
if (length(items)) {
  k <- length(items)
  cat("\nIndice: distribucion y medias de los items\n"); print(round(prop.table(table(round(d[[y]], 2))), 3))
  print(lapply(d[, items], function(z) round(prop.table(table(z)), 3)))
  r <- cor(d[, items]); rb <- mean(r[upper.tri(r)])
  cat("Alfa (estandarizado):", round(k * rb / (1 + (k - 1) * rb), 2), "\n")
  cat("Correlaciones entre items:\n"); print(round(r, 2))
  cat("DE intra-persona del indice:", round(sd(d[[y]] - ave(d[[y]], d$idencuesta)), 3), "\n")
  for (it in items) {
    mi[[paste(lab_items[it], "- sim.")]]  <- feols(f(paste("linc +", ctl), it), d, cluster = ~idencuesta)
    mi[[paste(lab_items[it], "- asim.")]] <- feols(f(paste("gp_linc + gm_linc +", ctl), it), d, cluster = ~idencuesta)
  }
  cat("\n### Indicadores por separado (con controles) ###\n"); print(etable(mi, digits = 4, se.below = TRUE))
  cat("\nSimetria por indicador (b+ + b- = 0): suma, EE, p\n")
  for (nm in names(mi)[c(FALSE, TRUE)]) { r <- sim(mi[[nm]]); cat(sprintf("  %-32s: %.4f (%.4f) p = %.3f\n", nm, r[1], r[2], r[3])) }
}

# Tablas de regresion clasicas ----------------------------------------------------------------
star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
vars <- c("linc", "gp_linc", "gm_linc", "univ", "fuera_lab")
lab  <- c("Ingreso del hogar (log)", "Ganancias de ingreso (log)", "Pérdidas de ingreso (log)",
          "Universitaria completa o más", "Fuera del mercado laboral")
cuerpo <- function(ms) do.call(rbind, lapply(seq_along(vars), function(i) {
  v <- vars[i]
  b <- sapply(ms, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
  s <- sapply(ms, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
  rbind(c(lab[i], b), c("", s))
}))
pie_comun <- function(ms) rbind(
  c("EF persona y ola", rep("Sí", length(ms))),
  c("Media de la VD", sapply(ms, function(z) sprintf("%.3f", mean(d[[as.character(z$fml[[2]])]][obs(z)])))),
  c("Simetría b+ + b- = 0 (p)", sapply(ms, function(z) { r <- sim(z); if (is.na(r[1])) "" else sprintf("%.3f", r[3]) })),
  c("Observaciones", sapply(ms, nobs)),
  c("Personas", sapply(ms, function(z) length(unique(d$idencuesta[obs(z)])))),
  c("R2 intra", sapply(ms, function(z) sprintf("%.4f", r2(z, "wr2")))))
nom_y <- c(sss = "Estatus social subjetivo", confianza = "Índice de confianza interpersonal",
           inst_pol = "Confianza en instituciones políticas", ayuda_econ = "Ayuda económica (donación)",
           volunt = "Voluntariado")[[y]]
nota_y <- c(sss = "",
  confianza = paste("Índice de confianza interpersonal (1-3) = promedio de tres ítems codificados 1 = baja confianza,",
    "2 = 'depende', 3 = alta confianza: se puede confiar en las personas vs. hay que tener cuidado (c02); tratan de ayudar",
    "a los demás vs. se preocupan solo de sí mismas (c03); tratarían de ser justas vs. intentarían aprovecharse (c04);",
    "se exigen los tres ítems válidos."),
  inst_pol = paste("Confianza en instituciones políticas (1-5: nada, poca, algo, bastante, mucha) = promedio de la",
    "confianza en el gobierno (c05_01), los partidos políticos (c05_02), el Congreso (c05_07) y el/la Presidente/a",
    "(c05_08); se exigen los cuatro ítems válidos (el ítem del Presidente no se aplicó a la muestra refresco en 2021)."),
  ayuda_econ = paste("Ayuda económica = 'donó dinero a caridad' (c07_05) en los últimos 12 meses: 1 = nunca, 2 = una o",
    "dos veces, 3 = más de dos veces. La batería no se aplicó en 2022."),
  volunt = paste("Voluntariado = 'hizo voluntariado' (c07_04) en los últimos 12 meses: 1 = nunca, 2 = una o dos veces,",
    "3 = más de dos veces. La batería no se aplicó en 2022."))[[y]]
nota <- paste("<p><small>Coeficientes con EE agrupados por persona entre paréntesis. + p<0,1; * p<0,05; ** p<0,01;",
  "*** p<0,001.", nota_y, "Ingreso del hogar equivalente real en log (m29; si falta, punto medio de tramos m30/m30b;",
  "escala (n + 1) / 2; IPC 2023 = 100). Ganancias (pérdidas) = suma acumulada de los aumentos (disminuciones,",
  "en valor absoluto) del log ingreso respecto de la ola previa observada; 0 en la primera ola válida",
  "(Allison 2019). Un coeficiente negativo de pérdidas indica que perder ingreso baja la variable dependiente.",
  "Universitaria completa o más = universitaria completa o posgrado (m01) vs. el resto. Fuera del mercado laboral =",
  "solo estudia, jubilado, tareas no remuneradas, enfermo o no estudia/trabaja/busca (ref.: ocupado o desempleado",
  "buscando trabajo). Olas 2016-2023 con la variable dependiente disponible, muestras original y refresco; muestra común",
  "a todos los modelos (personas con al menos dos olas válidas).</small></p>")
escribe <- function(tab, cap, archivo) writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE,
  align = c("l", rep("c", ncol(tab) - 1)), caption = cap)), nota), here::here("other analysis/output/tables", archivo))
suf <- if (y == "sss") "" else paste0("_", y)

tab <- as.data.frame(rbind(cuerpo(m),
  c("Especificación", "Simétrica", "Simétrica", "Asimétrica", "Asimétrica"),
  c("Controles", "No", "Sí", "No", "Sí"), pie_comun(m)))
names(tab) <- c("", names(m))
escribe(tab, paste(nom_y, "e ingreso del hogar: efectos fijos simétricos y asimétricos (persona y ola)."),
        paste0("table_ingreso_fe_asim", suf, ".html"))

if (length(mi)) {
  tab_i <- as.data.frame(rbind(cuerpo(mi),
    c("Indicador", rep(unname(lab_items[items]), each = 2)),
    c("Especificación", rep(c("Simétrica", "Asimétrica"), length(items))),
    c("Controles", rep("Sí", length(mi))), pie_comun(mi)))
  names(tab_i) <- c("", paste0("(", seq_along(mi), ")"))
  escribe(tab_i, paste(nom_y, "por indicador e ingreso del hogar: efectos fijos simétricos y asimétricos (persona y ola)."),
          paste0("table_ingreso_fe_asim", suf, "_items.html"))
}
