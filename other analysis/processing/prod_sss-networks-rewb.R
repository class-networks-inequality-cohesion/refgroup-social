# Estatus social subjetivo y composicion de la red (generador de posiciones) ---
# Modelo hibrido multinivel within-between (REWB) de 3 niveles, ELSOC 2016-2023:
# observaciones en personas en comunas (comuna de entrada al panel = unidad de
# muestreo; intercepto aleatorio, solo como control). Tiempo lineal: anos desde 2016.
# Olas con generador de posiciones: 2016, 2018, 2021, 2023.
# Muestra: personas con datos completos en 2 o mas de esas olas. En la practica es
# solo la muestra original: la muestra refresco respondio el generador solo en 2018.
#
# Red: volumen = numero de conocidos (puntos medios por item: 0, 1, 3, 6, 9, 13 y
# tope 16 para "16 o mas"), en unidades originales. Dominios y grupos:
#   socioeconomico : ocupaciones alta (medico, abogado, profesor universitario, gerente
#                    de gran empresa), media (contador, secretaria, vendedor de tienda,
#                    parvularia), baja (mozo, mecanico, taxista, vendedor ambulante,
#                    aseador de oficina) segun ISEI-08 (Tabla A3), y desempleados
#   sociocultural  : mapuche; inmigrantes [PER/HAI/VEN]
#   politico       : militantes UDI (derecha), DC (centro), PC (izquierda)
# PI1 (composicion): volumen por grupo. Modelos (1) socioeconomico, (2) sociocultural,
#   (3) politico, (4) todos.
# PI2 (heterogeneidad): entropia de Shannon normalizada por dominio (como en el
#   paper 2, 00-main_analysis.Rmd): p_k = n_k / total del dominio,
#   H = -sum(p_k log p_k) / log(K); H = 0 si no conoce a nadie en el dominio.
#   K = 4 (socioeconomico), 2 (sociocultural), 3 (politico). Modelos (5) socioeconomico,
#   (6) sociocultural, (7) politico (cada uno con el volumen total de su dominio),
#   (8) las tres entropias juntas, (9) entropias + volumenes.
# Controles: ocupacion propia (Oesch 3 niveles + NEET, prod_prep-oesch.R),
#   autoubicacion politica (c15), grupo migrante consultado (cuestion_mig corregido),
#   nacionalidad no chilena (m45), tiempo.
# Output: output/tables/table_sss_networks_rewb.html (PI1)
#         output/tables/table_sss_entropy_rewb.html  (PI2)

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, lme4, lmerTest, texreg)

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
load(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))
df <- elsoc_long_2016_2023

miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))
yr   <- c(`1` = 2016, `3` = 2018, `5` = 2021, `7` = 2023)

# Variables a nivel persona ----------------------------------------------------
extranjero <- tapply(lim(df$m45) != 1, df$idencuesta, function(z) any(z, na.rm = TRUE) * 1)
o <- df[order(df$idencuesta, df$ola), ]
com_entrada <- tapply(o$comuna_cod, o$idencuesta, function(x) x[!is.na(x)][1])   # comuna de entrada

d <- df[df$ola %in% c(1, 3, 5, 7), ]
d$extranjero <- extranjero[as.character(d$idencuesta)]
d$comuna0    <- factor(com_entrada[as.character(d$idencuesta)])
# Red: volumen (numero de conocidos) ------------------------------------------
vol <- function(items, top = 16) {
  m <- c(0, 1, 3, 6, 9, 13, top)
  rowSums(sapply(items, function(v) m[lim(d[[v]])]))
}
d$vol_alta      <- vol(c("r01_08", "r01_06", "r01_13", "r01_01"))            # medico, abogado, prof. universitario, gerente
d$vol_media     <- vol(c("r01_12", "r01_03", "r01_05", "r01_09"))            # contador, secretaria, vendedor tienda, parvularia
d$vol_baja      <- vol(c("r01_11", "r01_04", "r01_10", "r01_02", "r01_07"))  # mozo, mecanico, taxista, ambulante, aseador
d$vol_desemp    <- vol("r03_08")
d$vol_mapuche   <- vol("r03_02")
d$vol_migrante  <- vol("r03_04")
d$vol_derecha   <- vol("r03_03")
d$vol_centro    <- vol("r03_06")
d$vol_izquierda <- vol("r03_05")

blq <- list(ses  = c("vol_alta", "vol_media", "vol_baja", "vol_desemp"),
            cult = c("vol_mapuche", "vol_migrante"),
            pol  = c("vol_derecha", "vol_centro", "vol_izquierda"))
net <- unlist(blq, use.names = FALSE)

# Heterogeneidad: entropia normalizada y volumen total por dominio -----------------
entropia <- function(M) {
  tot <- rowSums(M)
  P <- M / tot
  H <- -rowSums(ifelse(P > 0, P * log(P), 0))
  H[tot == 0] <- 0
  H / log(ncol(M))
}
for (b in names(blq)) {
  M <- as.matrix(d[, blq[[b]]])
  d[[paste0("ent_", b)]] <- entropia(M)
  d[[paste0("tot_", b)]] <- rowSums(M)
}
ent <- paste0("ent_", names(blq)); tot <- paste0("tot_", names(blq))
# Heterogeneidad multidominio: promedio de las 3 entropias (dominios con igual peso) y
# entropia global sobre las 9 categorias (normalizada por log(9); pondera por volumen,
# ~84% de los conocidos son del dominio socioeconomico)
d$ent_media  <- rowMeans(d[, ent])
d$ent_global <- entropia(as.matrix(d[, net]))
d$tot_total  <- rowSums(d[, net])

# Variable dependiente y controles ---------------------------------------------
d$sss <- lim(d$d01_01)

oe <- oesch_long[, c("id", "ola", "vert3")]
d$vert3 <- oe$vert3[match(paste(d$idencuesta, d$ola), paste(oe$id, oe$ola))]
d$ocup  <- factor(c("NEET", "Bajo", "Medio", "Alto")[d$vert3], levels = c("Bajo", "Medio", "Alto", "NEET"))

c15 <- as.numeric(d$c15)
d$ideol <- factor(ifelse(c15 %in% 0:4, "Izquierda", ifelse(c15 == 5, "Centro", ifelse(c15 %in% 6:10, "Derecha",
                  ifelse(c15 %in% 11:12, "Ninguno", "NSNR")))),
                  levels = c("Ninguno", "Izquierda", "Centro", "Derecha", "NSNR"))

# grupo migrante consultado; en 2021 los codigos PER/VEN de la muestra original estan invertidos
g <- c(`1` = "PER", `2` = "VEN", `3` = "HAI")[as.character(d$cuestion_mig)]
g <- ifelse(d$ola == 5 & g %in% c("PER", "VEN"), ifelse(g == "PER", "VEN", "PER"), g)
d$grp    <- factor(g, levels = c("PER", "VEN", "HAI"))
d$tiempo <- yr[as.character(d$ola)] - 2016   # anos desde 2016: 0, 2, 5, 7

# Muestra analitica (misma para todos los modelos) --------------------------------
vars <- c("sss", "ocup", "ideol", "grp", "extranjero", "comuna0", net)
d <- d[complete.cases(d[, vars]), ]
n_olas <- table(d$idencuesta)
d <- d[d$idencuesta %in% names(n_olas)[n_olas >= 2], ]
stopifnot(all(d$muestra == 1))   # solo muestra original (ver encabezado)
d$comuna0 <- droplevels(d$comuna0); d$grp <- droplevels(d$grp)

# Descomposicion within-between -------------------------------------------------------
X <- model.matrix(~ ocup + ideol + grp, d)[, -1]
colnames(X) <- make.names(colnames(X))
d <- cbind(d, X)
ctl <- colnames(X)
for (v in c(net, ent, tot, ctl)) {
  d[[paste0(v, "_b")]] <- ave(d[[v]], d$idencuesta)
  d[[paste0(v, "_w")]] <- d[[v]] - d[[paste0(v, "_b")]]
}
wb <- function(v) c(paste0(v, "_b"), paste0(v, "_w"))
fit <- function(red, dv = "sss", tiempo = "tiempo") {
  rhs <- paste(c(wb(red), wb(ctl), tiempo, "extranjero"), collapse = " + ")
  lmer(as.formula(paste(dv, "~", rhs, "+ (1 | comuna0) + (1 | comuna0:idencuesta)")),
       data = d[!is.na(d[[dv]]), ], REML = FALSE)
}

# PI1: composicion por bloques
mods <- list(fit(blq$ses), fit(blq$cult), fit(blq$pol), fit(net))
# PI2: heterogeneidad (entropia), sola y con volumen total del dominio
mods_ent <- function(dv, tiempo = "tiempo")
  list(fit(c("ent_ses", "tot_ses"), dv, tiempo), fit(c("ent_cult", "tot_cult"), dv, tiempo),
       fit(c("ent_pol", "tot_pol"), dv, tiempo), fit(ent, dv, tiempo), fit(c(ent, tot), dv, tiempo))
mods_e <- mods_ent("sss")

# Descriptivos ----------------------------------------------------------------------
desc <- t(sapply(c(net, ent, tot), function(v) c(media = mean(d[[v]]), de = sd(d[[v]]),
                                                 de_between = sd(tapply(d[[v]], d$idencuesta, mean)),
                                                 de_within = sd(d[[paste0(v, "_w")]]),
                                                 pct_cero = 100 * mean(d[[v]] == 0))))
cat("Descriptivos de la red (volumen = numero de conocidos; entropia 0-1):\n"); print(round(desc, 2))
cat("\nCorrelaciones (Spearman) entre entropias y volumenes totales:\n")
print(round(cor(d[, c(ent, tot)], method = "spearman"), 2))
# Tablas tipo texreg (p-values de lmerTest) --------------------------------------------
tr <- function(m) {
  ct <- coef(summary(m))
  vc <- as.data.frame(VarCorr(m))
  createTexreg(coef.names = rownames(ct), coef = ct[, "Estimate"], se = ct[, "Std. Error"],
               pvalues = ct[, "Pr(>|t|)"],
               gof.names = c("AIC", "BIC", "Log Likelihood", "Num. obs.", "Num. personas", "Num. comunas",
                             "Var: persona (Intercept)", "Var: comuna (Intercept)", "Var: Residual"),
               gof = c(AIC(m), BIC(m), as.numeric(logLik(m)), nobs(m), ngrps(m)[c("comuna0:idencuesta", "comuna0")],
                       vc$vcov[vc$grp == "comuna0:idencuesta"], vc$vcov[vc$grp == "comuna0"], vc$vcov[vc$grp == "Residual"]),
               gof.decimal = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE))
}
lab_ctl <- c(ocupMedio = "Ocupacion propia: medio", ocupAlto = "Ocupacion propia: alto", ocupNEET = "Ocupacion propia: NEET",
             ideolIzquierda = "Posicion politica: izquierda", ideolCentro = "Posicion politica: centro",
             ideolDerecha = "Posicion politica: derecha", ideolNSNR = "Posicion politica: NS/NR",
             grpVEN = "Grupo consultado: venezolanos")
coefmap <- function(lab) {
  m <- c(setNames(paste(lab, "(between)"), paste0(names(lab), "_b")),
         setNames(paste(lab, "(within)"), paste0(names(lab), "_w")))
  m <- m[c(rbind(paste0(names(lab), "_b"), paste0(names(lab), "_w")))]   # between y within juntos
  c(m, extranjero = "Extranjero (nacionalidad no chilena)", tiempo = "Tiempo (anos desde 2016)",
    `(Intercept)` = "Intercepto")
}
nota <- paste("%stars. Modelo hibrido de 3 niveles: observaciones en personas en comunas (comuna de entrada),",
              "interceptos aleatorios. Muestra original, personas con 2 o mas olas (2016, 2018, 2021, 2023).",
              "Referencias: ocupacion baja, sin posicion politica, grupo consultado peruanos.")
opts <- list(digits = 3, stars = c(0.001, 0.01, 0.05, 0.1), symbol = "+")

# PI1
lab1 <- c(vol_alta = "Ocupaciones altas", vol_media = "Ocupaciones medias", vol_baja = "Ocupaciones bajas",
          vol_desemp = "Desempleados", vol_mapuche = "Mapuche", vol_migrante = "Inmigrantes [PER/HAI/VEN]",
          vol_derecha = "Militantes UDI (derecha)", vol_centro = "Militantes DC (centro)",
          vol_izquierda = "Militantes PC (izquierda)", lab_ctl)
k <- function(v) 2 * length(v)
grp1 <- list("Red socioeconomica" = 1:k(blq$ses), "Red sociocultural" = k(blq$ses) + 1:k(blq$cult),
             "Red politica" = k(c(blq$ses, blq$cult)) + 1:k(blq$pol), "Controles" = (k(net) + 1):length(coefmap(lab1)))
args1 <- c(list(l = lapply(mods, tr), custom.model.names = c("(1) Socioeconomico", "(2) Sociocultural", "(3) Politico", "(4) Todos"),
                custom.coef.map = as.list(coefmap(lab1)), groups = grp1,
                custom.note = paste(nota, "Red en numero de conocidos (puntos medios; tope 16).")), opts)
cat("\n\n### PI1: composicion de la red ###\n")
do.call(screenreg, args1)
do.call(htmlreg, c(args1, file = here::here("other analysis/output/tables/table_sss_networks_rewb.html"),
                   caption = "Estatus social subjetivo y composicion de la red. ELSOC 2016-2023.", caption.above = TRUE))

# PI2
lab2 <- c(ent_ses = "Entropia socioeconomica (4 grupos)", ent_cult = "Entropia sociocultural (2 grupos)",
          ent_pol = "Entropia politica (3 grupos)", tot_ses = "Volumen socioeconomico",
          tot_cult = "Volumen sociocultural", tot_pol = "Volumen politico", lab_ctl)
grp2 <- list("Heterogeneidad (entropia 0-1)" = 1:6, "Volumen del dominio (n conocidos)" = 7:12,
             "Controles" = 13:length(coefmap(lab2)))
args2 <- c(list(l = lapply(mods_e, tr),
                custom.model.names = c("(5) Socioecon.", "(6) Sociocult.", "(7) Politico", "(8) Entropias", "(9) + volumenes"),
                custom.coef.map = as.list(coefmap(lab2)), groups = grp2,
                custom.note = paste(nota, "Entropia de Shannon normalizada (0 = un solo grupo o sin conocidos;",
                                    "1 = conocidos repartidos por igual entre los grupos del dominio).")), opts)
cat("\n\n### PI2: heterogeneidad de la red ###\n")
do.call(screenreg, args2)
do.call(htmlreg, c(args2, file = here::here("other analysis/output/tables/table_sss_entropy_rewb.html"),
                   caption = "Estatus social subjetivo y heterogeneidad de la red. ELSOC 2016-2023.", caption.above = TRUE))
# Between: MCO sobre promedios por persona -----------------------------------------
# Una fila por persona (promedio de sus olas); categoricas = proporcion de olas en cada
# categoria; tiempo = ano promedio de observacion. EE agrupados por comuna de entrada.
pacman::p_load(sandwich, lmtest)
P <- aggregate(d[, c("sss", net, ent, tot, "ent_media", "ent_global", "tot_total", ctl, "tiempo", "extranjero")],
               list(idencuesta = d$idencuesta), mean)
P$comuna0 <- d$comuna0[match(P$idencuesta, d$idencuesta)]
ols <- function(red) {
  m <- lm(as.formula(paste("sss ~", paste(c(red, ctl, "tiempo", "extranjero"), collapse = " + "))), data = P)
  ct <- coeftest(m, vcov = vcovCL(m, cluster = ~comuna0))
  createTexreg(coef.names = rownames(ct), coef = ct[, 1], se = ct[, 2], pvalues = ct[, 4],
               gof.names = c("R$^2$", "Adj. R$^2$", "Num. personas", "Num. comunas"),
               gof = c(summary(m)$r.squared, summary(m)$adj.r.squared, nobs(m), nlevels(droplevels(P$comuna0))),
               gof.decimal = c(TRUE, TRUE, FALSE, FALSE))
}
lab_ctl_p <- c(ocupMedio = "Ocupacion propia: medio (prop. olas)", ocupAlto = "Ocupacion propia: alto (prop. olas)",
               ocupNEET = "Ocupacion propia: NEET (prop. olas)", ideolIzquierda = "Posicion politica: izquierda (prop. olas)",
               ideolCentro = "Posicion politica: centro (prop. olas)", ideolDerecha = "Posicion politica: derecha (prop. olas)",
               ideolNSNR = "Posicion politica: NS/NR (prop. olas)", grpVEN = "Grupo consultado: venezolanos (prop. olas)",
               extranjero = "Extranjero (nacionalidad no chilena)", tiempo = "Tiempo promedio (anos desde 2016)",
               `(Intercept)` = "Intercepto")
nota_ols <- paste("%stars. MCO sobre promedios por persona (between); errores estandar agrupados por comuna de entrada.",
                  "Muestra original, personas con 2 o mas olas (2016, 2018, 2021, 2023). Referencias: ocupacion baja,",
                  "sin posicion politica, grupo consultado peruanos.")
map1 <- c(lab1[!names(lab1) %in% names(lab_ctl)], lab_ctl_p)
map2 <- c(lab2[!names(lab2) %in% names(lab_ctl)], lab_ctl_p)
grp1o <- list("Red socioeconomica" = seq_along(blq$ses), "Red sociocultural" = length(blq$ses) + seq_along(blq$cult),
              "Red politica" = length(c(blq$ses, blq$cult)) + seq_along(blq$pol), "Controles" = (length(net) + 1):length(map1))
grp2o <- list("Heterogeneidad (entropia 0-1)" = 1:3, "Volumen del dominio (n conocidos)" = 4:6, "Controles" = 7:length(map2))
args1o <- c(list(l = list(ols(blq$ses), ols(blq$cult), ols(blq$pol), ols(net)),
                 custom.model.names = c("(1) Socioeconomico", "(2) Sociocultural", "(3) Politico", "(4) Todos"),
                 custom.coef.map = as.list(map1), groups = grp1o,
                 custom.note = paste(nota_ols, "Red en numero de conocidos (puntos medios; tope 16).")), opts)
args2o <- c(list(l = list(ols(c("ent_ses", "tot_ses")), ols(c("ent_cult", "tot_cult")), ols(c("ent_pol", "tot_pol")),
                          ols(ent), ols(c(ent, tot))),
                 custom.model.names = c("(5) Socioecon.", "(6) Sociocult.", "(7) Politico", "(8) Entropias", "(9) + volumenes"),
                 custom.coef.map = as.list(map2), groups = grp2o,
                 custom.note = paste(nota_ols, "Entropia de Shannon normalizada por dominio.")), opts)
cat("\n\n### Between MCO: composicion de la red ###\n"); do.call(screenreg, args1o)
cat("\n\n### Between MCO: heterogeneidad de la red ###\n"); do.call(screenreg, args2o)
do.call(htmlreg, c(args1o, file = here::here("other analysis/output/tables/table_sss_networks_ols.html"),
                   caption = "Estatus social subjetivo y composicion de la red (between, MCO). ELSOC 2016-2023.", caption.above = TRUE))
do.call(htmlreg, c(args2o, file = here::here("other analysis/output/tables/table_sss_entropy_ols.html"),
                   caption = "Estatus social subjetivo y heterogeneidad de la red (between, MCO). ELSOC 2016-2023.", caption.above = TRUE))

# Heterogeneidad multidominio (between, MCO)
map3 <- c(ent_media = "Promedio de las 3 entropias (0-1)", ent_global = "Entropia global, 9 categorias (0-1)",
          tot_total = "Volumen total (n conocidos)", lab_ctl_p)
grp3o <- list("Heterogeneidad multidominio" = 1:2, "Volumen" = 3, "Controles" = 4:length(map3))
args3o <- c(list(l = list(ols("ent_media"), ols(c("ent_media", "tot_total")), ols("ent_global"), ols(c("ent_global", "tot_total"))),
                 custom.model.names = c("(10) Promedio", "(11) + volumen", "(12) Global", "(13) + volumen"),
                 custom.coef.map = as.list(map3), groups = grp3o,
                 custom.note = paste(nota_ols, "Promedio: media de las entropias normalizadas socioeconomica, sociocultural",
                                     "y politica. Global: entropia de Shannon sobre las 9 categorias de la red, normalizada por log(9).")), opts)
cat("\n\n### Between MCO: heterogeneidad multidominio ###\n"); do.call(screenreg, args3o)
do.call(htmlreg, c(args3o, file = here::here("other analysis/output/tables/table_sss_entropy_multi_ols.html"),
                   caption = "Estatus social subjetivo y heterogeneidad multidominio de la red (between, MCO). ELSOC 2016-2023.",
                   caption.above = TRUE))

# Mecanismo: reconocimiento percibido (2016-2018) --------------------------------
# c35_01-04: frecuencia con que personas de la clase social del entrevistado son
# tratadas con respeto (salud, trabajo, Carabineros, clase alta); 1 nunca - 5 siempre.
# 1 factor (cargas .69-.82, omega .84). En 2021/2023 solo se pregunto a la muestra
# refresco, por lo que el analisis usa 2016 y 2018: personas de la muestra analitica
# observadas en ambas olas. MCO sobre promedios por persona, EE por comuna.
rec_items <- sapply(paste0("c35_0", 1:4), function(v) lim(d[[v]]))
d$reconocimiento <- ifelse(rowSums(!is.na(rec_items)) >= 3, rowMeans(rec_items, na.rm = TRUE), NA)
dr <- d[d$ola %in% c(1, 3) & !is.na(d$reconocimiento), ]
dr <- dr[dr$idencuesta %in% names(which(table(dr$idencuesta) == 2)), ]
ctl_r <- setdiff(ctl, "grpVEN")   # 2016-2018: todos respondieron por peruanos
PR <- aggregate(dr[, c("sss", "reconocimiento", net, ent, tot, "ent_global", "tot_total", ctl_r, "extranjero")],
                list(idencuesta = dr$idencuesta), mean)
PR$comuna0 <- dr$comuna0[match(PR$idencuesta, dr$idencuesta)]
cat("\n\nMecanismo (2016-2018): personas =", nrow(PR), "\n")
cat("Correlacion SSS - reconocimiento (promedios persona):", round(cor(PR$sss, PR$reconocimiento), 3), "\n")
ols_r <- function(dv, red) {
  m <- lm(as.formula(paste(dv, "~", paste(c(red, ctl_r, "extranjero"), collapse = " + "))), data = PR)
  ct <- coeftest(m, vcov = vcovCL(m, cluster = ~comuna0))
  createTexreg(coef.names = rownames(ct), coef = ct[, 1], se = ct[, 2], pvalues = ct[, 4],
               gof.names = c("R$^2$", "Adj. R$^2$", "Num. personas", "Num. comunas"),
               gof = c(summary(m)$r.squared, summary(m)$adj.r.squared, nobs(m), nlevels(droplevels(PR$comuna0))),
               gof.decimal = c(TRUE, TRUE, FALSE, FALSE))
}
mr <- list(ols_r("reconocimiento", net), ols_r("reconocimiento", c(ent, tot)), ols_r("reconocimiento", c("ent_global", "tot_total")),
           ols_r("sss", net), ols_r("sss", c(net, "reconocimiento")))
map4 <- c(lab1[names(lab1) %in% net], ent_ses = "Entropia socioeconomica", ent_cult = "Entropia sociocultural",
          ent_pol = "Entropia politica", tot_ses = "Volumen socioeconomico", tot_cult = "Volumen sociocultural",
          tot_pol = "Volumen politico", ent_global = "Entropia global (9 categorias)", tot_total = "Volumen total",
          reconocimiento = "Reconocimiento percibido (1-5)", lab_ctl_p[setdiff(names(lab_ctl_p), c("grpVEN", "tiempo"))])
args4 <- c(list(l = mr, custom.coef.map = as.list(map4),
                custom.header = list("Reconocimiento percibido" = 1:3, "Estatus social subjetivo" = 4:5),
                custom.model.names = c("(R1) Composicion", "(R2) Entropias", "(R3) Global", "(S1) Composicion", "(S2) + reconoc."),
                groups = list("Composicion de la red (n conocidos)" = 1:9, "Heterogeneidad" = 10:17, "Mediador" = 18,
                              "Controles" = 19:length(map4)),
                custom.note = paste("%stars. MCO sobre promedios por persona (2016 y 2018), errores estandar agrupados por comuna.",
                                    "Muestra original, personas observadas en ambas olas. Reconocimiento: promedio de c35_01-04",
                                    "(respeto hacia la clase social propia en salud, trabajo, Carabineros y por la clase alta).")), opts)
cat("\n### Mecanismo: red, reconocimiento y estatus subjetivo (2016-2018) ###\n"); do.call(screenreg, args4)
do.call(htmlreg, c(args4, file = here::here("other analysis/output/tables/table_sss_recognition_ols.html"),
                   caption = "Red, reconocimiento percibido y estatus social subjetivo (between, MCO). ELSOC 2016-2018.",
                   caption.above = TRUE))
# Atenuacion de los coeficientes de la red al incluir reconocimiento
c1 <- coef(lm(as.formula(paste("sss ~", paste(c(net, ctl_r, "extranjero"), collapse = " + "))), PR))[net]
c2 <- coef(lm(as.formula(paste("sss ~", paste(c(net, "reconocimiento", ctl_r, "extranjero"), collapse = " + "))), PR))[net]
cat("\nCambio % en coeficientes de la red al incluir reconocimiento:\n"); print(round(100 * (c2 - c1) / c1, 1))

# Trayectorias de red de clase -------------------------------------------------------
# Composicion de clase de la red ocupacional (proporcion de conocidos en ocupaciones
# alta, media y baja; conteo en bruto, sin desempleados). Siete posiciones por ola:
#   red baja / media / alta : esa clase > 0,5 de los conocidos ocupacionales
#   red mixta inferior      : ninguna > 0,5; dos principales media y baja
#   red mixta superior      : ninguna > 0,5; dos principales alta y media
#   red equilibrada         : ninguna > 0,5; tri-clase (las tres >= 0,25)
#   red polarizada          : ninguna > 0,5; dos principales alta y baja (no tri-clase)
#   Sin conocidos ocupacionales = NA.
# Orden vertical: baja < mixta inferior < media < mixta superior < alta. Las redes
# equilibrada y polarizada quedan fuera de la jerarquia.
# Trayectoria (misma regla que las trayectorias Oesch, prod_prep-oesch.R): >= 3
# observaciones y >= 75% en una posicion -> estable; si no, primera vs ultima posicion
# observada; >= 2 posiciones observadas. Entrar o salir de una red equilibrada o polarizada
# no es movimiento ascendente/descendente: "Hacia red X" / "Desde red X".
S3 <- cbind(alta = d$vol_alta, media = d$vol_media, baja = d$vol_baja)
S3 <- S3 / rowSums(S3)
mx <- apply(S3, 1, max)
okS <- !is.na(mx)
dom <- rep(NA_character_, nrow(S3)); dom[okS] <- colnames(S3)[apply(S3[okS, ], 1, which.max)]
top2 <- rep(NA_character_, nrow(S3))
top2[okS] <- apply(S3[okS, ], 1, function(s) paste(sort(names(sort(s, decreasing = TRUE))[1:2]), collapse = "-"))
tri <- okS & apply(S3, 1, min) >= 0.25
pos7 <- ifelse(!okS, NA, ifelse(mx > 0.5, dom,
               ifelse(tri, "equilibrada", ifelse(top2 == "alta-baja", "polarizada",
                      ifelse(top2 == "baja-media", "mixta inferior", "mixta superior")))))
niv7 <- c("baja", "mixta inferior", "media", "mixta superior", "alta", "equilibrada", "polarizada")
fuera <- c("equilibrada", "polarizada")   # fuera de la jerarquia vertical
d$red_clase <- factor(pos7, levels = niv7)

modal75 <- function(v) { if (length(v) < 3) return(NA); tb <- table(v)
  if (max(tb) / length(v) >= 0.75) names(tb)[which.max(tb)] else NA }
red_traj <- function(p) {
  p <- as.character(p[!is.na(p)])
  if (length(p) < 2) return(NA_character_)
  m <- modal75(p); if (!is.na(m)) return(paste0("Estable: red ", m))
  f <- p[1]; l <- p[length(p)]
  if (f == l) return(paste0("Estable: red ", f))
  if (l %in% fuera) return(paste0("Hacia red ", l, " (desde ", f, ")"))
  if (f %in% fuera) return(paste0("Desde red ", f, " (hacia ", l, ")"))
  ord <- niv7[1:5]
  paste0(if (match(l, ord) > match(f, ord)) "Ascendente (" else "Descendente (", f, " a ", l, ")")
}
o <- d[order(d$idencuesta, d$ola), ]
rt <- data.frame(idencuesta = unique(o$idencuesta))
rt$traj_red <- sapply(split(o$red_clase, o$idencuesta)[as.character(rt$idencuesta)], red_traj)
rt$prof_red <- sub(" [(].*", "", rt$traj_red)
rt$prof_red[grepl("^Ascendente", rt$traj_red)] <- "Ascendente"
rt$prof_red[grepl("^Descendente", rt$traj_red)] <- "Descendente"
lv_prof <- c(paste("Estable: red", niv7), "Ascendente", "Descendente", "Hacia red equilibrada", "Desde red equilibrada",
             "Hacia red polarizada", "Desde red polarizada")
rt$prof_red <- factor(rt$prof_red, levels = lv_prof)
rt$sss <- tapply(d$sss, d$idencuesta, mean)[as.character(rt$idencuesta)]   # SSS promedio de la persona

cat("\n\n### Trayectorias de red de clase (siete posiciones) ###\n")
cat("Posicion por ola (% observaciones):\n"); print(round(100 * prop.table(table(d$red_clase, useNA = "ifany")), 1))
cat("\nComposicion media por posicion (proporcion alta / media / baja), entropia SES y SSS por ola:\n")
print(round(cbind(sapply(as.data.frame(S3[okS, ]), function(x) tapply(x, d$red_clase[okS], mean)),
                  ent_ses = tapply(d$ent_ses[okS], d$red_clase[okS], mean),
                  sss = tapply(d$sss[okS], d$red_clase[okS], mean),
                  n_obs = as.vector(table(d$red_clase[okS]))), 3))

# SSS promedio por trayectoria (persona)
sss_tab <- function(g) {
  ok <- !is.na(g); g <- droplevels(factor(g[ok])); y <- rt$sss[ok]
  out <- data.frame(n = as.vector(table(g)), pct = round(100 * as.vector(prop.table(table(g))), 1),
                    sss = tapply(y, g, mean), de = tapply(y, g, sd))
  out$ic_inf <- out$sss - qt(.975, out$n - 1) * out$de / sqrt(out$n)
  out$ic_sup <- out$sss + qt(.975, out$n - 1) * out$de / sqrt(out$n)
  round(out, 2)
}
cat("\nSSS promedio por trayectoria agrupada (promedio de la persona en sus olas):\n"); print(sss_tab(rt$prof_red))
det <- factor(rt$traj_red, levels = names(sort(table(rt$traj_red), decreasing = TRUE)))
cat("\nSSS promedio por trayectoria detallada:\n"); print(sss_tab(det))
cat("\nSSS promedio total (personas con trayectoria):", round(mean(rt$sss[!is.na(rt$prof_red)]), 2),
    " | sin trayectoria (< 2 posiciones):", sum(is.na(rt$prof_red)), "personas\n")

# Figura: SSS promedio por trayectoria agrupada
pacman::p_load(ggplot2)
fp <- sss_tab(rt$prof_red); fp$traj <- rownames(fp)
etq <- c("Estable: red baja" = "Red baja", "Estable: red mixta inferior" = "Red mixta inferior",
         "Estable: red media" = "Red media", "Estable: red mixta superior" = "Red mixta superior",
         "Estable: red alta" = "Red alta", "Estable: red equilibrada" = "Red equilibrada",
         "Estable: red polarizada" = "Red polarizada", "Ascendente" = "Ascendente", "Descendente" = "Descendente",
         "Hacia red equilibrada" = "Hacia red equilibrada", "Desde red equilibrada" = "Desde red equilibrada",
         "Hacia red polarizada" = "Hacia red polarizada", "Desde red polarizada" = "Desde red polarizada")
fp$lab  <- factor(etq[fp$traj], levels = rev(etq))
tipo_t <- function(k) ifelse(k %in% paste("Estable: red", fuera), "Estable equilibrada o polarizada",
                             ifelse(grepl("^Estable", k), "Estable vertical", "Móvil"))
fp$tipo <- factor(tipo_t(fp$traj), levels = c("Estable vertical", "Estable equilibrada o polarizada", "Móvil"))
media_tot <- mean(rt$sss[!is.na(rt$prof_red)])
col_t <- c("Estable vertical" = "#2a78d6", "Estable equilibrada o polarizada" = "#eb6834", "Móvil" = "#1baf7a")
g <- ggplot(fp, aes(x = sss, y = lab, color = tipo)) +
  geom_vline(xintercept = media_tot, linetype = "dashed", color = "#8a8985", linewidth = 0.4) +
  annotate("text", x = media_tot, y = nrow(fp) + 0.6, label = sprintf("Promedio %.2f", media_tot), hjust = -0.05, size = 3.2, color = "#52514e") +
  geom_linerange(aes(xmin = ic_inf, xmax = ic_sup), linewidth = 0.9) +
  geom_point(size = 3.2, shape = 21, fill = "#fcfcfb", stroke = 1.6) +
  geom_label(aes(x = ic_sup, label = sprintf("%.2f  (n = %d)", sss, n)), hjust = -0.08, size = 3.2, color = "#52514e",
             fill = "#fcfcfb", label.size = 0, label.padding = unit(0.12, "lines")) +
  scale_color_manual(values = col_t, name = NULL) +
  scale_x_continuous(limits = c(3.5, 6.2), breaks = seq(3.5, 6, .5)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1))) +
  labs(x = "Estatus social subjetivo promedio (0–10) con IC 95%", y = NULL,
       title = "Estatus social subjetivo según la trayectoria de clase de la red",
       subtitle = "ELSOC 2016–2023, muestra original. Promedio de cada persona en sus olas; trayectorias con la regla del 75% (Oesch).") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#e6e5e1", linewidth = 0.3),
        axis.text.y = element_text(color = "#0b0b0b", size = 10.5), axis.text.x = element_text(color = "#52514e"),
        legend.position = "top", legend.justification = "left", plot.title = element_text(face = "bold"),
        plot.title.position = "plot", plot.background = element_rect(fill = "#fcfcfb", color = NA))
ggsave(here::here("other analysis/output/images/figure_sss_red_trajectories.png"), g, width = 9, height = 6, dpi = 300, bg = "#fcfcfb")

# Trayectorias y posiciones de red: modelos hibridos multinivel --------------------------
# Controles minimos: sexo, edad y educacion al entrar al panel (primera ola observada),
# ocupacion propia (Oesch 3 niveles + NEET, within-between), tiempo (anos desde 2016).
# (A) trayectoria de red (nivel persona; between por construccion), pendiente aleatoria
#     del tiempo, como en las trayectorias Oesch.
# (B) posicion de red por ola, within-between: proporcion de olas en cada posicion
#     (between) y desviacion de la ola (within).
# Observaciones anidadas en personas en comunas; referencia: red baja.
o1 <- df[order(df$idencuesta, df$ola), ]
ent0 <- function(v) tapply(lim(o1[[v]]), o1$idencuesta, function(x) x[!is.na(x)][1])
edad0 <- ent0("m0_edad"); educ0 <- ent0("m01"); sexo0 <- ent0("m0_sexo")
d$mujer  <- as.integer(sexo0[as.character(d$idencuesta)] == 2)
d$edad0  <- edad0[as.character(d$idencuesta)]
d$edad0c <- (d$edad0 - mean(tapply(d$edad0, d$idencuesta, mean))) / 10   # decadas, centrada
e0 <- educ0[as.character(d$idencuesta)]
d$educ0 <- factor(ifelse(e0 <= 3, "Basica o menos", ifelse(e0 <= 5, "Media", ifelse(e0 <= 7, "Tecnica superior", "Universitaria"))),
                  levels = c("Basica o menos", "Media", "Tecnica superior", "Universitaria"))
socio <- c("mujer", "edad0c", "educ0")
ocup_wb <- wb(c("ocupMedio", "ocupAlto", "ocupNEET"))

# (A) trayectoria de red como predictor de nivel persona
d$traj <- relevel(factor(as.character(rt$prof_red[match(d$idencuesta, rt$idencuesta)]), levels = lv_prof), ref = "Estable: red baja")
dA <- d[!is.na(d$traj) & !is.na(d$educ0), ]
fA <- as.formula(paste("sss ~ traj +", paste(c(ocup_wb, socio, "tiempo"), collapse = " + "),
                       "+ (1 | comuna0) + (1 + tiempo | comuna0:idencuesta)"))
mA <- lmer(fA, data = dA, REML = FALSE, control = lmerControl(optimizer = "bobyqa"))

# (B) posicion de red por ola, within-between
dB <- d[!is.na(d$red_clase) & !is.na(d$educ0), ]
P6 <- model.matrix(~ red_clase, dB)[, -1]   # referencia: baja (primer nivel)
colnames(P6) <- paste0("pos_", make.names(sub("^red_clase", "", colnames(P6))))
dB <- cbind(dB, P6); pos <- colnames(P6)
for (v in pos) { dB[[paste0(v, "_b")]] <- ave(dB[[v]], dB$idencuesta); dB[[paste0(v, "_w")]] <- dB[[v]] - dB[[paste0(v, "_b")]] }
for (v in c("ocupMedio", "ocupAlto", "ocupNEET")) {   # recalcular con las olas de dB
  dB[[paste0(v, "_b")]] <- ave(dB[[v]], dB$idencuesta); dB[[paste0(v, "_w")]] <- dB[[v]] - dB[[paste0(v, "_b")]] }
fB <- as.formula(paste("sss ~", paste(c(wb(pos), ocup_wb, socio, "tiempo"), collapse = " + "),
                       "+ (1 | comuna0) + (1 + tiempo | comuna0:idencuesta)"))
mB <- lmer(fB, data = dB, REML = FALSE, control = lmerControl(optimizer = "bobyqa"))

trm <- function(m) { ct <- coef(summary(m)); vc <- as.data.frame(VarCorr(m))
  createTexreg(coef.names = rownames(ct), coef = ct[, 1], se = ct[, 2], pvalues = ct[, "Pr(>|t|)"],
               gof.names = c("AIC", "BIC", "Num. obs.", "Num. personas", "Num. comunas", "Var: persona (Intercept)",
                             "Var: persona (tiempo)", "Var: comuna (Intercept)", "Var: Residual"),
               gof = c(AIC(m), BIC(m), nobs(m), ngrps(m)[c("comuna0:idencuesta", "comuna0")],
                       vc$vcov[vc$grp == "comuna0:idencuesta" & vc$var1 == "(Intercept)" & is.na(vc$var2)],
                       vc$vcov[vc$grp == "comuna0:idencuesta" & vc$var1 == "tiempo" & is.na(vc$var2)],
                       vc$vcov[vc$grp == "comuna0"], vc$vcov[vc$grp == "Residual"]),
               gof.decimal = c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE)) }
pos_lab <- c(pos_mixta.inferior = "Red mixta inferior", pos_media = "Red media", pos_mixta.superior = "Red mixta superior",
             pos_alta = "Red alta", pos_equilibrada = "Red equilibrada", pos_polarizada = "Red polarizada")
map5 <- c(setNames(paste("Trayectoria:", sub("Estable: ", "estable ", setdiff(lv_prof, "Estable: red baja"))),
                   paste0("traj", setdiff(lv_prof, "Estable: red baja"))),
          setNames(paste(pos_lab, "(between: prop. olas)"), paste0(names(pos_lab), "_b")),
          setNames(paste(pos_lab, "(within)"), paste0(names(pos_lab), "_w")),
          ocupMedio_b = "Ocupacion propia: medio (between)", ocupMedio_w = "Ocupacion propia: medio (within)",
          ocupAlto_b = "Ocupacion propia: alto (between)", ocupAlto_w = "Ocupacion propia: alto (within)",
          ocupNEET_b = "Ocupacion propia: NEET (between)", ocupNEET_w = "Ocupacion propia: NEET (within)",
          mujer = "Mujer", edad0c = "Edad al entrar (decadas, centrada)", educ0Media = "Educacion: media",
          `educ0Tecnica superior` = "Educacion: tecnica superior", educ0Universitaria = "Educacion: universitaria",
          tiempo = "Tiempo (anos desde 2016)", `(Intercept)` = "Intercepto")
map5 <- map5[names(map5) %in% union(names(fixef(mA)), names(fixef(mB)))]
g5 <- function(pat) which(grepl(pat, names(map5)))
args5 <- c(list(l = list(trm(mA), trm(mB)), custom.model.names = c("(A) Trayectoria de red", "(B) Posicion de red (W-B)"),
                custom.coef.map = as.list(map5),
                groups = list("Trayectoria de red (ref. estable: red baja)" = g5("^traj"),
                              "Posicion de red (ref. red baja)" = g5("^pos_"), "Controles" = g5("^ocup|^mujer|^edad|^educ|^tiempo|Intercept")),
                custom.note = paste("%stars. Modelos hibridos multinivel: observaciones en personas en comunas (comuna de entrada),",
                                    "interceptos aleatorios y pendiente aleatoria del tiempo por persona. Muestra original, olas 2016, 2018,",
                                    "2021 y 2023, personas con 2 o mas olas. Posicion de red por ola: clase con > 0,5 de los conocidos",
                                    "ocupacionales, mixta inferior (media-baja), mixta superior (alta-media), equilibrada (tri-clase) o",
                                    "polarizada (alta-baja). Trayectoria: regla del 75%, primera vs ultima posicion (como Oesch). Educacion y edad al",
                                    "entrar al panel. Referencias: red baja, ocupacion baja, educacion basica o menos.")), opts)
cat("\n\n### Trayectorias y posiciones de red: modelos hibridos ###\n"); do.call(screenreg, args5)
do.call(htmlreg, c(args5, file = here::here("other analysis/output/tables/table_sss_red_trajectories_hybrid.html"),
                   caption = "Estatus social subjetivo, trayectoria y posicion de clase de la red. ELSOC 2016-2023.", caption.above = TRUE))

# Medias ajustadas por trayectoria (modelo A): covariables en sus medias, within = 0
XA <- getME(mA, "X"); bA <- fixef(mA); VA <- as.matrix(vcov(mA))
xbar <- colMeans(XA); tcols <- grep("^traj", names(xbar), value = TRUE); xbar[tcols] <- 0
adj <- t(sapply(lv_prof, function(k) { x <- xbar; if (paste0("traj", k) %in% tcols) x[paste0("traj", k)] <- 1
  est <- sum(x * bA); se <- sqrt(as.numeric(t(x) %*% VA %*% x)); c(sss = est, ic_inf = est - 1.96 * se, ic_sup = est + 1.96 * se) }))
fa <- data.frame(traj = lv_prof, adj, n = as.vector(table(factor(rt$prof_red[rt$idencuesta %in% dA$idencuesta], levels = lv_prof))))
cat("\nMedias ajustadas de SSS por trayectoria (modelo A):\n"); print(cbind(fa[, 1, drop = FALSE], round(fa[, -1], 2)), row.names = FALSE)
fa$lab  <- factor(etq[fa$traj], levels = rev(etq))
fa$tipo <- factor(tipo_t(fa$traj), levels = names(col_t))
fb <- fp[, c("lab", "sss", "ic_inf", "ic_sup", "tipo")]; fb$version <- "Promedio bruto"
fa$version <- "Media ajustada (modelo A)"
fab <- rbind(fb, fa[, c("lab", "sss", "ic_inf", "ic_sup", "tipo", "version")])
fab$version <- factor(fab$version, levels = c("Promedio bruto", "Media ajustada (modelo A)"))
g2 <- ggplot(fab, aes(x = sss, y = lab, color = tipo)) +
  geom_vline(xintercept = media_tot, linetype = "dashed", color = "#8a8985", linewidth = 0.4) +
  geom_linerange(aes(xmin = ic_inf, xmax = ic_sup), linewidth = 0.9) +
  geom_point(size = 3, shape = 21, fill = "#fcfcfb", stroke = 1.5) +
  geom_label(aes(x = ic_sup, label = sprintf("%.2f", sss)), hjust = -0.1, size = 3.1, color = "#52514e",
             fill = "#fcfcfb", label.size = 0, label.padding = unit(0.1, "lines")) +
  facet_wrap(~ version, ncol = 2) + scale_color_manual(values = col_t, name = NULL) +
  scale_x_continuous(limits = c(3.5, 6), breaks = seq(3.5, 6, .5)) +
  labs(x = "Estatus social subjetivo (0–10) con IC 95%", y = NULL,
       title = "Estatus social subjetivo según la trayectoria de clase de la red",
       subtitle = paste("Izquierda: promedio de cada persona. Derecha: media ajustada por sexo, edad y educación al entrar",
                        "y ocupación propia\n(modelo híbrido multinivel A). Línea: promedio general.")) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#e6e5e1", linewidth = 0.3),
        axis.text.y = element_text(color = "#0b0b0b", size = 10.5), strip.text = element_text(face = "bold", hjust = 0),
        legend.position = "top", legend.justification = "left", plot.title = element_text(face = "bold"),
        plot.title.position = "plot", plot.background = element_rect(fill = "#fcfcfb", color = NA))
ggsave(here::here("other analysis/output/images/figure_sss_red_trajectories_adjusted.png"), g2, width = 12, height = 6, dpi = 300, bg = "#fcfcfb")

# Trayectoria de clase (Oesch) y trayectoria de red ------------------------------------
# M1: trayectoria de clase Oesch con NEET (prof_v3, prod_prep-oesch.R); M2: trayectoria de
# red; M3: ambas. Controles minimos: universitario (educacion al entrar), sexo, edad al
# entrar, tiempo. Todos con interceptos aleatorios (persona, comuna) y pendiente aleatoria
# del tiempo por persona. Misma muestra: personas con ambas trayectorias.
# Referencias: estable nivel bajo (Oesch), estable red baja.
oesch_es <- c("Stable: low level" = "Estable: nivel bajo", "Stable: middle level" = "Estable: nivel medio",
              "Stable: high level" = "Estable: nivel alto", "Upward (to a higher level)" = "Ascendente",
              "Downward (to a lower level)" = "Descendente", "Entry into paid work" = "Entrada al trabajo remunerado",
              "Exit from paid work" = "Salida del trabajo remunerado", "Stable: retired" = "Estable: jubilado",
              "Stable: unemployed" = "Estable: desempleado", "Stable: out of work, other/mixed" = "Estable: fuera del trabajo, otro/mixto")
dO <- d[!is.na(d$traj), ]
dO$oesch <- factor(oesch_es[as.character(oesch_traj$prof_v3[match(dO$idencuesta, oesch_traj$id)])], levels = unname(oesch_es))
dO$universitario <- as.integer(dO$educ0 == "Universitaria")
dO <- dO[!is.na(dO$oesch) & !is.na(dO$universitario), ]
# Dependientes principales: SSS (0-10) y distancia absoluta al punto medio |SSS - 5|.
ctl_min <- c("universitario", "mujer", "edad0c", "tiempo")
fM <- function(x) lmer(as.formula(paste("sss ~", paste(c(x, ctl_min), collapse = " + "),
                                        "+ (1 | comuna0) + (1 + tiempo | comuna0:idencuesta)")),
                       data = dO, REML = FALSE, control = lmerControl(optimizer = "bobyqa"))
m1 <- fM("oesch"); m2 <- fM("traj"); m3 <- fM(c("oesch", "traj"))
lev_r <- setdiff(lv_prof, "Estable: red baja")
map7 <- c(setNames(unname(oesch_es[-1]), paste0("oesch", unname(oesch_es[-1]))),
          setNames(ifelse(grepl("^Estable|^Hacia|^Desde", lev_r), lev_r, paste(lev_r, "(red)")), paste0("traj", lev_r)),
          universitario = "Universitario (al entrar)", mujer = "Mujer", edad0c = "Edad al entrar (decadas, centrada)",
          tiempo = "Tiempo (anos desde 2016)", `(Intercept)` = "Intercepto")
args7 <- c(list(l = list(trm(m1), trm(m2), trm(m3)),
                custom.model.names = c("M1 Trayectoria de clase", "M2 Trayectoria de red", "M3 Ambas"),
                custom.coef.map = as.list(map7),
                groups = list("Trayectoria de clase Oesch (ref. estable: nivel bajo)" = which(grepl("^oesch", names(map7))),
                              "Trayectoria de red (ref. estable: red baja)" = which(grepl("^traj", names(map7))),
                              "Controles" = which(!grepl("^oesch|^traj", names(map7)))),
                custom.note = paste("%stars. Modelos multinivel: observaciones en personas en comunas (comuna de entrada), interceptos",
                                    "aleatorios y pendiente aleatoria del tiempo (anos desde 2016) por persona. Muestra original, olas",
                                    "2016, 2018, 2021 y 2023; personas con 2 o mas olas y ambas trayectorias. Trayectoria de clase:",
                                    "Oesch 3 niveles con estados fuera del trabajo remunerado (NEET). Trayectoria de red: clase con",
                                    "> 0,5 de los conocidos ocupacionales, mixta inferior/superior, equilibrada o polarizada. Ambas con la regla",
                                    "del 75% (primera vs ultima posicion). Dependiente: estatus social subjetivo (0-10).")), opts)
cat("\n\n### M1-M3: trayectoria de clase y trayectoria de red ###\n"); do.call(screenreg, args7)
# SSS esperado por trayectoria, resto de covariables en sus medias (M3, 4 olas)
X3 <- getME(m3, "X"); b3 <- fixef(m3); V3 <- as.matrix(vcov(m3)); xb <- colMeans(X3)
xb[grep("^traj|^oesch", names(xb))] <- 0
pred_sss <- function(var, lev) { x <- xb; nm <- paste0(var, lev); if (nm %in% names(x)) x[nm] <- 1
  est <- sum(x * b3); se <- sqrt(as.numeric(t(x) %*% V3 %*% x)); c(sss = est, ic_inf = est - 1.96 * se, ic_sup = est + 1.96 * se) }
cat("\nSSS esperado por trayectoria de red (M3, 4 olas; clase en la referencia, resto en medias):\n")
print(round(t(sapply(lv_prof, function(k) pred_sss("traj", k))), 2))
cat("\nSSS esperado por trayectoria de clase (M3, 4 olas; red en la referencia, resto en medias):\n")
print(round(t(sapply(unname(oesch_es), function(k) pred_sss("oesch", k))), 2))
do.call(htmlreg, c(args7, file = here::here("other analysis/output/tables/table_sss_red_oesch_trajectories.html"),
                   caption = "Estatus social subjetivo, trayectoria de clase (Oesch) y trayectoria de red. ELSOC 2016-2023.",
                   caption.above = TRUE))
# Todas las olas de SSS (2016-2023, 7 olas) ---------------------------------------------
# Trayectorias y controles son de nivel persona, por lo que se asignan a todas las olas en
# que la persona respondio SSS (como en las trayectorias Oesch). Mismas personas que dO.
# Dependientes: SSS propio (d01_01) y SSS esperado de los hijos (d01_03: "Si usted tiene
# actualmente hijos o si los tuviera en el futuro, donde cree usted que se ubicarian ellos?"),
# ambos 0-10.
yr7  <- c(`1` = 2016, `2` = 2017, `3` = 2018, `4` = 2019, `5` = 2021, `6` = 2022, `7` = 2023)
pers <- dO[!duplicated(dO$idencuesta), c("idencuesta", "comuna0", "traj", "oesch", "universitario", "mujer", "edad0c")]
sel  <- df$idencuesta %in% pers$idencuesta
d7 <- data.frame(idencuesta = df$idencuesta[sel], ola = df$ola[sel], sss = lim(df$d01_01[sel]), sss_hijos = lim(df$d01_03[sel]))
d7 <- merge(d7[!is.na(d7$sss) | !is.na(d7$sss_hijos), ], pers, by = "idencuesta")
d7$tiempo <- yr7[as.character(d7$ola)] - 2016
cat("\n\n7 olas: observaciones SSS =", sum(!is.na(d7$sss)), "| SSS hijos =", sum(!is.na(d7$sss_hijos)),
    "| personas =", length(unique(d7$idencuesta)), "\n")
cat("Medias por ano (SSS / SSS hijos):\n")
print(round(sapply(d7[, c("sss", "sss_hijos")], function(x) tapply(x, yr7[as.character(d7$ola)], mean, na.rm = TRUE)), 2))
f7 <- function(dv, x) lmer(as.formula(paste(dv, "~", paste(c(x, ctl_min), collapse = " + "),
                                            "+ (1 | comuna0) + (1 + tiempo | comuna0:idencuesta)")),
                           data = d7[!is.na(d7[[dv]]), ], REML = FALSE, control = lmerControl(optimizer = "bobyqa"))
s1 <- f7("sss", "oesch");       s2 <- f7("sss", "traj");       s3 <- f7("sss", c("oesch", "traj"))
h1 <- f7("sss_hijos", "oesch"); h2 <- f7("sss_hijos", "traj"); h3 <- f7("sss_hijos", c("oesch", "traj"))

# TABLA PRINCIPAL: SSS propio y SSS de los hijos, M1-M3, 7 olas
args_main <- c(list(l = lapply(list(s1, s2, s3, h1, h2, h3), trm),
                    custom.header = list("Estatus social subjetivo propio (0-10)" = 1:3,
                                         "Estatus social subjetivo de los hijos (0-10)" = 4:6),
                    custom.model.names = c("M1 Clase", "M2 Red", "M3 Ambas", "M1 Clase", "M2 Red", "M3 Ambas"),
                    custom.coef.map = as.list(map7), groups = args7$groups,
                    custom.note = paste("%stars. Modelos multinivel: observaciones en personas en comunas (comuna de entrada),",
                                        "interceptos aleatorios y pendiente aleatoria del tiempo (anos desde 2016) por persona.",
                                        "Muestra original: personas con 2 o mas olas con generador de posiciones (2016, 2018, 2021, 2023)",
                                        "y ambas trayectorias; dependientes de las 7 olas (2016-2023). SSS de los hijos: donde se ubicarian",
                                        "los hijos actuales o futuros. Trayectoria de clase: Oesch 3 niveles con estados fuera del trabajo",
                                        "remunerado (NEET). Trayectoria de red: clase con > 0,5 de los conocidos ocupacionales, mixta",
                                        "inferior/superior, equilibrada o polarizada. Ambas con la regla del 75% (primera vs ultima posicion).")), opts)
cat("\n### TABLA PRINCIPAL: SSS propio y SSS de los hijos (7 olas) ###\n"); do.call(screenreg, args_main)
do.call(htmlreg, c(args_main, file = here::here("other analysis/output/tables/table_sss_main_trajectories.html"),
                   caption = "Estatus social subjetivo propio y de los hijos segun trayectoria de clase y de red. ELSOC 2016-2023.",
                   caption.above = TRUE))

# Valores predichos por trayectoria (M3, 7 olas) ---------------------------------------------
# Para cada categoria de una trayectoria: la otra trayectoria en su distribucion promedio
# (dummies en sus medias) y el resto de covariables en sus medias. IC 95% con vcov de efectos fijos.
pred_m3 <- function(m) {
  X <- getME(m, "X"); b <- fixef(m); V <- as.matrix(vcov(m)); xbar <- colMeans(X)
  one <- function(var, lev) { x <- xbar; x[grep(paste0("^", var), names(x))] <- 0
    nm <- paste0(var, lev); if (nm %in% names(x)) x[nm] <- 1
    est <- sum(x * b); se <- sqrt(as.numeric(t(x) %*% V %*% x)); c(pred = est, ic_inf = est - 1.96 * se, ic_sup = est + 1.96 * se) }
  rbind(data.frame(panel = "Trayectoria de clase (Oesch)", cat = unname(oesch_es),
                   t(sapply(unname(oesch_es), function(k) one("oesch", k))), row.names = NULL),
        data.frame(panel = "Trayectoria de red", cat = lv_prof, t(sapply(lv_prof, function(k) one("traj", k))), row.names = NULL))
}
etq_cls <- setNames(c("Nivel bajo", "Nivel medio", "Nivel alto", "Movilidad ascendente", "Movilidad descendente", "Entrada al trabajo",
                      "Salida del trabajo", "Jubilado", "Desempleado", "Fuera del trabajo, otro"), unname(oesch_es))
tipo_cat <- function(k) ifelse(k %in% c(paste("Estable: red", niv7[1:5]), unname(oesch_es[1:3])), "Estable en una posición",
                        ifelse(k %in% c(paste("Estable: red", fuera), unname(oesch_es[8:10])),
                               "Equilibrada, polarizada o fuera del trabajo", "Móvil"))
col_p <- c("Estable en una posición" = "#2a78d6", "Equilibrada, polarizada o fuera del trabajo" = "#eb6834", "Móvil" = "#1baf7a")
plot_pred <- function(pr, xlab, titulo, ref, ref_lab, file, lims) {
  cls <- pr$panel == "Trayectoria de clase (Oesch)"
  pr$lab <- ifelse(cls, etq_cls[pr$cat], etq[pr$cat])
  pr$tipo <- factor(ifelse(cls & pr$cat %in% c("Ascendente", "Descendente"), "Móvil", tipo_cat(pr$cat)), levels = names(col_p))
  pr$lab <- factor(pr$lab, levels = rev(unique(c(etq_cls[unname(oesch_es)], etq[lv_prof]))))
  pr$panel <- factor(pr$panel, levels = c("Trayectoria de clase (Oesch)", "Trayectoria de red"))
  g <- ggplot(pr, aes(x = pred, y = lab, color = tipo)) +
    geom_vline(xintercept = ref, linetype = "dashed", color = "#8a8985", linewidth = 0.4) +
    geom_linerange(aes(xmin = ic_inf, xmax = ic_sup), linewidth = 0.9) +
    geom_point(size = 3, shape = 21, fill = "#fcfcfb", stroke = 1.5) +
    geom_label(aes(x = ic_sup, label = sprintf("%.2f", pred)), hjust = -0.1, size = 3.1, color = "#52514e",
               fill = "#fcfcfb", label.size = 0, label.padding = unit(0.1, "lines")) +
    facet_wrap(~ panel, ncol = 2, scales = "free_y") +
    scale_color_manual(values = col_p, name = NULL, drop = FALSE) +
    scale_x_continuous(limits = lims) +
    labs(x = xlab, y = NULL, title = titulo,
         subtitle = paste("Valores predichos del modelo multinivel M3 (ambas trayectorias), ELSOC 2016–2023, 7 olas, IC 95%.",
                          "\nLa otra trayectoria y las covariables en sus promedios. Línea:", ref_lab)) +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_line(color = "#e6e5e1", linewidth = 0.3),
          axis.text.y = element_text(color = "#0b0b0b", size = 10), strip.text = element_text(face = "bold", hjust = 0, size = 11),
          legend.position = "top", legend.justification = "left", plot.title = element_text(face = "bold"),
          plot.title.position = "plot", plot.background = element_rect(fill = "#fcfcfb", color = NA))
  ggsave(here::here(file), g, width = 12, height = 6.2, dpi = 300, bg = "#fcfcfb")
}
pr_sss <- pred_m3(s3); pr_hij <- pred_m3(h3)
cat("\nValores predichos M3 (7 olas), SSS propio:\n"); print(cbind(pr_sss[, 1:2], round(pr_sss[, 3:5], 2)))
cat("\nValores predichos M3 (7 olas), SSS de los hijos:\n"); print(cbind(pr_hij[, 1:2], round(pr_hij[, 3:5], 2)))
plot_pred(pr_sss, "Estatus social subjetivo propio predicho (0–10)", "Estatus social subjetivo propio según trayectoria de clase y de red",
          ref = 5, ref_lab = "punto medio de la escala (5).", file = "other analysis/output/images/figure_pred_sss_trajectories.png", lims = c(3.6, 5.6))
plot_pred(pr_hij, "Estatus social subjetivo de los hijos predicho (0–10)",
          "Estatus social subjetivo esperado de los hijos según trayectoria de clase y de red",
          ref = 5, ref_lab = "punto medio de la escala (5).", file = "other analysis/output/images/figure_pred_sss_hijos_trajectories.png", lims = c(4.8, 7.6))

# Comparacion M3: 4 olas vs 7 olas (SSS propio)
cmp3 <- function(a, b) { ca <- coef(summary(a)); cb <- coef(summary(b)); k <- intersect(rownames(ca), rownames(cb))
  k <- k[grepl("^traj|^oesch", k)]
  data.frame(b_4olas = ca[k, 1], ee_4olas = ca[k, 2], b_7olas = cb[k, 1], ee_7olas = cb[k, 2]) }
cat("\nM3 SSS: 4 olas vs 7 olas\n"); print(round(cmp3(m3, s3), 3))

cat("\nLRT M3 vs M1 (aporte de la red):\n"); print(anova(m1, m3)[2, c("Chisq", "Df", "Pr(>Chisq)")])
cat("LRT M3 vs M2 (aporte de la clase):\n"); print(anova(m2, m3)[2, c("Chisq", "Df", "Pr(>Chisq)")])

cat("\nPersonas por numero de olas:\n"); print(table(table(d$idencuesta)))
