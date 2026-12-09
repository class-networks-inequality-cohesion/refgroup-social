# Experimento causal: matriz de movilidad de red 2018 x 2023, entropy balancing -----------
# Enfoque de Breen & Ermisch (2024): ATT del destino k dado el origen j,
#   ATT_jk = E[ Y(k) - Y(j) | origen = j, destino = k ],
# para cada celda fuera de la diagonal de la matriz 2018 x 2023, frente a quienes se
# mantuvieron en la red de origen (diagonal).
#   - Red de clase en 4 posiciones (baja, media, alta, heterogenea), como en
#     prod_sss-networks-causal.R. Origen = red 2018; destino = red 2023.
#   - Resultado: SSS propio (d01_01) en 2023.
#   - Covariables del individuo en 2016 (linea base del panel): sexo, edad (decadas centrada
#     en 45) y edad^2, pueblo indigena, migrante (nacionalidad no chilena, m45), SSS propio
#     2016 (dependiente rezagada), clase Oesch (bajo, medio, alto, NEET), volumen de la red
#     ocupacional (log). Familia de origen: educacion promedio de los padres.
#     Sin variables territoriales.
#   - Pesos: entropy balancing (WeightIt, method = "ebal", estimand = "ATT"): los estables
#     se reponderan para igualar las medias de las covariables de los tratados.
#   - Estimacion doblemente robusta (MCO ponderado con las mismas covariables), EE robustos
#     HC1 a nivel de persona, E-values (Ding & VanderWeele 2016).
#   - Soporte comun por contraste: si una categoria de una covariable no tiene estables, los
#     tratados en esa categoria se excluyen (se reporta cuantos).
# Output: output/tables/table_causal_eb_1823.html, output/images/figure_causal_eb_1823.png

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, sandwich, lmtest, ggplot2, WeightIt, knitr)

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
load(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))
df <- elsoc_long_2016_2023
miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))

# 1. Posicion de red por ola ------------------------------------------------------------
d <- df[df$ola %in% c(1, 3, 7) & df$muestra == 1, ]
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
d$sss <- lim(d$d01_01)
oe <- oesch_long[, c("id", "ola", "vert3")]
d$ocup <- c("NEET", "Bajo", "Medio", "Alto")[oe$vert3[match(paste(d$idencuesta, d$ola), paste(oe$id, oe$ola))]]
lv <- c("baja", "media", "alta", "heterogenea")

# 2. Personas: origen 2018, destino 2023, covariables 2016 -------------------------------
w16 <- d[d$ola == 1, ]; w18 <- d[d$ola == 3, ]; w23 <- d[d$ola == 7, ]
p <- data.frame(idencuesta = w18$idencuesta[!is.na(w18$red4)], origen = w18$red4[!is.na(w18$red4)])
flujo <- c("Red valida en 2018 (muestra original)" = nrow(p))
p$destino <- w23$red4[match(p$idencuesta, w23$idencuesta)]
p$sss_d   <- w23$sss[match(p$idencuesta, w23$idencuesta)]
p <- p[!is.na(p$destino) & !is.na(p$sss_d), ]; flujo["Con red y SSS en 2023"] <- nrow(p)
b <- w16[match(p$idencuesta, w16$idencuesta), ]
p$mujer    <- as.integer(lim(b$m0_sexo) == 2)
p$edad16   <- (lim(b$m0_edad) - 45) / 10
p$ocup16   <- factor(b$ocup, levels = c("Bajo", "Medio", "Alto", "NEET"))   # sin info -> NA
p$lvol16   <- log1p(b$vol_total)
pers <- function(v, f = function(x) x[!is.na(x)][1]) tapply(lim(df[[v]]), df$idencuesta, f)[as.character(p$idencuesta)]
p$indigena <- as.integer(pers("m53", function(x) any(x %in% 1:9)) == 1)
p$migrante <- as.integer(pers("m45", function(x) any(x != 1, na.rm = TRUE)) == 1)   # nacionalidad no chilena
p$sss16    <- b$sss                                                                # SSS propio en 2016 (dependiente rezagada)
ep <- pers("m27"); em <- pers("m28")
edp <- rowMeans(cbind(ep, em), na.rm = TRUE); edp[is.nan(edp)] <- NA      # promedio padre y madre
p$educ_padres <- factor(ifelse(is.na(edp), "Sin dato", ifelse(edp <= 3, "Basica o menos", ifelse(edp <= 5, "Media", "Superior"))),
                        levels = c("Basica o menos", "Media", "Superior", "Sin dato"))
xvars <- c("mujer", "edad16", "indigena", "migrante", "sss16", "ocup16", "lvol16", "educ_padres")
X <- c("mujer", "edad16", "I(edad16^2)", "indigena", "migrante", "sss16", "ocup16", "lvol16", "educ_padres")
perd <- colSums(is.na(p[, xvars])); perd <- perd[perd > 0]
p <- p[complete.cases(p[, xvars]), ]; flujo["Con covariables de 2016 completas (muestra analitica)"] <- nrow(p)
cat("Flujo de la muestra (personas):\n"); print(flujo)
cat("Perdidos por covariable:\n"); print(perd)
cat("Migrantes en la muestra analitica:", sum(p$migrante), "\n")
tb <- table(`Red 2018` = factor(p$origen, levels = lv), `Red 2023` = factor(p$destino, levels = lv))
cat("\nMatriz de movilidad 2018 x 2023 (muestra analitica):\n"); print(addmargins(tb))
cat("\n% por fila:\n"); print(round(100 * prop.table(tb, 1), 1))

# 3. ATT con entropy balancing doblemente robusto ----------------------------------------
fw <- as.formula(paste("tr ~", paste(X, collapse = " + ")))
fy <- as.formula(paste("sss_d ~ tr +", paste(X, collapse = " + ")))
smd <- function(x, g, w = rep(1, length(x))) {
  (weighted.mean(x[g == 1], w[g == 1]) - weighted.mean(x[g == 0], w[g == 0])) / sqrt((var(x[g == 1]) + var(x[g == 0])) / 2) }
evalue <- function(b, se, sd_y) { calc <- function(est) { rr <- exp(0.91 * est / sd_y); rr <- ifelse(rr < 1, 1 / rr, rr)
  rr + sqrt(rr * (rr - 1)) }
  lo <- b - 1.96 * se; hi <- b + 1.96 * se
  c(calc(b), ifelse(lo <= 0 & hi >= 0, 1, calc(ifelse(b > 0, lo, hi)))) }
wvar <- function(x, w) { m <- weighted.mean(x, w); sum(w * (x - m)^2) / sum(w) }
res <- list(); baltab <- list()
for (j in lv) for (k in setdiff(lv, j)) {
  s <- p[p$origen == j & p$destino %in% c(j, k), ]
  s$tr <- as.integer(s$destino == k)
  n_trat0 <- sum(s$tr == 1)
  # soporte comun: excluir tratados en categorias sin estables
  for (f in c("ocup16", "educ_padres", "migrante", "indigena")) {
    sin <- setdiff(unique(as.character(s[[f]][s$tr == 1])), unique(as.character(s[[f]][s$tr == 0])))
    s <- s[!(s$tr == 1 & as.character(s[[f]]) %in% sin), ]
  }
  s <- droplevels(s)
  out <- data.frame(origen = j, destino = k, n_trat = sum(s$tr == 1), n_est = sum(s$tr == 0), fuera_soporte = n_trat0 - sum(s$tr == 1),
                    bruto = mean(s$sss_d[s$tr == 1]) - mean(s$sss_d[s$tr == 0]), est = NA, ee = NA, E = NA, E_ic = NA, smd_max = NA, n_ef = NA)
  W <- tryCatch(suppressWarnings(weightit(fw, data = s, method = "ebal", estimand = "ATT")), error = function(e) NULL)
  if (!is.null(W) && !anyNA(W$weights)) {
    s$w <- W$weights
    s$w[s$tr == 0] <- s$w[s$tr == 0] * sum(s$tr == 1) / sum(s$w[s$tr == 0])
    m <- lm(fy, s, weights = w)
    r <- coeftest(m, vcov = vcovHC(m, type = "HC1"))["tr", 1:2]
    mm <- model.matrix(~ ocup16 + educ_padres, s)[, -1, drop = FALSE]
    B <- cbind(s[, c("mujer", "edad16", "indigena", "migrante", "sss16", "lvol16")], mm)
    B <- B[, sapply(B, function(x) var(x[s$tr == 1]) > 0 & var(x[s$tr == 0]) > 0), drop = FALSE]
    out$smd_max <- max(abs(sapply(B, smd, g = s$tr, w = s$w)))
    # balance por covariable (antes / despues): SMD y razon de varianzas (continuas)
    Bf <- cbind(s[, c("mujer", "edad16", "indigena", "migrante", "sss16", "lvol16")], edad16_2 = s$edad16^2, mm)
    for (v in names(Bf)) {
      x <- Bf[[v]]; cont <- v %in% c("edad16", "edad16_2", "sss16", "lvol16")
      vr <- function(w) if (!cont) NA else wvar(x[s$tr == 1], w[s$tr == 1]) / wvar(x[s$tr == 0], w[s$tr == 0])
      baltab[[length(baltab) + 1]] <- data.frame(origen = j, destino = k, var = v,
        smd_antes = smd(x, s$tr), smd_despues = smd(x, s$tr, s$w),
        vr_antes = vr(rep(1, nrow(s))), vr_despues = vr(s$w))
    }
    out$n_ef <- sum(s$w[s$tr == 0])^2 / sum(s$w[s$tr == 0]^2)
    if (out$smd_max <= 0.1) { out$est <- r[[1]]; out$ee <- r[[2]]; ev <- evalue(r[[1]], r[[2]], sd(s$sss_d)); out$E <- ev[1]; out$E_ic <- ev[2] }
  }
  res[[length(res) + 1]] <- out
}
res <- do.call(rbind, res)

# 4. Tabla y figura ------------------------------------------------------------------------
st <- function(b, se) ifelse(is.na(b), "sin balance", {
  pv <- 2 * pnorm(-abs(b / se))
  paste0(sprintf("%.2f", b), ifelse(pv < .001, "***", ifelse(pv < .01, "**", ifelse(pv < .05, "*", ifelse(pv < .1, "+", "")))), sprintf(" (%.2f)", se)) })
tab <- data.frame(`Origen 2018` = res$origen, `Destino 2023` = res$destino,
                  `N tratados / estables` = paste(res$n_trat, res$n_est, sep = " / "),
                  `Fuera de soporte` = res$fuera_soporte, `Dif. bruta` = sprintf("%.2f", res$bruto),
                  `ATT (EB doblemente robusto)` = st(res$est, res$ee),
                  `SMD max. / N ef. estables` = sprintf("%.2f / %.0f", res$smd_max, res$n_ef),
                  `E-value (punto / IC)` = ifelse(is.na(res$E), "", sprintf("%.2f / %.2f", res$E, res$E_ic)), check.names = FALSE)
cat("\n### ATT del destino 2023 dado el origen 2018 (vs. mantener la red de 2018), entropy balancing doblemente robusto ###\n")
print(tab, right = FALSE, row.names = FALSE)
writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE,
             caption = paste("Efecto del destino de red en 2023 dado el origen en 2018 sobre el estatus social subjetivo propio",
                             "(ATT frente a mantener la red de 2018). Entropy balancing doblemente robusto."))),
             paste("<p><small>Coef. (EE robustos HC1). + p<0,1; * p<0,05; ** p<0,01; *** p<0,001. Pesos de entropy balancing",
                   "(WeightIt, method = 'ebal', estimand = 'ATT') que igualan las medias de las covariables de 2016 de los estables",
                   "a las de los tratados: sexo, edad y edad^2, pueblo indigena, migrante, SSS propio 2016, clase Oesch (con NEET), volumen de la red",
                   "ocupacional (log) y educacion promedio de los padres; regresion ponderada con las mismas covariables.",
                   "'Sin balance': SMD > 0,1 tras ponderar. Fuera de soporte: tratados en categorias sin estables, excluidos.",
                   "ELSOC, muestra original, N =", nrow(p), ".</small></p>")),
           here::here("other analysis/output/tables/table_causal_eb_1823.html"))

etq <- c(baja = "Red baja", media = "Red media", alta = "Red alta", heterogenea = "Red heterogénea")
res$panel <- factor(paste("Origen 2018:", etq[res$origen]), levels = paste("Origen 2018:", etq[lv]))
res$dest  <- paste0("→ ", etq[res$destino], "  (n = ", res$n_trat, ")")
res$dest  <- factor(res$dest, levels = rev(unique(res$dest[order(match(res$destino, lv))])))
res$sig   <- ifelse(!is.na(res$est) & 2 * pnorm(-abs(res$est / res$ee)) < .05, "p < 0,05", "n.s.")
f <- res[!is.na(res$est), ]
g <- ggplot(f, aes(x = est, y = dest)) +
  geom_vline(xintercept = 0, color = "#8a8985", linewidth = 0.4) +
  geom_linerange(aes(xmin = est - 1.96 * ee, xmax = est + 1.96 * ee), color = "#2a78d6", linewidth = 0.9) +
  geom_point(aes(fill = sig), shape = 21, size = 3, color = "#2a78d6", stroke = 1.4) +
  geom_text(aes(x = est + 1.96 * ee, label = sprintf("%.2f", est)), hjust = -0.25, size = 3, color = "#52514e") +
  facet_wrap(~ panel, ncol = 2, scales = "free_y") +
  scale_fill_manual(values = c("p < 0,05" = "#2a78d6", "n.s." = "#fcfcfb"), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.2))) +
  labs(x = "Efecto sobre el SSS propio en 2023 (puntos de la escala 0–10), IC 95%", y = NULL,
       title = "Efecto del destino de red (2023) dado el origen (2018) sobre el SSS",
       subtitle = paste0("ATT frente a mantener la red de 2018 (Breen y Ermisch 2024). Entropy balancing doblemente robusto;\n",
                         "covariables de 2016: sexo, edad, pueblo indígena, migrante, SSS, clase Oesch con NEET, volumen de red,\n",
                         "educación de los padres. ",
                         "ELSOC, muestra original (N = ", nrow(p), ").")) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#e6e5e1", linewidth = 0.3), strip.text = element_text(face = "bold", hjust = 0),
        axis.text.y = element_text(color = "#0b0b0b"), legend.position = "top", legend.justification = "left",
        plot.title = element_text(face = "bold"), plot.title.position = "plot",
        plot.background = element_rect(fill = "#fcfcfb", color = NA))
ggsave(here::here("other analysis/output/images/figure_causal_eb_1823.png"), g, width = 10, height = 6, dpi = 300, bg = "#fcfcfb")

# 5. Balance de covariables antes y despues de ponderar ------------------------------------
baltab <- do.call(rbind, baltab)
lab_v <- c(mujer = "Mujer", edad16 = "Edad", edad16_2 = "Edad^2", indigena = "Pueblo indígena", migrante = "Migrante",
           sss16 = "SSS 2016", lvol16 = "Volumen de red (log)", ocup16Medio = "Oesch: medio", ocup16Alto = "Oesch: alto",
           ocup16NEET = "Oesch: NEET", `educ_padresMedia` = "Padres: media", `educ_padresSuperior` = "Padres: superior",
           `educ_padresSin dato` = "Padres: sin dato")
baltab$covariable <- factor(lab_v[baltab$var], levels = rev(lab_v))
etq_c <- c(baja = "baja", media = "media", alta = "alta", heterogenea = "heterog.")
baltab$contraste <- factor(paste0(etq_c[baltab$origen], " → ", etq_c[baltab$destino]),
                           levels = unique(paste0(etq_c[res$origen], " → ", etq_c[res$destino])))
# resumen por contraste
rs <- do.call(rbind, lapply(split(baltab, baltab$contraste), function(z) {
  z <- z[!is.na(z$smd_antes), ]; i <- which.max(abs(z$smd_antes))
  data.frame(Contraste = as.character(z$contraste[1]), `SMD max. antes` = sprintf("%.2f", max(abs(z$smd_antes))),
             `Mayor desbalance antes` = sprintf("%s (%.2f)", z$covariable[i], z$smd_antes[i]),
             `SMD max. despues` = sprintf("%.3f", max(abs(z$smd_despues))),
             `Razon de var. despues (min-max, continuas)` = sprintf("%.2f-%.2f", min(z$vr_despues, na.rm = TRUE), max(z$vr_despues, na.rm = TRUE)),
             check.names = FALSE) }))
cat("\n### Balance de covariables: resumen por contraste ###\n"); print(rs, right = FALSE, row.names = FALSE)
# detalle: covariables x contrastes, "antes -> despues"
dt <- baltab[, c("covariable", "contraste")]
dt$celda <- ifelse(is.na(baltab$smd_antes), "–", sprintf("%.2f → %.2f", baltab$smd_antes, baltab$smd_despues))
det <- reshape(dt, idvar = "covariable", timevar = "contraste", direction = "wide")
names(det) <- sub("celda.", "", names(det)); det <- det[order(match(det$covariable, lab_v)), ]
cat("\n### SMD por covariable (antes -> despues) ###\n"); print(det, right = FALSE, row.names = FALSE)
vrt <- baltab[!is.na(baltab$vr_antes), ]
vrt$celda <- sprintf("%.2f → %.2f", vrt$vr_antes, vrt$vr_despues)
vrw <- reshape(vrt[, c("covariable", "contraste", "celda")], idvar = "covariable", timevar = "contraste", direction = "wide")
names(vrw) <- sub("celda.", "", names(vrw))
cat("\n### Razon de varianzas tratados/estables, continuas (antes -> despues; ideal 1, aceptable 0,5-2) ###\n")
print(vrw, right = FALSE, row.names = FALSE)
writeLines(c(as.character(kable(rs, format = "html", row.names = FALSE, caption = "Balance de covariables por contraste (entropy balancing).")),
             as.character(kable(det, format = "html", row.names = FALSE,
                                caption = "Diferencias estandarizadas de medias (tratados - estables), antes → después de ponderar.")),
             as.character(kable(vrw, format = "html", row.names = FALSE,
                                caption = "Razón de varianzas tratados / estables (covariables continuas), antes → después de ponderar.")),
             "<p><small>Covariables de 2016. SMD: diferencia de medias dividida por la desviación estándar combinada sin ponderar. '–': sin variación en algún grupo.</small></p>"),
           here::here("other analysis/output/tables/table_causal_eb_1823_balance.html"))
# love plot
lp <- rbind(data.frame(baltab[, c("covariable", "contraste")], smd = baltab$smd_antes, momento = "Antes de ponderar"),
            data.frame(baltab[, c("covariable", "contraste")], smd = baltab$smd_despues, momento = "Después (entropy balancing)"))
lp <- lp[!is.na(lp$smd), ]
lp$momento <- factor(lp$momento, levels = c("Antes de ponderar", "Después (entropy balancing)"))
g2 <- ggplot(lp, aes(x = smd, y = covariable)) +
  annotate("rect", xmin = -0.1, xmax = 0.1, ymin = -Inf, ymax = Inf, fill = "#eef3fb") +
  geom_vline(xintercept = 0, color = "#8a8985", linewidth = 0.3) +
  geom_point(aes(shape = momento, color = momento), size = 1.9, stroke = 0.9) +
  facet_wrap(~ contraste, ncol = 4) +
  scale_shape_manual(values = c("Antes de ponderar" = 21, "Después (entropy balancing)" = 16), name = NULL) +
  scale_color_manual(values = c("Antes de ponderar" = "#eb6834", "Después (entropy balancing)" = "#2a78d6"), name = NULL) +
  labs(x = "Diferencia estandarizada de medias (tratados − estables); banda = ±0,1", y = NULL,
       title = "Balance de covariables de 2016 antes y después del entropy balancing",
       subtitle = "Contrastes origen 2018 → destino 2023 frente a mantener la red de 2018. ELSOC, muestra original.") +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_line(color = "#efeeea", linewidth = 0.3),
        panel.grid.major.x = element_blank(), strip.text = element_text(face = "bold", hjust = 0),
        axis.text.y = element_text(color = "#0b0b0b", size = 8), legend.position = "top", legend.justification = "left",
        plot.title = element_text(face = "bold"), plot.title.position = "plot",
        plot.background = element_rect(fill = "#fcfcfb", color = NA))
ggsave(here::here("other analysis/output/images/figure_causal_eb_1823_balance.png"), g2, width = 11, height = 9, dpi = 300, bg = "#fcfcfb")

# 6. Robustez: umbral de mayoria 40%, 50% (principal) y 60% ----------------------------------
# Red dominante si la clase mayor supera el umbral t y la segunda no lo supera (con t = 0,4
# dos clases pueden superarlo: esas redes pasan a las reglas de heterogenea/mixta). El resto
# de las reglas no cambia: heterogenea si las tres >= 0,25 o las dos mayores son alta y baja;
# mixta media-baja -> media; mixta alta-media -> alta. Mismas personas y covariables.
sec <- rep(NA_real_, nrow(S3)); sec[okS] <- apply(S3[okS, ], 1, function(s) sort(s, decreasing = TRUE)[2])
clasif <- function(t) ifelse(!okS, NA, ifelse(mx > t & sec <= t, dom,
                      ifelse(tri | top2 == "alta-baja", "heterogenea", ifelse(top2 == "baja-media", "media", "alta"))))
att_eb <- function(s) {
  s <- droplevels(s)
  out <- c(est = NA, ee = NA, smd_max = NA, n_ef = NA)
  W <- tryCatch(suppressWarnings(weightit(fw, data = s, method = "ebal", estimand = "ATT")), error = function(e) NULL)
  if (is.null(W) || anyNA(W$weights)) return(out)
  s$w <- W$weights; s$w[s$tr == 0] <- s$w[s$tr == 0] * sum(s$tr == 1) / sum(s$w[s$tr == 0])
  m <- lm(fy, s, weights = w); r <- coeftest(m, vcov = vcovHC(m, type = "HC1"))["tr", 1:2]
  mm <- model.matrix(~ ocup16 + educ_padres, s)[, -1, drop = FALSE]
  B <- cbind(s[, c("mujer", "edad16", "indigena", "migrante", "sss16", "lvol16")], mm)
  B <- B[, sapply(B, function(x) var(x[s$tr == 1]) > 0 & var(x[s$tr == 0]) > 0), drop = FALSE]
  out["smd_max"] <- max(abs(sapply(B, smd, g = s$tr, w = s$w))); out["n_ef"] <- sum(s$w[s$tr == 0])^2 / sum(s$w[s$tr == 0]^2)
  if (out["smd_max"] <= 0.1) out[c("est", "ee")] <- r
  out
}
umb <- c(0.4, 0.5, 0.6); rob <- list(); marg <- list()
for (t in umb) {
  d$red_t <- clasif(t)
  q <- p
  q$origen  <- d$red_t[d$ola == 3][match(q$idencuesta, d$idencuesta[d$ola == 3])]
  q$destino <- d$red_t[d$ola == 7][match(q$idencuesta, d$idencuesta[d$ola == 7])]
  marg[[as.character(t)]] <- table(factor(q$origen, levels = lv))
  for (j in lv) for (k in setdiff(lv, j)) {
    s <- q[q$origen == j & q$destino %in% c(j, k), ]; s$tr <- as.integer(s$destino == k)
    for (f in c("ocup16", "educ_padres", "migrante", "indigena")) {
      sin <- setdiff(unique(as.character(s[[f]][s$tr == 1])), unique(as.character(s[[f]][s$tr == 0])))
      s <- s[!(s$tr == 1 & as.character(s[[f]]) %in% sin), ]
    }
    r <- att_eb(s)
    rob[[length(rob) + 1]] <- data.frame(umbral = paste0(100 * t, "%"), origen = j, destino = k,
                                         n_trat = sum(s$tr == 1), n_est = sum(s$tr == 0), t(r))
  }
}
rob <- do.call(rbind, rob)
cat("\n### Robustez: red de origen 2018 segun umbral de mayoria ###\n"); print(do.call(rbind, marg))
rob$contraste <- paste0(rob$origen, " → ", rob$destino)
rob$celda <- paste0(st(rob$est, rob$ee), " [", rob$n_trat, "/", rob$n_est, "]")
tr_ <- reshape(rob[, c("contraste", "umbral", "celda")], idvar = "contraste", timevar = "umbral", direction = "wide")
names(tr_) <- sub("celda.", "Umbral ", names(tr_))
cat("\n### Robustez: ATT (EE) [N tratados / estables] segun umbral de mayoria ###\n"); print(tr_, right = FALSE, row.names = FALSE)
mtab <- data.frame(Umbral = names(marg), do.call(rbind, marg), check.names = FALSE)
writeLines(c(as.character(kable(mtab, format = "html", row.names = FALSE, caption = "Red de origen 2018 segun el umbral de mayoria (personas).")),
             as.character(kable(tr_, format = "html", row.names = FALSE,
             caption = "Robustez: ATT del destino 2023 dado el origen 2018 segun el umbral de mayoria para clasificar la red (entropy balancing doblemente robusto).")),
             paste("<p><small>Coef. (EE robustos HC1) [N tratados / N estables]. + p<0,1; * p<0,05; ** p<0,01; *** p<0,001.",
                   "Red dominante si la clase mayor supera el umbral y la segunda no; el resto de las reglas y las covariables no cambian.",
                   "'Sin balance': SMD > 0,1 tras ponderar. Umbral 50% = especificacion principal. ELSOC, muestra original, N =", nrow(p), ".</small></p>")),
           here::here("other analysis/output/tables/table_causal_eb_1823_umbral.html"))
rob$umbral <- factor(rob$umbral, levels = c("60%", "50%", "40%"))
rob$panel  <- factor(paste("Origen 2018:", etq[rob$origen]), levels = paste("Origen 2018:", etq[lv]))
rob$dest   <- factor(paste("→", etq[rob$destino]), levels = rev(paste("→", etq[lv])))
g3 <- ggplot(rob[!is.na(rob$est), ], aes(x = est, y = dest, color = umbral, group = umbral)) +
  geom_vline(xintercept = 0, color = "#8a8985", linewidth = 0.4) +
  geom_linerange(aes(xmin = est - 1.96 * ee, xmax = est + 1.96 * ee), linewidth = 0.8, position = position_dodge(width = 0.6)) +
  geom_point(size = 2.3, position = position_dodge(width = 0.6)) +
  facet_wrap(~ panel, ncol = 2, scales = "free_y") +
  scale_color_manual(values = c("40%" = "#2a78d6", "50%" = "#1baf7a", "60%" = "#eb6834"), breaks = c("40%", "50%", "60%"),
                     name = "Umbral de mayoría") +
  labs(x = "Efecto sobre el SSS propio en 2023 (puntos de la escala 0–10), IC 95%", y = NULL,
       title = "Robustez al umbral de mayoría para clasificar la red",
       subtitle = "ATT frente a mantener la red de 2018. Entropy balancing doblemente robusto; mismas personas y covariables de 2016.") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#e6e5e1", linewidth = 0.3), strip.text = element_text(face = "bold", hjust = 0),
        axis.text.y = element_text(color = "#0b0b0b"), legend.position = "top", legend.justification = "left",
        plot.title = element_text(face = "bold"), plot.title.position = "plot",
        plot.background = element_rect(fill = "#fcfcfb", color = NA))
ggsave(here::here("other analysis/output/images/figure_causal_eb_1823_umbral.png"), g3, width = 10, height = 6.5, dpi = 300, bg = "#fcfcfb")
