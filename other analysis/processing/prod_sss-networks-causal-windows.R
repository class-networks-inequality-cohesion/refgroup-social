# Experimento causal por ventana: origen 2016, destino 2018, 2021 o 2023 -----------------
# Replica prod_sss-networks-causal.R con entropy balancing (EB) solamente, para tres ventanas
# con origen fijo en 2016: 2016-2018, 2016-2021, 2016-2023.
#   - Red de clase en 4 posiciones (baja, media, alta, heterogenea) como en el script principal.
#   - Origenes: solo baja, media y alta. Tratamientos dentro de cada origen: Estable (ref.),
#     Ascendente, Descendente, Heterogenea (destino heterogeneo).
#   - Complementario: pasos de un nivel hacia red media (baja->media, alta->media vs. estable).
#   - Pesos: entropy balancing (Hainmueller 2012; WeightIt, method = "ebal", estimand = "ATT"),
#     estables reponderados para igualar las medias de las covariables de los tratados.
#   - Estimacion doblemente robusta: MCO ponderado con covariables; EE agrupados por comuna de
#     entrada; E-values (Ding & VanderWeele 2016).
#   - Covariables en 2016: sexo, edad (decadas, centrada en 45) y edad^2, pueblo indigena,
#     maximo educacional de los padres, SSS propio, educacion, clase Oesch (3 niveles + NEET),
#     posicion politica, volumen de la red (log).
#   - Soporte comun: se excluye a quienes parten en red baja con clase Oesch media o alta.
#   - Resultado: SSS propio (d01_01) en la ola de destino.
#   - Muestra fija: solo personas con red y SSS en 2016, 2018, 2021 y 2023 (identica en las
#     tres ventanas), para que las diferencias entre ventanas no se deban a la atricion.
# Output: output/tables/table_causal_eb_windows.html, output/images/figure_causal_eb_windows.png

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, sandwich, lmtest, ggplot2, WeightIt, knitr)

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
load(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))
df <- elsoc_long_2016_2023
miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))

# 1. Posicion de red y covariables por ola (igual que el script principal) ---------------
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
d$sss  <- lim(d$d01_01)
d$educ <- lim(d$m01)
c15 <- as.numeric(d$c15)
d$ideol <- ifelse(c15 %in% 0:4, "Izquierda", ifelse(c15 == 5, "Centro", ifelse(c15 %in% 6:10, "Derecha", "Ninguna/NS")))
oe <- oesch_long[, c("id", "ola", "vert3")]
d$ocup <- c("NEET", "Bajo", "Medio", "Alto")[oe$vert3[match(paste(d$idencuesta, d$ola), paste(oe$id, oe$ola))]]
d <- d[!is.na(d$red4) & !is.na(d$sss), ]

pers <- function(v, ids, f = function(x) x[!is.na(x)][1]) tapply(lim(df[[v]]), df$idencuesta, f)[as.character(ids)]
educ_par <- function(x) factor(ifelse(is.na(x), "Sin dato", ifelse(x <= 3, "Basica o menos", ifelse(x <= 5, "Media", "Superior"))),
                               levels = c("Basica o menos", "Media", "Superior", "Sin dato"))
com <- tapply(df$comuna_cod, df$idencuesta, function(x) x[!is.na(x)][1])

# 2. Datos de una ventana 2016 -> destino ----------------------------------------------
ventana <- function(ola_d) {
  o <- d[d$ola == 1, ]; f <- d[d$ola == ola_d, ]
  o <- o[o$idencuesta %in% f$idencuesta, ]; f <- f[match(o$idencuesta, f$idencuesta), ]
  p <- data.frame(idencuesta = o$idencuesta, origen = o$red4, destino = f$red4, sss_d = f$sss, sss_o = o$sss)
  p$tratamiento <- with(p, ifelse(destino == origen, "Estable", ifelse(destino == "heterogenea", "Heterogenea",
                         ifelse(origen == "heterogenea", "Desde heterogenea",
                                ifelse(niv[destino] > niv[origen], "Ascendente", "Descendente")))))
  p$educ_o  <- factor(cut(o$educ, c(0, 3, 5, 7, 10), labels = c("Basica o menos", "Media", "Tecnica", "Universitaria")))
  p$ocup_o  <- factor(o$ocup, levels = c("Bajo", "Medio", "Alto", "NEET"))   # "Sin info" -> NA
  p$ideol_o <- factor(o$ideol, levels = c("Ninguna/NS", "Izquierda", "Centro", "Derecha"))
  p$lvol_o  <- log1p(o$vol_total)
  p$edad_o  <- (lim(o$m0_edad) - 45) / 10
  p$mujer   <- as.integer(lim(o$m0_sexo) == 2)
  ep <- pers("m27", p$idencuesta); em <- pers("m28", p$idencuesta)
  p$educ_padres <- educ_par(ifelse(is.na(ep) & is.na(em), NA, pmax(ep, em, na.rm = TRUE)))
  p$indigena <- as.integer(pers("m53", p$idencuesta, function(x) any(x %in% 1:9)) == 1)
  p$comuna0  <- com[as.character(p$idencuesta)]
  n <- c(con_red_sss_2016_y_destino = nrow(p))
  p <- p[complete.cases(p[, c(xvars, "sss_d")]), ]; n["covariables_completas"] <- nrow(p)
  p <- p[!(p$origen == "baja" & p$ocup_o %in% c("Medio", "Alto")), ]; n["soporte_comun"] <- nrow(p)
  p <- p[p$origen != "heterogenea", ]; n["origen_baja_media_alta"] <- nrow(p)
  attr(p, "flujo") <- n
  p
}

X <- c("mujer", "edad_o", "I(edad_o^2)", "indigena", "educ_padres", "sss_o", "educ_o", "ocup_o", "ideol_o", "lvol_o")
xvars <- c("mujer", "edad_o", "indigena", "educ_padres", "sss_o", "educ_o", "ocup_o", "ideol_o", "lvol_o")
fw <- as.formula(paste("tr ~", paste(X, collapse = " + ")))
fy <- as.formula(paste("sss_d ~ tr +", paste(X, collapse = " + ")))
smd <- function(x, g, w = rep(1, length(x))) {
  (weighted.mean(x[g == 1], w[g == 1]) - weighted.mean(x[g == 0], w[g == 0])) / sqrt((var(x[g == 1]) + var(x[g == 0])) / 2) }
evalue <- function(b, se, sd_y) { calc <- function(est) { rr <- exp(0.91 * est / sd_y); rr <- ifelse(rr < 1, 1 / rr, rr)
  rr + sqrt(rr * (rr - 1)) }
  lo <- b - 1.96 * se; hi <- b + 1.96 * se
  c(calc(b), ifelse(lo <= 0 & hi >= 0, 1, calc(ifelse(b > 0, lo, hi)))) }

# 3. Un contraste EB doblemente robusto ------------------------------------------------
eb_att <- function(s) {
  s <- droplevels(s)
  W <- tryCatch(suppressWarnings(weightit(fw, data = s, method = "ebal", estimand = "ATT")), error = function(e) NULL)
  w <- if (is.null(W)) NA else W$weights
  if (anyNA(w) || sum(w[s$tr == 0]) <= 0) return(c(est = NA, ee = NA, E = NA, E_ic = NA, smd_max = NA, n_ef = NA))
  w[s$tr == 0] <- w[s$tr == 0] * sum(s$tr == 1) / sum(w[s$tr == 0])
  s$w <- w
  m <- lm(fy, s, weights = w)
  r <- coeftest(m, vcov = vcovCL(m, cluster = ~comuna0))["tr", 1:2]
  mm <- model.matrix(~ educ_padres + educ_o + ocup_o + ideol_o, s)[, -1, drop = FALSE]
  B <- cbind(s[, c("mujer", "edad_o", "indigena", "sss_o", "lvol_o")], mm)
  B <- B[, sapply(B, function(x) var(x[s$tr == 1]) > 0 & var(x[s$tr == 0]) > 0), drop = FALSE]
  out <- c(est = r[[1]], ee = r[[2]], setNames(evalue(r[[1]], r[[2]], sd(s$sss_d)), c("E", "E_ic")),
           smd_max = max(abs(sapply(B, smd, g = s$tr, w = s$w))), n_ef = sum(w[s$tr == 0])^2 / sum(w[s$tr == 0]^2))
  if (out["smd_max"] > 0.1) out[c("est", "ee", "E", "E_ic")] <- NA   # EB sin solucion: no balancea
  out
}

contrastes <- rbind(
  data.frame(origen = "baja",  trat = c("Ascendente", "Heterogenea"), tipo = "Principal"),
  data.frame(origen = "media", trat = c("Ascendente", "Descendente", "Heterogenea"), tipo = "Principal"),
  data.frame(origen = "alta",  trat = c("Descendente", "Heterogenea"), tipo = "Principal"),
  data.frame(origen = c("baja", "alta"), trat = "Paso a media", tipo = "Complementario"))

anios <- c(`3` = 2018, `5` = 2021, `7` = 2023)
# Muestra fija: las mismas personas en las tres ventanas (red y SSS en 2016, 2018, 2021 y 2023)
ps <- lapply(names(anios), function(w) ventana(as.numeric(w))); names(ps) <- names(anios)
flujos <- lapply(ps, attr, "flujo")
ids_fijos <- Reduce(intersect, lapply(ps, function(p) p$idencuesta))
cat("Muestra fija (presentes en las tres ventanas):", length(ids_fijos), "personas\n")
res <- list()
for (w in names(anios)) {
  p <- ps[[w]][ps[[w]]$idencuesta %in% ids_fijos, ]
  flujos[[w]]["muestra_fija_3_ventanas"] <- nrow(p)
  cat("\n=== Ventana 2016 ->", anios[w], "| personas:", nrow(p), "===\n")
  print(table(origen = factor(p$origen, levels = names(niv)), destino = factor(p$destino, levels = c(names(niv), "heterogenea"))))
  for (i in seq_len(nrow(contrastes))) {
    j <- contrastes$origen[i]; t <- contrastes$trat[i]
    if (t == "Paso a media") {
      s <- p[p$origen == j & p$destino %in% c(j, "media"), ]; s$tr <- as.integer(s$destino == "media")
    } else {
      s <- p[p$origen == j & p$tratamiento %in% c("Estable", t), ]; s$tr <- as.integer(s$tratamiento == t)
    }
    r <- eb_att(s)
    res[[length(res) + 1]] <- data.frame(ventana = paste0("2016–", anios[w]), contrastes[i, ],
                                         n_trat = sum(s$tr == 1), n_est = sum(s$tr == 0), t(r), row.names = NULL)
  }
}
res <- do.call(rbind, res)
cat("\nFlujo de la muestra por ventana (personas):\n"); print(do.call(cbind, setNames(flujos, paste0("2016-", anios))))

# 4. Tabla y figura -----------------------------------------------------------------------
st <- function(b, se) ifelse(is.na(b), "sin balance", {
  p <- 2 * pnorm(-abs(b / se))
  paste0(sprintf("%.2f", b), ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", "")))), sprintf(" (%.2f)", se)) })
etq <- c(Ascendente = "Ascendente", Descendente = "Descendente", Heterogenea = "Hacia red heterogénea", `Paso a media` = "Paso a red media")
res$contraste <- paste0(etq[res$trat], " (desde red ", res$origen, ")")
res$celda <- paste0(st(res$est, res$ee), " [", res$n_trat, "/", res$n_est, "]")
tab <- reshape(res[, c("tipo", "contraste", "ventana", "celda")], idvar = c("tipo", "contraste"), timevar = "ventana", direction = "wide")
names(tab) <- sub("celda.", "", names(tab))
diag <- reshape(transform(res[, c("contraste", "ventana")], d = sprintf("%.2f / %.0f / %.2f", res$smd_max, res$n_ef, res$E))[, c("contraste", "ventana", "d")],
                idvar = "contraste", timevar = "ventana", direction = "wide")
names(diag) <- sub("d.", "", names(diag))
cat("\n### Entropy balancing doblemente robusto: efecto sobre el SSS propio (ATT vs. mantener la red de 2016) ###\n")
cat("Celdas: coef (EE) [N tratados / N estables]\n"); print(tab, right = FALSE, row.names = FALSE)
cat("\nDiagnostico: SMD max. tras ponderar / N efectivo de estables / E-value (punto)\n"); print(diag, right = FALSE, row.names = FALSE)
writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE,
             caption = paste("Efecto de la trayectoria de red sobre el estatus social subjetivo propio por ventana (origen 2016).",
                             "Entropy balancing doblemente robusto, ATT frente a mantener la red de 2016."))),
             paste("<p><small>Coef. (EE agrupados por comuna) [N tratados / N estables]. + p<0,1; * p<0,05; ** p<0,01; *** p<0,001.",
                   "Pesos de entropy balancing (WeightIt, method = 'ebal', estimand = 'ATT') que igualan las medias de las covariables",
                   "de 2016 de los estables a las de los tratados; regresion ponderada con las mismas covariables. Paso a red media:",
                   "destino media frente a mantenerse en la red de origen. Origen baja: solo clase Oesch baja o NEET (soporte comun).",
                   "'Sin balance': entropy balancing no logra SMD < 0,1 (sin soporte suficiente entre los estables).",
                   "Mismas personas en las tres ventanas (red y SSS en 2016, 2018, 2021 y 2023; N =", length(ids_fijos), ").",
                   "ELSOC, muestra original.</small></p>")),
           here::here("other analysis/output/tables/table_causal_eb_windows.html"))

res$contraste <- factor(res$contraste, levels = rev(unique(res$contraste)))
res$tipo <- factor(res$tipo, levels = c("Principal", "Complementario"))
dg <- position_dodge(width = 0.6)
res$ventana <- factor(res$ventana, levels = c("2016–2023", "2016–2021", "2016–2018"))
g <- ggplot(res[!is.na(res$est), ], aes(x = est, y = contraste, color = ventana, group = ventana)) +
  geom_vline(xintercept = 0, color = "#8a8985", linewidth = 0.4) +
  geom_linerange(aes(xmin = est - 1.96 * ee, xmax = est + 1.96 * ee), linewidth = 0.8, position = dg) +
  geom_point(size = 2.4, position = dg) +
  geom_text(aes(x = est + 1.96 * ee, label = sprintf("%.2f", est)), hjust = -0.2, size = 2.7, color = "#52514e",
            position = dg, show.legend = FALSE) +
  facet_grid(tipo ~ ., scales = "free_y", space = "free_y") +
  scale_color_manual(values = c("2016–2018" = "#2a78d6", "2016–2021" = "#eb6834", "2016–2023" = "#1baf7a"),
                     breaks = c("2016–2018", "2016–2021", "2016–2023"), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(x = "Efecto sobre el SSS propio (puntos de la escala 0–10), IC 95%", y = NULL,
       title = "Efecto de la trayectoria de red sobre el SSS, por ventana",
       subtitle = paste0("ATT frente a mantener la red de 2016. Entropy balancing doblemente robusto;\ncovariables de 2016, incluido el SSS. ",
                         "Mismas personas en las tres ventanas (N = ", length(ids_fijos), "). ELSOC, muestra original.")) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#e6e5e1", linewidth = 0.3), strip.text = element_text(face = "bold"),
        axis.text.y = element_text(color = "#0b0b0b"), legend.position = "top", legend.justification = "left",
        plot.title = element_text(face = "bold"), plot.title.position = "plot",
        plot.background = element_rect(fill = "#fcfcfb", color = NA))
ggsave(here::here("other analysis/output/images/figure_causal_eb_windows.png"), g, width = 8.5, height = 7.5, dpi = 300, bg = "#fcfcfb")
