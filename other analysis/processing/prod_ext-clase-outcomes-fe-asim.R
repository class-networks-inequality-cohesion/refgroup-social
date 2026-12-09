# FE simetrico y asimetrico (Allison 2019): extensity por clase y confianza / ayuda ------------
# Tratamiento: extensity de la red por clase (generador de posiciones) = n de ocupaciones de la
#   clase con >= 1 conocido: alta (0-4: medico, abogado, prof. universitario, gerente), media
#   (0-4: contador, secretaria, vendedor de tienda, parvularia), baja (0-5: mozo, mecanico,
#   taxista, vendedor ambulante, aseador). Las tres clases entran juntas.
# Outcomes (mismas definiciones que prod_sss-ingreso-fe-asim.R):
#   confianza  : indice de confianza interpersonal (1-3), promedio de c02, c03, c04 (1 = baja
#                confianza, 2 = depende, 3 = alta confianza)
#   inst_pol   : confianza en instituciones politicas (1-5), promedio de gobierno, partidos,
#                Congreso y Presidente/a (c05_01, c05_02, c05_07, c05_08)
#   ayuda_econ : dono dinero a caridad (c07_05; 1 = nunca, 2 = una o dos veces, 3 = mas de dos)
#   volunt     : hizo voluntariado (c07_04; misma escala)
# Panel: olas con generador (2016, 2018, 2021, 2023); la muestra refresco solo respondio el
#   generador en 2018, por lo que la variacion intra-persona proviene de la muestra original.
#   Muestra comun por outcome (outcome, extensity de las 3 clases y controles validos). Por defecto,
#   panel balanceado: personas con observaciones validas en las 4 olas. Uso:
#     Rscript processing/prod_ext-clase-outcomes-fe-asim.R [min_olas]   (default 4; 2 = todas
#     las personas con >= 2 olas validas; las tablas llevan el sufijo _min<min_olas> si no es 4)
# Controles: universitaria completa o mas (m01 = 9, 10) y fuera del mercado laboral (m02 = 4, 5,
#   7, 8, 9; ref.: trabaja o desempleado buscando).
# Descomposicion asimetrica por clase: D = ext_t - ext_t-1 (ola previa observada; 0 en la primera);
#   G+ = suma acumulada de max(D, 0); G- = suma acumulada de max(-D, 0). Simetria: b+ + b- = 0.
# Modelos (EF de persona y ola; EE agrupados por persona):
#   (1) simetrico  (2) simetrico + controles  (3) asimetrico  (4) asimetrico + controles
# Prueba de leads (exogeneidad estricta / causalidad inversa): se agrega el cambio de extensity hacia
#   la ola siguiente observada (simetrico) o la ganancia y perdida futuras (asimetrico). Si la red
#   futura predice el outcome actual (leads != 0), el outcome anticipa o produce la red. Se estima
#   en la muestra con ola siguiente (se pierde la ultima ola de cada persona), con y sin leads.
# Output: output/tables/table_ext_clase_fe_asim_<outcome>.html, table_ext_clase_fe_asim_resumen.html,
#   table_ext_clase_fe_asim_leads_<outcome>.html y table_ext_clase_fe_asim_leads_resumen.html

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, fixest, knitr)
min_olas <- as.integer(commandArgs(trailingOnly = TRUE)[1]); if (is.na(min_olas)) min_olas <- 4L
stopifnot(min_olas %in% 2:4)
sf <- if (min_olas == 4) "" else paste0("_min", min_olas)              # sufijo de los archivos de salida
txt_muestra <- if (min_olas == 4) "panel balanceado: personas con observaciones válidas en las cuatro olas" else
  paste("personas con al menos", min_olas, "olas válidas")

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
d0 <- elsoc_long_2016_2023
d0 <- d0[d0$ola %in% c(1, 3, 5, 7), ]
miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))
cls  <- c("alta", "media", "baja")
it <- list(alta  = c("r01_08", "r01_06", "r01_13", "r01_01"),
           media = c("r01_12", "r01_03", "r01_05", "r01_09"),
           baja  = c("r01_11", "r01_04", "r01_10", "r01_02", "r01_07"))

# Extensity por clase -------------------------------------------------------------------------
for (k in cls) {
  M <- sapply(it[[k]], function(v) lim(d0[[v]]))
  d0[[paste0("ext_", k)]] <- ifelse(complete.cases(M), rowSums(M > 1), NA)
}

# Outcomes y controles ------------------------------------------------------------------------
rec <- function(v, a) { z <- lim(d0[[v]]); a[match(z, 1:3)] }
d0$confianza  <- rowMeans(cbind(rec("c02", c(3, 1, 2)), rec("c03", c(3, 1, 2)), rec("c04", c(1, 3, 2))))
d0$inst_pol   <- rowMeans(sapply(c("c05_01", "c05_02", "c05_07", "c05_08"), function(v) lim(d0[[v]])))
d0$ayuda_econ <- lim(d0$c07_05)
d0$volunt     <- lim(d0$c07_04)
m01 <- lim(d0$m01); d0$univ <- ifelse(m01 %in% 1:10, as.integer(m01 >= 9), NA)
m02 <- lim(d0$m02); d0$fuera_lab <- ifelse(m02 %in% c(1, 2, 3, 6), 0L, ifelse(m02 %in% c(4, 5, 7, 8, 9), 1L, NA))

ys <- c(confianza = "Índice de confianza interpersonal (1-3)", inst_pol = "Confianza en instituciones políticas (1-5)",
        ayuda_econ = "Ayuda económica: donó dinero a caridad (1-3)", volunt = "Voluntariado (1-3)")
ext  <- paste0("ext_", cls)
gpm  <- c(paste0("gp_", cls), paste0("gm_", cls))
ctl  <- "univ + fuera_lab"
star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
sim  <- function(z, k) {
  a <- paste0("gp_", k); b <- paste0("gm_", k)
  if (!a %in% names(coef(z))) return(c(NA, NA, NA))
  V <- vcov(z); s <- coef(z)[a] + coef(z)[b]; e <- sqrt(V[a, a] + V[b, b] + 2 * V[a, b])
  c(s, e, 2 * pnorm(-abs(s / e)))
}

prepara <- function(y) {
  d <- d0[complete.cases(d0[, c(y, ext, "univ", "fuera_lab")]), ]
  d <- d[d$idencuesta %in% names(which(table(d$idencuesta) >= min_olas)), ]
  d <- d[order(d$idencuesta, d$ola), ]
  first <- c(TRUE, d$idencuesta[-1] != d$idencuesta[-nrow(d)])
  last  <- c(d$idencuesta[-1] != d$idencuesta[-nrow(d)], TRUE)
  for (k in cls) {
    a <- d[[paste0("ext_", k)]]; dk <- c(NA, diff(a)); dk[first] <- 0
    d[[paste0("gp_", k)]] <- ave(pmax(dk, 0), d$idencuesta, FUN = cumsum)
    d[[paste0("gm_", k)]] <- ave(pmax(-dk, 0), d$idencuesta, FUN = cumsum)
    nx <- c(dk[-1], NA); nx[last] <- NA                                  # cambio hacia la ola siguiente observada
    d[[paste0("ld_", k)]] <- nx                                         # lead simetrico
    d[[paste0("lp_", k)]] <- pmax(nx, 0); d[[paste0("lm_", k)]] <- pmax(-nx, 0)   # leads asimetricos
  }
  d
}

nota <- paste("<p><small>Coeficientes con EE agrupados por persona entre paréntesis. + p<0,1; * p<0,05; ** p<0,01;",
  "*** p<0,001. Extensity = n de ocupaciones de la clase con al menos un conocido (generador de posiciones): alta 0-4",
  "(médico, abogado, profesor universitario, gerente), media 0-4 (contador, secretaria, vendedor de tienda, parvularia),",
  "baja 0-5 (mozo, mecánico, taxista, vendedor ambulante, aseador). Ganancias (pérdidas) = suma acumulada de los",
  "aumentos (disminuciones, en valor absoluto) respecto de la ola previa observada; 0 en la primera ola válida",
  "(Allison 2019); un coeficiente negativo de pérdidas indica que perder extensity baja el outcome. Simetría: prueba",
  "de b+ + b- = 0. Controles: universitaria completa o más; fuera del mercado laboral (ref.: ocupado o desempleado",
  "buscando trabajo). Olas 2016, 2018, 2021 y 2023; muestra común a los cuatro modelos (", txt_muestra,
  ").</small></p>")
vars <- c(rbind(paste0("ext_", cls)), as.vector(rbind(paste0("gp_", cls), paste0("gm_", cls))), "univ", "fuera_lab")
lab  <- c(paste("Extensity", cls), as.vector(rbind(paste("Ganancias extensity", cls), paste("Pérdidas extensity", cls))),
          "Universitaria completa o más", "Fuera del mercado laboral")

res <- list()
for (y in names(ys)) {
  d <- prepara(y)
  cat("\n\n==================== ", y, " ====================\n")
  cat("Muestra: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")
  print(table(ola = d$ola, muestra = d$muestra))
  cat("DE intra-persona: outcome =", round(sd(d[[y]] - ave(d[[y]], d$idencuesta)), 3), "| extensity:",
      round(sapply(ext, function(v) sd(d[[v]] - ave(d[[v]], d$idencuesta))), 2), "\n")
  f <- function(rhs) as.formula(paste(y, "~", rhs, "| idencuesta + ola"))
  m <- list(`(1)` = feols(f(paste(ext, collapse = " + ")), d, cluster = ~idencuesta),
            `(2)` = feols(f(paste(paste(ext, collapse = " + "), "+", ctl)), d, cluster = ~idencuesta),
            `(3)` = feols(f(paste(gpm, collapse = " + ")), d, cluster = ~idencuesta),
            `(4)` = feols(f(paste(paste(gpm, collapse = " + "), "+", ctl)), d, cluster = ~idencuesta))
  print(etable(m, digits = 4, se.below = TRUE))
  w <- function(z, pat) if (any(grepl(pat, names(coef(z))))) sprintf("%.3f", wald(z, keep = pat, print = FALSE)$p) else ""
  cat("Wald conjuntos | simetria por clase (modelo 4):\n")
  for (nm in names(m)) cat(" ", nm, ": ext", w(m[[nm]], "^ext_"), "| gan.", w(m[[nm]], "^gp_"), "| per.", w(m[[nm]], "^gm_"), "\n")
  for (k in cls) { r <- sim(m[[4]], k); cat(sprintf("  simetria %-5s: %.4f (%.4f) p = %.3f\n", k, r[1], r[2], r[3])) }

  filas <- do.call(rbind, lapply(seq_along(vars), function(i) {
    v <- vars[i]
    b <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
    s <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
    rbind(c(lab[i], b), c("", s))
  }))
  pie <- rbind(c("Especificación", "Simétrica", "Simétrica", "Asimétrica", "Asimétrica"),
               c("Controles", "No", "Sí", "No", "Sí"),
               c("EF persona y ola", rep("Sí", 4)),
               c("Wald extensity = 0 (p)", sapply(m, w, pat = "^ext_")),
               c("Wald ganancias = 0 (p)", sapply(m, w, pat = "^gp_")),
               c("Wald pérdidas = 0 (p)", sapply(m, w, pat = "^gm_")),
               do.call(rbind, lapply(cls, function(k) c(paste("Simetría", k, "(p)"),
                 sapply(m, function(z) { r <- sim(z, k); if (is.na(r[1])) "" else sprintf("%.3f", r[3]) })))),
               c("Media del outcome", rep(sprintf("%.3f", mean(d[[y]])), 4)),
               c("Observaciones", sapply(m, nobs)),
               c("Personas", sapply(m, function(z) length(unique(d$idencuesta[obs(z)])))),
               c("R2 intra", sapply(m, function(z) sprintf("%.4f", r2(z, "wr2")))))
  tab <- as.data.frame(rbind(filas, pie)); names(tab) <- c("", names(m))
  writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE, align = c("l", rep("c", 4)),
               caption = paste(ys[[y]], "y extensity de la red por clase: efectos fijos simétricos y asimétricos (persona y ola)."))),
               nota), here::here(paste0("other analysis/output/tables/table_ext_clase_fe_asim_", y, sf, ".html")))
  res[[y]] <- m
}

# Resumen: modelos con controles, simetrico (2) y asimetrico (4) por outcome ---------------------
cel <- function(z, v) if (v %in% names(coef(z))) sprintf("%.3f%s<br>(%.3f)", coef(z)[v], star(pvalue(z)[v]), se(z)[v]) else ""
rs <- do.call(rbind, lapply(names(ys), function(y) {
  m2 <- res[[y]][[2]]; m4 <- res[[y]][[4]]
  c(ys[[y]], sapply(cls, function(k) cel(m2, paste0("ext_", k))),
    as.vector(sapply(cls, function(k) c(cel(m4, paste0("gp_", k)), cel(m4, paste0("gm_", k)),
                                        sprintf("%.3f", sim(m4, k)[3])))), nobs(m4))
}))
colnames(rs) <- c("Outcome", paste("Simétrico:", cls),
                  as.vector(sapply(cls, function(k) paste(c("Ganancias", "Pérdidas", "Simetría (p)"), k))), "N")
writeLines(c(as.character(kable(as.data.frame(rs), format = "html", row.names = FALSE, escape = FALSE,
             caption = "Resumen: extensity de la red por clase y outcomes (modelos con controles; EF de persona y ola).")),
             nota), here::here(paste0("other analysis/output/tables/table_ext_clase_fe_asim_resumen", sf, ".html")))

# Prueba de leads -------------------------------------------------------------------------------
ld <- paste0("ld_", cls); lpm <- c(paste0("lp_", cls), paste0("lm_", cls))
nota_l <- paste("<p><small>Coeficientes con EE agrupados por persona entre paréntesis. + p<0,1; * p<0,05; ** p<0,01;",
  "*** p<0,001. Prueba de leads: se agrega el cambio de extensity hacia la ola siguiente observada (modelo simétrico) o",
  "la ganancia y la pérdida futuras (modelo asimétrico). Si la red futura predice el outcome actual, el outcome anticipa",
  "o produce la red (violación de exogeneidad estricta). Muestra: personas-ola con una ola siguiente observada (se",
  "pierde la última ola de cada persona); los modelos sin leads se reestiman en la misma muestra. Todos los modelos",
  "incluyen controles (universitaria completa o más, fuera del mercado laboral) y EF de persona y ola. Extensity =",
  "n de ocupaciones de la clase con al menos un conocido. Olas 2016, 2018, 2021 y 2023;", txt_muestra, ".</small></p>")
vl <- c(paste0("ext_", cls), paste0("ld_", cls), as.vector(rbind(paste0("gp_", cls), paste0("gm_", cls))),
        as.vector(rbind(paste0("lp_", cls), paste0("lm_", cls))))
ll <- c(paste("Extensity", cls), paste("Lead: cambio futuro extensity", cls),
        as.vector(rbind(paste("Ganancias extensity", cls), paste("Pérdidas extensity", cls))),
        as.vector(rbind(paste("Lead: ganancia futura", cls), paste("Lead: pérdida futura", cls))))
resl <- list()
for (y in names(ys)) {
  d <- prepara(y); d <- d[!is.na(d$ld_alta), ]
  f <- function(rhs) as.formula(paste(y, "~", rhs, "+", ctl, "| idencuesta + ola"))
  m <- list(`(1)` = feols(f(paste(ext, collapse = " + ")), d, cluster = ~idencuesta),
            `(2)` = feols(f(paste(c(ext, ld), collapse = " + ")), d, cluster = ~idencuesta),
            `(3)` = feols(f(paste(gpm, collapse = " + ")), d, cluster = ~idencuesta),
            `(4)` = feols(f(paste(c(gpm, lpm), collapse = " + ")), d, cluster = ~idencuesta))
  cat("\n\n==================== LEADS:", y, "====================\n")
  cat("Muestra con ola siguiente: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")
  print(etable(m, digits = 4, se.below = TRUE, keep = "ext_|ld_|gp_|gm_|lp_|lm_"))
  w <- function(z, pat) if (any(grepl(pat, names(coef(z))))) sprintf("%.3f", wald(z, keep = pat, print = FALSE)$p) else ""
  cat("Wald leads = 0: simetrico", w(m[[2]], "^ld_"), "| asimetrico (todos)", w(m[[4]], "^l[pm]_"),
      "| ganancias futuras", w(m[[4]], "^lp_"), "| perdidas futuras", w(m[[4]], "^lm_"), "\n")
  filas <- do.call(rbind, lapply(seq_along(vl), function(i) {
    v <- vl[i]
    b <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
    s <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
    rbind(c(ll[i], b), c("", s))
  }))
  pie <- rbind(c("Especificación", "Simétrica", "Simétrica + leads", "Asimétrica", "Asimétrica + leads"),
               c("Wald leads = 0 (p)", "", w(m[[2]], "^ld_"), "", w(m[[4]], "^l[pm]_")),
               c("Wald ganancias futuras = 0 (p)", "", "", "", w(m[[4]], "^lp_")),
               c("Wald pérdidas futuras = 0 (p)", "", "", "", w(m[[4]], "^lm_")),
               c("Observaciones", sapply(m, nobs)),
               c("Personas", sapply(m, function(z) length(unique(d$idencuesta[obs(z)])))))
  tab <- as.data.frame(rbind(filas, pie)); names(tab) <- c("", names(m))
  writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE, align = c("l", rep("c", 4)),
               caption = paste(ys[[y]], "y extensity por clase: prueba de leads (EF de persona y ola)."))),
               nota_l), here::here(paste0("other analysis/output/tables/table_ext_clase_fe_asim_leads_", y, sf, ".html")))
  resl[[y]] <- list(m = m, w = c(sim = w(m[[2]], "^ld_"), asim = w(m[[4]], "^l[pm]_"),
                                 gan = w(m[[4]], "^lp_"), per = w(m[[4]], "^lm_")))
}
rl <- do.call(rbind, lapply(names(ys), function(y) {
  m <- resl[[y]]$m
  c(ys[[y]], sapply(cls, function(k) cel(m[[2]], paste0("ld_", k))), resl[[y]]$w[["sim"]],
    as.vector(sapply(cls, function(k) c(cel(m[[4]], paste0("lp_", k)), cel(m[[4]], paste0("lm_", k))))),
    resl[[y]]$w[["asim"]], nobs(m[[2]]))
}))
colnames(rl) <- c("Outcome", paste("Lead cambio", cls), "Wald leads sim. (p)",
                  as.vector(sapply(cls, function(k) paste(c("Lead ganancia", "Lead pérdida"), k))), "Wald leads asim. (p)", "N")
writeLines(c(as.character(kable(as.data.frame(rl), format = "html", row.names = FALSE, escape = FALSE,
             caption = "Resumen de la prueba de leads: ¿la red futura predice el outcome actual?")),
             nota_l), here::here(paste0("other analysis/output/tables/table_ext_clase_fe_asim_leads_resumen", sf, ".html")))
