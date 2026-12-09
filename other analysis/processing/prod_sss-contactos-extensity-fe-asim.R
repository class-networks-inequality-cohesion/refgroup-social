# FE asimetrico (Allison 2019): ganancias y perdidas de contactos y de extensity por clase -----
# Misma muestra que prod_sss-contactos-extensity-fe.R (SSS, contactos de las 3 clases y clase
# Oesch validos; personas con >= 2 olas validas; olas 2016, 2018, 2021, 2023; muestras original y
# refresco).
#   Contactos (volumen) = suma de conocidos en las ocupaciones de la clase (puntos medios 0, 1, 3,
#                         6, 9, 13, 16)
#   Extensity           = n de ocupaciones de la clase con >= 1 conocido (alta 0-4, media 0-4,
#                         baja 0-5)
# Descomposicion: para cada medida x, con D_it = x_it - x_i,t-1 (respecto de la ola previa observada;
# 0 en la primera ola valida de la persona):
#   G+_it = suma acumulada de max(D, 0)    (ganancias)
#   G-_it = suma acumulada de max(-D, 0)   (perdidas, en valor absoluto)
#   x_it = x_i1 + G+_it - G-_it; x_i1 lo absorbe el efecto fijo de persona.
#   Simetria (modelo FE comun): b+ = -b-, es decir b+ + b- = 0.
# Modelos (EF de persona y ola; EE agrupados por persona):
#   (1) contactos  (2) extensity  (3) ambos;  (4)-(6) = (1)-(3) + clase social (Oesch, con NEET)
# Output: output/tables/table_contactos_extensity_fe_asim.html

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, fixest, knitr)

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
load(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))
df <- elsoc_long_2016_2023
miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))
cls  <- c("alta", "media", "baja")
it <- list(alta  = c("r01_08", "r01_06", "r01_13", "r01_01"),
           media = c("r01_12", "r01_03", "r01_05", "r01_09"),
           baja  = c("r01_11", "r01_04", "r01_10", "r01_02", "r01_07"))

# Panel ---------------------------------------------------------------------------------------
d <- df[df$ola %in% c(1, 3, 5, 7), ]
mid <- c(0, 1, 3, 6, 9, 13, 16)
for (k in cls) {
  M <- sapply(it[[k]], function(v) lim(d[[v]]))
  d[[paste0("vol_", k)]] <- ifelse(complete.cases(M), rowSums(matrix(mid[M], nrow(M))), NA)
  d[[paste0("ext_", k)]] <- ifelse(complete.cases(M), rowSums(M > 1), NA)
}
d$sss <- lim(d$d01_01)
oe <- oesch_long[, c("id", "ola", "vert3")]
d$ocup <- factor(c("NEET", "Bajo", "Medio", "Alto")[oe$vert3[match(paste(d$idencuesta, d$ola), paste(oe$id, oe$ola))]],
                 levels = c("Bajo", "Medio", "Alto", "NEET"))
d <- d[complete.cases(d[, c("sss", paste0("vol_", cls), "ocup")]), ]
d <- d[d$idencuesta %in% names(which(table(d$idencuesta) >= 2)), ]
d <- d[order(d$idencuesta, d$ola), ]
cat("Muestra comun: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")

# Ganancias y perdidas acumuladas -------------------------------------------------------------
first <- c(TRUE, d$idencuesta[-1] != d$idencuesta[-nrow(d)])
cum   <- function(z) ave(z, d$idencuesta, FUN = cumsum)
for (x in c("vol", "ext")) for (k in cls) {
  a  <- d[[paste0(x, "_", k)]]
  dk <- c(NA, diff(a)); dk[first] <- 0
  d[[paste0("gp_", x, "_", k)]] <- cum(pmax(dk, 0))
  d[[paste0("gm_", x, "_", k)]] <- cum(pmax(-dk, 0))
  d[[paste0("d_", x, "_", k)]]  <- dk
}
chk <- sapply(c("vol", "ext"), function(x) sapply(cls, function(k) {   # x_it = x_i1 + G+ - G-
  x1 <- ave(d[[paste0(x, "_", k)]], d$idencuesta, FUN = function(z) z[1])
  max(abs(x1 + d[[paste0("gp_", x, "_", k)]] - d[[paste0("gm_", x, "_", k)]] - d[[paste0(x, "_", k)]]))
}))
cat("Chequeo de reconstruccion (debe ser 0):", max(chk), "\n")
dd <- d[!first, ]
cat("\n% de transiciones con ganancia / perdida / sin cambio:\n")
print(round(100 * t(sapply(c(paste0("d_vol_", cls), paste0("d_ext_", cls)), function(v)
  c(ganancia = mean(dd[[v]] > 0), perdida = mean(dd[[v]] < 0), sin_cambio = mean(dd[[v]] == 0)))), 1))
cat("\nMedia de G+ y G- en la ultima ola de cada persona:\n")
lst <- d[c(first[-1], TRUE), ]
print(round(sapply(c("vol", "ext"), function(x) sapply(cls, function(k)
  c(gan = mean(lst[[paste0("gp_", x, "_", k)]]), per = mean(lst[[paste0("gm_", x, "_", k)]])))), 2))

# Modelos -------------------------------------------------------------------------------------
gv <- paste(c(paste0("gp_vol_", cls), paste0("gm_vol_", cls)), collapse = " + ")
ge <- paste(c(paste0("gp_ext_", cls), paste0("gm_ext_", cls)), collapse = " + ")
ctl <- "i(ocup, ref = 'Bajo')"
f <- function(rhs) as.formula(paste("sss ~", rhs, "| idencuesta + ola"))
m <- list(
  `(1)` = feols(f(gv), d, cluster = ~idencuesta),
  `(2)` = feols(f(ge), d, cluster = ~idencuesta),
  `(3)` = feols(f(paste(gv, "+", ge)), d, cluster = ~idencuesta),
  `(4)` = feols(f(paste(gv, "+", ctl)), d, cluster = ~idencuesta),
  `(5)` = feols(f(paste(ge, "+", ctl)), d, cluster = ~idencuesta),
  `(6)` = feols(f(paste(gv, "+", ge, "+", ctl)), d, cluster = ~idencuesta))
cat("\n### FE asimetrico: SSS, contactos y extensity por clase ###\n"); print(etable(m, digits = 4, se.below = TRUE))

# Simetria b+ + b- = 0
sim <- function(z, x, k) {
  a <- paste0("gp_", x, "_", k); b <- paste0("gm_", x, "_", k)
  if (!a %in% names(coef(z))) return(c(NA, NA, NA))
  V <- vcov(z); s <- coef(z)[a] + coef(z)[b]; e <- sqrt(V[a, a] + V[b, b] + 2 * V[a, b])
  c(s, e, 2 * pnorm(-abs(s / e)))
}
cat("\nSimetria (b+ + b- = 0): suma, EE, p\n")
for (nm in names(m)) for (x in c("vol", "ext")) for (k in cls) {
  r <- sim(m[[nm]], x, k); if (!is.na(r[1])) cat(sprintf("  %s %s %-5s: %7.4f (%.4f) p = %.3f\n", nm, x, k, r[1], r[2], r[3]))
}
wl <- function(z, pat) if (any(grepl(pat, names(coef(z))))) sprintf("%.3f", wald(z, keep = pat, print = FALSE)$p) else ""
cat("\nWald conjuntos:\n")
for (nm in names(m)) cat(nm, ": gan. contactos", wl(m[[nm]], "^gp_vol"), "| per. contactos", wl(m[[nm]], "^gm_vol"),
                         "| gan. extensity", wl(m[[nm]], "^gp_ext"), "| per. extensity", wl(m[[nm]], "^gm_ext"), "\n")

# Tabla de regresion clasica ------------------------------------------------------------------
star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
vars <- c(as.vector(t(outer(c("gp_vol_", "gm_vol_"), cls, paste0)))[c(1, 4, 2, 5, 3, 6)],
          as.vector(t(outer(c("gp_ext_", "gm_ext_"), cls, paste0)))[c(1, 4, 2, 5, 3, 6)],
          "ocup::Medio", "ocup::Alto", "ocup::NEET")
nom <- function(v) { p <- strsplit(v, "_")[[1]]
  paste(ifelse(p[1] == "gp", "Ganancias", "Pérdidas"), ifelse(p[2] == "vol", "contactos", "extensity"), "clase", p[3]) }
lab <- c(sapply(vars[1:12], nom), "Clase Oesch: medio (ref. bajo)", "Clase Oesch: alto", "Clase Oesch: NEET")
filas <- do.call(rbind, lapply(seq_along(vars), function(i) {
  v <- vars[i]
  b <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
  s <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
  rbind(c(lab[i], b), c("", s))
}))
simf <- do.call(rbind, lapply(c("vol", "ext"), function(x) t(sapply(cls, function(k)
  c(paste("Simetría", ifelse(x == "vol", "contactos", "extensity"), k, "(p)"),
    sapply(m, function(z) { r <- sim(z, x, k); if (is.na(r[1])) "" else sprintf("%.3f", r[3]) }))))))
pie <- rbind(c("Clase social (Oesch)", rep(c("No", "Sí"), each = 3)),
             c("EF persona y ola", rep("Sí", 6)),
             simf,
             c("Observaciones", sapply(m, nobs)),
             c("Personas", sapply(m, function(z) length(unique(d$idencuesta[obs(z)])))),
             c("R2 intra", sapply(m, function(z) sprintf("%.4f", r2(z, "wr2")))))
tab <- as.data.frame(rbind(filas, pie)); names(tab) <- c("", names(m))
writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE, align = c("l", rep("c", 6)),
             caption = "Estatus social subjetivo, ganancias y pérdidas de contactos y de extensity por clase: efectos fijos asimétricos (persona y ola).")),
             paste("<p><small>Coeficientes con EE agrupados por persona entre paréntesis. + p<0,1; * p<0,05; ** p<0,01;",
                   "*** p<0,001. Ganancias (pérdidas) = suma acumulada de los aumentos (disminuciones, en valor absoluto)",
                   "respecto de la ola previa observada; 0 en la primera ola válida (Allison 2019). Un coeficiente negativo",
                   "de pérdidas indica que perder baja el SSS. Simetría: prueba de b+ + b- = 0 (el modelo FE común supone",
                   "simetría). Contactos = n de conocidos en las ocupaciones de la clase (puntos medios 0, 1, 3, 6, 9, 13, 16).",
                   "Extensity = n de ocupaciones de la clase con al menos un conocido. Olas 2016, 2018, 2021, 2023; muestra",
                   "común a los seis modelos (personas con al menos dos olas válidas). Clase social: esquema de Oesch en",
                   "tres niveles más NEET (ref.: bajo).</small></p>")),
           here::here("other analysis/output/tables/table_contactos_extensity_fe_asim.html"))
