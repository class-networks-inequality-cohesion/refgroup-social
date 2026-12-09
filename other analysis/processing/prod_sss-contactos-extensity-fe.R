# FE: numero de contactos vs extensity por clase y estatus social subjetivo ------------------
# Panel persona-ola con generador de posiciones (2016, 2018, 2021, 2023), muestras original y
# refresco (personas con una sola ola valida se descartan como singletons).
#   Contactos (volumen) = suma de conocidos en las ocupaciones de la clase (puntos medios 0, 1, 3,
#                         6, 9, 13, 16)
#   Extensity           = n de ocupaciones de la clase con >= 1 conocido (alta 0-4, media 0-4,
#                         baja 0-5)
#   alta: medico, abogado, prof. universitario, gerente | media: contador, secretaria, vendedor
#   de tienda, parvularia | baja: mozo, mecanico, taxista, ambulante, aseador
# Modelos (EF de persona y ola; EE agrupados por persona), todos en la misma muestra:
#   (1) contactos  (2) extensity  (3) ambos;  (4)-(6) = (1)-(3) + clase social (Oesch, con NEET)
# Output: output/tables/table_contactos_extensity_fe.html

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
d <- d[order(d$idencuesta, d$ola), ]

# Muestra comun: SSS, contactos de las 3 clases y clase Oesch; personas con >= 2 olas validas
d <- d[complete.cases(d[, c("sss", paste0("vol_", cls), "ocup")]), ]
d <- d[d$idencuesta %in% names(which(table(d$idencuesta) >= 2)), ]
cat("Muestra comun: personas-ola =", nrow(d), "; personas =", length(unique(d$idencuesta)), "\n")

# Descriptivos: medias y correlacion intra-persona contactos-extensity
dm <- function(v) v - ave(v, d$idencuesta)
cat("\nMedias y DE intra-persona:\n")
print(round(sapply(cls, function(k) c(media_vol = mean(d[[paste0("vol_", k)]]), de_w_vol = sd(dm(d[[paste0("vol_", k)]])),
                                       media_ext = mean(d[[paste0("ext_", k)]]), de_w_ext = sd(dm(d[[paste0("ext_", k)]])),
                                       r_w = cor(dm(d[[paste0("vol_", k)]]), dm(d[[paste0("ext_", k)]])))), 2))

# Modelos -------------------------------------------------------------------------------------
vv <- paste0("vol_", cls, collapse = " + "); ve <- paste0("ext_", cls, collapse = " + ")
ctl <- "i(ocup, ref = 'Bajo')"
f <- function(rhs) as.formula(paste("sss ~", rhs, "| idencuesta + ola"))
m <- list(
  `(1)` = feols(f(vv), d, cluster = ~idencuesta),
  `(2)` = feols(f(ve), d, cluster = ~idencuesta),
  `(3)` = feols(f(paste(vv, "+", ve)), d, cluster = ~idencuesta),
  `(4)` = feols(f(paste(vv, "+", ctl)), d, cluster = ~idencuesta),
  `(5)` = feols(f(paste(ve, "+", ctl)), d, cluster = ~idencuesta),
  `(6)` = feols(f(paste(vv, "+", ve, "+", ctl)), d, cluster = ~idencuesta))
cat("\n### FE: SSS, contactos y extensity por clase ###\n"); print(etable(m, digits = 4, se.below = TRUE))
wl <- function(z, pat) { w <- wald(z, keep = pat, print = FALSE); c(F = w$stat, p = w$p) }
cat("\nWald conjuntos (contactos 3 clases = 0 | extensity 3 clases = 0):\n")
for (nm in names(m)) cat(nm, ":", if (any(grepl("^vol_", names(coef(m[[nm]]))))) sprintf("vol p=%.3f", wl(m[[nm]], "^vol_")["p"]) else "",
                         if (any(grepl("^ext_", names(coef(m[[nm]]))))) sprintf(" ext p=%.3f", wl(m[[nm]], "^ext_")["p"]) else "", "\n")

# Tabla de regresion clasica (coef. con estrellas, EE debajo) ---------------------------------
star <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
vars <- c(paste0("vol_", cls), paste0("ext_", cls), "ocup::Medio", "ocup::Alto", "ocup::NEET")
lab  <- c(paste("Contactos clase", cls), paste("Extensity clase", cls),
          "Clase Oesch: medio (ref. bajo)", "Clase Oesch: alto", "Clase Oesch: NEET")
filas <- do.call(rbind, lapply(seq_along(vars), function(i) {
  v <- vars[i]
  b <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("%.4f%s", coef(z)[v], star(pvalue(z)[v])) else "")
  s <- sapply(m, function(z) if (v %in% names(coef(z))) sprintf("(%.4f)", se(z)[v]) else "")
  rbind(c(lab[i], b), c("", s))
}))
pie <- rbind(c("Clase social (Oesch)", rep(c("No", "Sí"), each = 3)),
             c("EF persona y ola", rep("Sí", 6)),
             c("Wald contactos = 0 (p)", sapply(m, function(z) if (any(grepl("^vol_", names(coef(z))))) sprintf("%.3f", wl(z, "^vol_")["p"]) else "")),
             c("Wald extensity = 0 (p)", sapply(m, function(z) if (any(grepl("^ext_", names(coef(z))))) sprintf("%.3f", wl(z, "^ext_")["p"]) else "")),
             c("Observaciones", sapply(m, nobs)),
             c("Personas", sapply(m, function(z) length(unique(d$idencuesta[obs(z)])))),
             c("R2 intra", sapply(m, function(z) sprintf("%.4f", r2(z, "wr2")))))
tab <- as.data.frame(rbind(filas, pie)); names(tab) <- c("", names(m))
writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE, align = c("l", rep("c", 6)),
             caption = "Estatus social subjetivo, número de contactos y extensity por clase: efectos fijos de persona y ola.")),
             paste("<p><small>Coeficientes con EE agrupados por persona entre paréntesis. + p<0,1; * p<0,05; ** p<0,01;",
                   "*** p<0,001. Contactos = n de conocidos en las ocupaciones de la clase (puntos medios 0, 1, 3, 6, 9, 13, 16).",
                   "Extensity = n de ocupaciones de la clase con al menos un conocido (alta 0-4, media 0-4, baja 0-5).",
                   "Olas 2016, 2018, 2021, 2023; muestra común a los seis modelos (personas con al menos dos olas válidas).",
                   "Clase social: esquema de Oesch en tres niveles más NEET (ref.: bajo).</small></p>")),
           here::here("other analysis/output/tables/table_contactos_extensity_fe.html"))
