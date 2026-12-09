# TWFE: numero de contactos por clase y estatus social subjetivo ----------------------------
# Panel persona-ola con generador de posiciones (2016, 2018, 2021, 2023), todas las
# observaciones posibles: muestra original y refresco (la refresco respondio el generador solo
# en 2018: sin variacion intra-persona, fixest la descarta como singleton).
# Contactos por clase = suma de conocidos en las ocupaciones de la clase (puntos medios de los
# tramos: 0, 1, 3, 6, 9, 13, 16), como en prod_sss-networks-rewb.R:
#   alta  (4): medico, abogado, profesor universitario, gerente de gran empresa
#   media (4): contador, secretaria, vendedor de tienda, parvularia
#   baja  (5): mozo, mecanico, taxista, vendedor ambulante, aseador
# Modelos (efectos fijos de persona y ola; EE agrupados por persona):
#   (1) contactos en unidades originales, sin controles (maxima muestra)
#   (2) log(1 + contactos)
#   (3) alcance: n de ocupaciones de la clase con >= 1 conocido
#   (4) = (1) + controles que cambian en el tiempo: clase Oesch (con NEET), ingreso del hogar
#       equivalente real (log), cambio de comuna respecto de la primera ola
#   (5) = (2) + controles
#   (6) = (1) en la muestra de (4) (sin controles), para separar efecto de muestra y de controles
# Output: output/tables/table_contactos_clase_twfe.html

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

# Ingreso del hogar equivalente real (log), como en prod_sss-ingreso-clase-causal.R
m30_mid  <- c(110000, 251000, 305000, 355000, 400000, 445000, 490000, 535000, 585000, 640000, 700000,
              765000, 845000, 935000, 1040000, 1180000, 1375000, 1670000, 2275000, 3897232)
m30b_mid <- c(125000, 300000, 400000, 575000, 2941412)
inc <- lim(df$m29)
f30  <- is.na(inc) & df$ola %in% c(1, 3) & lim(df$m30) %in% 1:20; inc[f30] <- m30_mid[lim(df$m30)[f30]]
f30b <- is.na(inc) & df$ola == 5 & lim(df$m30b) %in% 1:5;          inc[f30b] <- m30b_mid[lim(df$m30b)[f30b]]
nh  <- ifelse(df$ola == 1, lim(df$nhogar1), lim(df$m54))
cpi <- c(`1` = 74.54, `3` = 78.31, `5` = 82.75, `7` = 100)[as.character(df$ola)]
df$linc <- log(inc / ((nh + 1) / 2) / cpi * 100); df$linc[!is.finite(df$linc)] <- NA

# Panel ---------------------------------------------------------------------------------------
d <- df[df$ola %in% c(1, 3, 5, 7), ]
mid <- c(0, 1, 3, 6, 9, 13, 16)
for (k in cls) {
  M <- sapply(it[[k]], function(v) lim(d[[v]]))
  d[[paste0("vol_", k)]]  <- ifelse(complete.cases(M), rowSums(matrix(mid[M], nrow(M))), NA)
  d[[paste0("lvol_", k)]] <- log1p(d[[paste0("vol_", k)]])
  d[[paste0("alc_", k)]]  <- ifelse(complete.cases(M), rowSums(M > 1), NA)
}
d$sss <- lim(d$d01_01)
oe <- oesch_long[, c("id", "ola", "vert3")]
d$ocup <- factor(c("NEET", "Bajo", "Medio", "Alto")[oe$vert3[match(paste(d$idencuesta, d$ola), paste(oe$id, oe$ola))]],
                 levels = c("Bajo", "Medio", "Alto", "NEET"))
d <- d[order(d$idencuesta, d$ola), ]
com1 <- tapply(d$comuna_cod, d$idencuesta, function(z) z[!is.na(z)][1])
d$cambio_comuna <- as.integer(d$comuna_cod != com1[as.character(d$idencuesta)])

ok <- complete.cases(d[, c("sss", paste0("vol_", cls))])
cat("Personas-ola con generador:", nrow(d), "; con SSS y contactos de las 3 clases:", sum(ok), "\n")
cat("Por ola y muestra (validas):\n"); print(table(ola = d$ola[ok], muestra = d$muestra[ok]))
nob <- table(d$idencuesta[ok]); cat("Olas validas por persona:\n"); print(table(nob))
cat("\nContactos medios por ola (validas):\n")
print(round(sapply(cls, function(k) tapply(d[[paste0("vol_", k)]][ok], d$ola[ok], mean)), 2))
# variacion intra-persona (personas con >= 2 olas)
dw <- d[ok & d$idencuesta %in% names(nob)[nob >= 2], ]
sd_w <- sapply(cls, function(k) { v <- dw[[paste0("vol_", k)]]; sd(v - ave(v, dw$idencuesta)) })
sd_wl <- sapply(cls, function(k) { v <- dw[[paste0("lvol_", k)]]; sd(v - ave(v, dw$idencuesta)) })
cat("\nDE intra-persona de los contactos (unidades / log):\n"); print(round(rbind(unidades = sd_w, log = sd_wl), 2))

# Modelos -------------------------------------------------------------------------------------
v1 <- paste0("vol_", cls, collapse = " + "); v2 <- paste0("lvol_", cls, collapse = " + ")
v3 <- paste0("alc_", cls, collapse = " + ")
ctl <- "i(ocup, ref = 'Bajo') + linc + cambio_comuna"
f <- function(rhs) as.formula(paste("sss ~", rhs, "| idencuesta + ola"))
m <- list(
  `(1) Contactos` = feols(f(v1), d, cluster = ~idencuesta),
  `(2) Log contactos` = feols(f(v2), d, cluster = ~idencuesta),
  `(3) Alcance` = feols(f(v3), d, cluster = ~idencuesta),
  `(4) Contactos + controles` = feols(f(paste(v1, "+", ctl)), d, cluster = ~idencuesta),
  `(5) Log contactos + controles` = feols(f(paste(v2, "+", ctl)), d, cluster = ~idencuesta))
s4 <- obs(m[[4]])
m[["(6) Contactos, muestra de (4)"]] <- feols(f(v1), d[s4, ], cluster = ~idencuesta)
m <- m[c(1, 6, 4, 2, 5, 3)]
cat("\n### TWFE: SSS y contactos por clase ###\n"); print(etable(m, digits = 4, se.below = TRUE))
for (nm in names(m)[c(1, 4)]) {
  cat("\nWald: contactos de las 3 clases = 0 en", nm, "\n")
  print(unlist(wald(m[[nm]], keep = "^l?vol_", print = FALSE)[c("stat", "p")]))
}
cat("\nEfecto de +1 DE intra-persona (modelo 1, unidades; modelo 4, con controles):\n")
print(round(rbind(`(1)` = coef(m[[1]])[paste0("vol_", cls)] * sd_w, `(4)` = coef(m[[3]])[paste0("vol_", cls)] * sd_w), 3))
cat("Diferencias entre clases (modelo 1): alta - baja, alta - media, media - baja:\n")
b <- coef(m[[1]]); V <- vcov(m[[1]])
for (pq in list(c("alta", "baja"), c("alta", "media"), c("media", "baja"))) {
  a <- paste0("vol_", pq[1]); z <- paste0("vol_", pq[2]); dl <- b[a] - b[z]
  se <- sqrt(V[a, a] + V[z, z] - 2 * V[a, z])
  cat(sprintf("  %s - %s = %.4f (EE %.4f, p = %.3f)\n", pq[1], pq[2], dl, se, 2 * pnorm(-abs(dl / se))))
}

# Tabla -------------------------------------------------------------------------------------
st <- function(b, se) { pv <- 2 * pnorm(-abs(b / se))
  paste0(sprintf("%.4f", b), ifelse(pv < .001, "***", ifelse(pv < .01, "**", ifelse(pv < .05, "*", ifelse(pv < .1, "+", "")))),
         sprintf(" (%.4f)", se)) }
vars <- c(paste0("vol_", cls), paste0("lvol_", cls), paste0("alc_", cls), "ocup::Medio", "ocup::Alto", "ocup::NEET", "linc", "cambio_comuna")
lab <- c(paste("Contactos", cls), paste("Log(1 + contactos)", cls), paste("Alcance", cls),
         "Oesch: medio", "Oesch: alto", "Oesch: NEET", "Ingreso del hogar (log)", "Cambio de comuna")
tab <- data.frame(Variable = lab, sapply(m, function(z) sapply(vars, function(v)
  if (v %in% names(coef(z))) st(coef(z)[v], se(z)[v]) else "")), check.names = FALSE)
tab <- tab[apply(tab[, -1], 1, function(r) any(r != "")), ]
pie <- data.frame(Variable = c("Observaciones", "Personas", "R2 intra"), sapply(m, function(z)
  c(nobs(z), length(unique(d$idencuesta[obs(z)])), sprintf("%.4f", r2(z, "wr2")))), check.names = FALSE)
tab <- rbind(tab, pie)
writeLines(c(as.character(kable(tab, format = "html", row.names = FALSE,
             caption = "Contactos por clase (generador de posiciones) y estatus social subjetivo: TWFE (efectos fijos de persona y ola).")),
             paste("<p><small>Coef. (EE agrupados por persona). + p<0,1; * p<0,05; ** p<0,01; *** p<0,001. Contactos = n de",
                   "conocidos en las ocupaciones de la clase (puntos medios 0, 1, 3, 6, 9, 13, 16). Alcance = n de ocupaciones",
                   "de la clase con >= 1 conocido. Olas 2016, 2018, 2021, 2023; muestras original y refresco (personas con una",
                   "sola ola se descartan). Controles: clase Oesch (ref.: bajo), ingreso del hogar equivalente real (log),",
                   "cambio de comuna respecto de la primera ola observada.</small></p>")),
           here::here("other analysis/output/tables/table_contactos_clase_twfe.html"))
