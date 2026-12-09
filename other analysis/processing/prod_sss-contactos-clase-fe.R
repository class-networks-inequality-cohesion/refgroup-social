# Conocer (nuevas) personas de distintas clases y estatus social subjetivo: toda la muestra ----
# Tratamiento como cantidad: alcance de clase k = n de ocupaciones de la clase k en que la persona
# conoce a >= 1 persona (generador de posiciones; ISEI-08, Tabla A3):
#   alta  (4): medico r01_08, abogado r01_06, profesor universitario r01_13, gerente r01_01
#   media (4): contador r01_12, secretaria r01_03, vendedor de tienda r01_05, parvularia r01_09
#   baja  (5): mozo r01_11, mecanico r01_04, taxista r01_10, ambulante r01_02, aseador r01_07
# Olas con generador: 2016, 2018, 2021, 2023. Muestra original. Resultado: SSS propio (d01_01).
#
# Estrategia 1. Efectos fijos de persona y de ola, tres clases en la misma ecuacion:
#   (FE1) simetrico: SSS_it = a_i + d_t + sum_k b_k * alcance_k,it + e_it
#   (FE2) asimetrico (Allison 2019): alcance = alcance inicial + G+ - G-, con G+ (G-) = suma
#         acumulada de aumentos (disminuciones) del alcance entre olas observadas; b+ = efecto de
#         ganar una ocupacion de la clase k; b- = efecto de perder una.
#   (FE3) + controles que cambian en el tiempo: clase Oesch (con NEET), ingreso del hogar
#         equivalente real (log), cambio de comuna respecto de la primera ola.
#   (FE4) margen extensivo: + 1[alcance_k > 0] (tener algun contacto en la clase).
#   (FE5) exogeneidad estricta: + ganancias y perdidas en la ola siguiente (no deberian predecir
#         el SSS actual).
#   (FE6) cada clase por separado (sin las otras dos): cuanto importa el co-movimiento.
#   (FE7) anclaje: SSS de la familia de origen (d01_02) como resultado.
#   EE agrupados por persona.
# Estrategia 2. Entropy balancing con tratamiento continuo (Tubbicke 2022; WeightIt "ebal"),
#   transiciones consecutivas apiladas (2016-2018, 2018-2021, 2021-2023), una clase a la vez:
#   tratamiento = n de ocupaciones de la clase k que pasan de 0 a >= 1 entre t-1 y t (0..J_k).
#   Elegibles: >= 1 ocupacion de la clase k por ganar en t-1 (alcance < J_k).
#   Pesos que dejan el tratamiento sin correlacion con: sexo, edad y edad^2, pueblo indigena,
#   migrante, educacion de los padres y propia, clase Oesch en t-1 y en t, SSS en t-1, alcance de
#   las tres clases en t-1 (y su cuadrado para la clase k), salidas de la clase k, ingresos y
#   salidas de las otras dos clases (efecto de composicion, no de tamano de red), cambio de
#   comuna y transicion. Resultado: SSS en t (LDV) o cambio del SSS (DiD, sin SSS en t-1);
#   + SSS promedio de olas anuales previas a t-1 (2018-2023); + ingreso. Regresion ponderada
#   con las mismas covariables; EE agrupados por persona. Comparacion: MCO sin ponderar.
# Output: output/tables/table_contactos_clase_fe.html, table_contactos_clase_ebcont.html,
#         output/images/figure_contactos_clase.png

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, fixest, sandwich, lmtest, WeightIt, ggplot2, knitr)

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
load(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))
df <- elsoc_long_2016_2023
miss <- c(-999, -888, -777, -666)
lim  <- function(x) ifelse(x %in% miss, NA, as.numeric(x))
yr   <- c(`1` = 2016, `3` = 2018, `5` = 2021, `7` = 2023)
cls  <- c("alta", "media", "baja")
it <- list(alta  = c("r01_08", "r01_06", "r01_13", "r01_01"),
           media = c("r01_12", "r01_03", "r01_05", "r01_09"),
           baja  = c("r01_11", "r01_04", "r01_10", "r01_02", "r01_07"))
Jk <- sapply(it, length)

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
kf <- paste(df$idencuesta, df$ola)

# 1. Panel persona-ola con generador ------------------------------------------------------------
d <- df[df$ola %in% c(1, 3, 5, 7) & df$muestra == 1, ]
Kl <- lapply(it, function(v) sapply(v, function(z) lim(d[[z]]) > 1))     # conoce >= 1, por item
for (k in cls) d[[paste0("alc_", k)]] <- ifelse(complete.cases(Kl[[k]]), rowSums(Kl[[k]]), NA)
d$sss     <- lim(d$d01_01)
d$sss_fam <- lim(d$d01_02)
d$educ    <- lim(d$m01)
d$edad    <- (lim(d$m0_edad) - 45) / 10
d$mujer   <- as.integer(lim(d$m0_sexo) == 2)
oe <- oesch_long[, c("id", "ola", "vert3")]
d$ocup <- factor(c("NEET", "Bajo", "Medio", "Alto")[oe$vert3[match(paste(d$idencuesta, d$ola), paste(oe$id, oe$ola))]],
                 levels = c("Bajo", "Medio", "Alto", "NEET"))
ok <- complete.cases(d[, c(paste0("alc_", cls), "sss")])
for (k in cls) Kl[[k]] <- Kl[[k]][ok, , drop = FALSE]
d <- d[ok, ]
o <- order(d$idencuesta, d$ola); d <- d[o, ]; for (k in cls) Kl[[k]] <- Kl[[k]][o, , drop = FALSE]
first <- c(TRUE, d$idencuesta[-1] != d$idencuesta[-nrow(d)])
last  <- c(d$idencuesta[-1] != d$idencuesta[-nrow(d)], TRUE)
com1 <- tapply(d$comuna_cod, d$idencuesta, function(z) z[1])
d$cambio_comuna <- as.integer(d$comuna_cod != com1[as.character(d$idencuesta)])
for (k in cls) {
  a  <- d[[paste0("alc_", k)]]
  dk <- c(NA, diff(a)); dk[first] <- 0                                  # cambio respecto de la ola previa observada
  g  <- function(z) ave(z, d$idencuesta, FUN = cumsum)
  d[[paste0("gp_", k)]] <- g(pmax(dk, 0)); d[[paste0("gm_", k)]] <- g(pmax(-dk, 0))
  d[[paste0("any_", k)]] <- as.integer(a > 0)
  nx <- c(dk[-1], NA); nx[last] <- NA                                  # cambio hacia la ola siguiente
  d[[paste0("lp_", k)]] <- pmax(nx, 0); d[[paste0("lm_", k)]] <- pmax(-nx, 0)
  d[[paste0("dk_", k)]] <- dk
}
n_obs <- table(d$idencuesta)
cat("Panel: observaciones =", nrow(d), "; personas =", length(n_obs), "; con >= 2 olas =", sum(n_obs >= 2), "\n")
cat("Olas por persona:\n"); print(table(n_obs))
cat("\nAlcance medio por ola:\n"); print(round(sapply(cls, function(k) tapply(d[[paste0("alc_", k)]], d$ola, mean)), 2))
cat("\nCorrelacion de los cambios de alcance entre clases (olas consecutivas observadas):\n")
dd <- d[!first, paste0("dk_", cls)]; print(round(cor(dd), 2))
cat("% de cambios distintos de 0:", round(100 * colMeans(dd != 0), 1), "\n")

# 2. Estrategia 1: efectos fijos ----------------------------------------------------------------
gpm  <- paste(c(paste0("gp_", cls), paste0("gm_", cls)), collapse = " + ")
ctl  <- "i(ocup, ref = 'Bajo') + linc + cambio_comuna"
fe <- list(
  FE1 = feols(as.formula(paste("sss ~", paste0("alc_", cls, collapse = " + "), "| idencuesta + ola")), d, cluster = ~idencuesta),
  FE2 = feols(as.formula(paste("sss ~", gpm, "| idencuesta + ola")), d, cluster = ~idencuesta),
  FE3 = feols(as.formula(paste("sss ~", gpm, "+", ctl, "| idencuesta + ola")), d, cluster = ~idencuesta),
  FE4 = feols(as.formula(paste("sss ~", paste0("alc_", cls, collapse = " + "), "+", paste0("any_", cls, collapse = " + "),
                               "+", ctl, "| idencuesta + ola")), d, cluster = ~idencuesta),
  FE5 = feols(as.formula(paste("sss ~", gpm, "+", paste(c(paste0("lp_", cls), paste0("lm_", cls)), collapse = " + "),
                               "+", ctl, "| idencuesta + ola")), d, cluster = ~idencuesta),
  FE7 = feols(as.formula(paste("sss_fam ~", gpm, "+", ctl, "| idencuesta + ola")), d, cluster = ~idencuesta))
fe_sep <- lapply(cls, function(k) feols(as.formula(paste("sss ~", paste0("gp_", k), "+", paste0("gm_", k), "+", ctl,
                                                         "| idencuesta + ola")), d, cluster = ~idencuesta))
names(fe_sep) <- cls
cat("\n### Efectos fijos ###\n"); print(etable(fe, fe_sep, digits = 3, se.below = TRUE))
for (k in cls) {                                                       # simetria: b+ = -b- ?
  w <- wald(fe$FE3, keep = paste0("^g[pm]_", k, "$"), print = FALSE)
  b <- coef(fe$FE3); V <- vcov(fe$FE3)
  dlt <- b[paste0("gp_", k)] + b[paste0("gm_", k)]
  se  <- sqrt(V[paste0("gp_", k), paste0("gp_", k)] + V[paste0("gm_", k), paste0("gm_", k)] + 2 * V[paste0("gp_", k), paste0("gm_", k)])
  cat(sprintf("Simetria %s (FE3): b+ + b- = %.3f (EE %.3f, p = %.3f)\n", k, dlt, se, 2 * pnorm(-abs(dlt / se))))
}
cat("Exogeneidad estricta (FE5), Wald conjunto de ganancias/perdidas en la ola siguiente:\n")
print(wald(fe$FE5, keep = "^l[pm]_", print = FALSE))

# 3. Estrategia 2: entropy balancing con tratamiento continuo -------------------------------------
pr <- which(!first); ip <- pr - 1                                         # transiciones: fila previa de la misma persona
cons <- d$ola[pr] - d$ola[ip] == 2                                        # solo olas consecutivas con generador
pr <- pr[cons]; ip <- ip[cons]
x <- data.frame(idencuesta = d$idencuesta[pr], ola_prev = d$ola[ip], ola = d$ola[pr])
x$transicion <- factor(paste0(yr[as.character(x$ola_prev)], "-", yr[as.character(x$ola)]),
                       levels = c("2016-2018", "2018-2021", "2021-2023"))
for (k in cls) {
  Kp <- Kl[[k]][ip, , drop = FALSE]; Kt <- Kl[[k]][pr, , drop = FALSE]
  x[[paste0("ing_", k)]] <- rowSums(!Kp & Kt); x[[paste0("sal_", k)]] <- rowSums(Kp & !Kt)
  x[[paste0("alc0_", k)]] <- rowSums(Kp)
}
x$sss_prev <- d$sss[ip]; x$sss_t <- d$sss[pr]; x$d_sss <- x$sss_t - x$sss_prev
x$edad <- d$edad[ip]; x$mujer <- d$mujer[ip]
x$educ_c <- cut(d$educ[ip], c(0, 3, 5, 7, 10), labels = c("Basica o menos", "Media", "Tecnica", "Universitaria"))
x$ocup_prev <- d$ocup[ip]; x$ocup_t <- d$ocup[pr]
x$cambio_comuna <- as.integer(d$comuna_cod[pr] != d$comuna_cod[ip])
x$linc_prev <- d$linc[ip]; x$d_linc <- d$linc[pr] - d$linc[ip]
pers <- function(v, f = function(z) z[!is.na(z)][1]) tapply(lim(df[[v]]), df$idencuesta, f)[as.character(x$idencuesta)]
x$indigena <- as.integer(pers("m53", function(z) any(z %in% 1:9)) == 1)
x$migrante <- as.integer(pers("m45", function(z) any(z != 1, na.rm = TRUE)) == 1)
ep <- pers("m27"); em <- pers("m28")
edp <- rowMeans(cbind(ep, em), na.rm = TRUE); edp[is.nan(edp)] <- NA
x$educ_padres <- factor(ifelse(is.na(edp), "Sin dato", ifelse(edp <= 3, "Basica o menos", ifelse(edp <= 5, "Media", "Superior"))),
                        levels = c("Basica o menos", "Media", "Superior", "Sin dato"))
ssw <- tapply(lim(df$d01_01), list(df$idencuesta, df$ola), mean)
x$sss_hist <- sapply(seq_len(nrow(x)), function(i) if (x$ola_prev[i] == 1) NA_real_ else
  mean(ssw[as.character(x$idencuesta[i]), seq_len(x$ola_prev[i] - 1)], na.rm = TRUE))
x$sss_hist[is.nan(x$sss_hist)] <- NA
base <- c("mujer", "edad", "I(edad^2)", "indigena", "migrante", "educ_padres", "educ_c", "ocup_prev", "ocup_t",
          "cambio_comuna", "transicion", "alc0_alta", "alc0_media", "alc0_baja")
x <- x[complete.cases(x[, c("mujer", "edad", "indigena", "migrante", "educ_c", "ocup_prev", "ocup_t", "cambio_comuna",
                            "sss_prev", "sss_t")]), ]
cat("\nTransiciones consecutivas para EB continuo:", nrow(x), "; personas:", length(unique(x$idencuesta)), "\n")
cat("Distribucion del tratamiento (n de ocupaciones nuevas, % de transiciones):\n")
print(round(100 * sapply(cls, function(k) prop.table(table(factor(x[[paste0("ing_", k)]], 0:5)))), 1))

wcor <- function(a, b, w) { w <- w / sum(w); ma <- sum(w * a); mb <- sum(w * b)
  sum(w * (a - ma) * (b - mb)) / sqrt(sum(w * (a - ma)^2) * sum(w * (b - mb)^2)) }
ebc <- function(s, k, X, y, lab) {
  tr <- paste0("ing_", k)
  s <- s[complete.cases(s[, c(y, tr, gsub("I\\((.*)\\^2\\)", "\\1", X))]), ]
  X <- X[sapply(gsub("I\\((.*)\\^2\\)", "\\1", X), function(v) length(unique(s[[v]])) > 1)]
  out <- data.frame(clase = k, esp = lab, n = nrow(s), est_ols = NA, ee_ols = NA, est = NA, ee = NA,
                    cor_max_antes = NA, cor_max = NA, n_ef = NA)
  fo <- as.formula(paste(y, "~", tr, "+", paste(X, collapse = " + ")))
  m0 <- lm(fo, s); r0 <- coeftest(m0, vcov = vcovCL(m0, cluster = s$idencuesta))[tr, 1:2]
  out$est_ols <- r0[[1]]; out$ee_ols <- r0[[2]]
  W <- tryCatch(suppressWarnings(weightit(as.formula(paste(tr, "~", paste(X, collapse = " + "))), data = s,
                                          method = "ebal")), error = function(e) NULL)
  B <- as.data.frame(model.matrix(as.formula(paste("~", paste(X, collapse = " + "))), s)[, -1, drop = FALSE])
  out$cor_max_antes <- max(abs(sapply(B, function(v) cor(v, s[[tr]]))))
  if (is.null(W) || !all(is.finite(W$weights)) || sum(W$weights) <= 0) return(out)   # EB no converge
  s$w <- W$weights / mean(W$weights)
  out$cor_max <- max(abs(sapply(B, wcor, b = s[[tr]], w = s$w)))
  out$n_ef <- sum(s$w)^2 / sum(s$w^2)
  m <- lm(fo, s, weights = w); r <- coeftest(m, vcov = vcovCL(m, cluster = s$idencuesta))[tr, 1:2]
  if (out$cor_max <= 0.1) { out$est <- r[[1]]; out$ee <- r[[2]] }
  out
}
res <- list()
for (k in cls) {
  otras <- setdiff(cls, k)
  x[[paste0("alc0sq_", k)]] <- x[[paste0("alc0_", k)]]^2
  Xk <- c(base, paste0("alc0sq_", k), paste0("sal_", k), paste0("ing_", otras), paste0("sal_", otras))
  Xl <- c(Xk, "sss_prev")
  # Elegibles: >= 1 ocupacion de la clase k por ganar (quien ya las conoce todas tiene tratamiento
  # = 0 por construccion y hace infactible el balance del alcance previo).
  xk <- x[x[[paste0("alc0_", k)]] < Jk[k], ]
  xh <- xk[!is.na(xk$sss_hist), ]
  res[[length(res) + 1]] <- ebc(xk, k, Xl, "sss_t", "(a) LDV")
  res[[length(res) + 1]] <- ebc(xk, k, Xk, "d_sss", "(b) DiD")
  res[[length(res) + 1]] <- ebc(xh, k, c(Xl, "sss_hist"), "sss_t", "(c) LDV + historia del SSS (2018-2023)")
  res[[length(res) + 1]] <- ebc(xh, k, c(Xk, "sss_hist"), "d_sss", "(d) DiD + historia del SSS (2018-2023)")
  res[[length(res) + 1]] <- ebc(xk, k, c(Xl, "linc_prev", "d_linc"), "sss_t", "(e) LDV + ingreso")
}
res <- do.call(rbind, res)
cat("\n### Entropy balancing continuo: efecto de una ocupacion nueva de la clase k ###\n")
pr_ <- res; num <- sapply(pr_, is.numeric); pr_[num] <- lapply(pr_[num], round, 3); print(pr_, row.names = FALSE)

# 4. Tablas y figura ------------------------------------------------------------------------------------
st <- function(b, se) ifelse(is.na(b), "sin balance", {
  pv <- 2 * pnorm(-abs(b / se))
  paste0(sprintf("%.3f", b), ifelse(pv < .001, "***", ifelse(pv < .01, "**", ifelse(pv < .05, "*", ifelse(pv < .1, "+", "")))),
         sprintf(" (%.3f)", se)) })
ct <- function(m, v) { if (!v %in% names(coef(m))) return(""); st(coef(m)[v], se(m)[v]) }
filas <- c(paste0("alc_", cls), paste0("any_", cls), paste0("gp_", cls), paste0("gm_", cls), paste0("lp_", cls), paste0("lm_", cls))
etiq <- c(setNames(paste("Alcance", cls), paste0("alc_", cls)), setNames(paste("Algun contacto", cls), paste0("any_", cls)),
          setNames(paste("Ganancias", cls), paste0("gp_", cls)), setNames(paste("Perdidas", cls), paste0("gm_", cls)),
          setNames(paste("Ganancias ola siguiente", cls), paste0("lp_", cls)), setNames(paste("Perdidas ola siguiente", cls), paste0("lm_", cls)))
mods <- c(fe, setNames(fe_sep, paste0("FE6 ", cls)))
tf <- data.frame(Variable = etiq[filas], sapply(mods, function(m) sapply(filas, function(v) ct(m, v))), check.names = FALSE)
tf <- tf[apply(tf[, -1], 1, function(r) any(r != "")), ]
tf <- rbind(tf, data.frame(Variable = "Observaciones / personas", t(sapply(mods, function(m)
  paste(nobs(m), "/", length(unique(d$idencuesta[obs(m)]))))), check.names = FALSE))
names(tf) <- c("Variable", "(FE1) Simetrico", "(FE2) Asimetrico", "(FE3) + controles", "(FE4) Margen extensivo",
               "(FE5) Ola siguiente", "(FE7) Anclaje: SSS familia", "(FE6) Solo alta", "(FE6) Solo media", "(FE6) Solo baja")
writeLines(c(as.character(kable(tf, format = "html", row.names = FALSE,
             caption = "Contactos por clase (alcance en el generador de posiciones) y SSS: efectos fijos de persona y ola.")),
             paste("<p><small>Coef. (EE agrupados por persona). + p<0,1; * p<0,05; ** p<0,01; *** p<0,001. Alcance = n de",
                   "ocupaciones de la clase en que conoce a >= 1 persona. Ganancias (perdidas) = suma acumulada de aumentos",
                   "(disminuciones) del alcance entre olas (Allison 2019). Controles (FE3-FE7): clase Oesch con NEET, ingreso del",
                   "hogar equivalente real (log), cambio de comuna. FE7: resultado = SSS de la familia de origen (d01_02).",
                   "Olas 2016, 2018, 2021, 2023; ELSOC, muestra original.</small></p>")),
           here::here("other analysis/output/tables/table_contactos_clase_fe.html"))
te <- data.frame(Clase = res$clase, Especificacion = res$esp, N = res$n,
                 `MCO sin ponderar` = st(res$est_ols, res$ee_ols), `EB continuo (doblemente robusto)` = st(res$est, res$ee),
                 `Corr. max. antes / despues` = sprintf("%.2f / %.3f", res$cor_max_antes, res$cor_max),
                 `N efectivo` = sprintf("%.0f", res$n_ef), check.names = FALSE)
writeLines(c(as.character(kable(te, format = "html", row.names = FALSE,
             caption = "Efecto de conocer una ocupacion nueva de la clase k sobre el SSS: entropy balancing con tratamiento continuo.")),
             paste("<p><small>Coef. (EE agrupados por persona). Tratamiento: n de ocupaciones de la clase k que pasan de 0 a",
                   ">= 1 conocido entre olas consecutivas con generador. Pesos (WeightIt, ebal, tratamiento continuo) que anulan",
                   "la correlacion del tratamiento con: sexo, edad y edad^2, pueblo indigena, migrante, educacion de los padres y",
                   "propia, clase Oesch en t-1 y t, cambio de comuna, transicion, alcance de las tres clases en t-1 (y su cuadrado",
                   "para la clase k), salidas de la clase k e ingresos y salidas de las otras dos clases; LDV agrega el SSS en t-1.",
                   "'Sin balance': correlacion maxima > 0,1 tras ponderar. ELSOC, muestra original.</small></p>")),
           here::here("other analysis/output/tables/table_contactos_clase_ebcont.html"))

fig <- rbind(
  do.call(rbind, lapply(cls, function(k) data.frame(clase = k, metodo = c("FE: ganancias (FE3)", "FE: perdidas (FE3)", "FE: ganancias, clase sola (FE6)"),
    est = c(coef(fe$FE3)[paste0("gp_", k)], coef(fe$FE3)[paste0("gm_", k)], coef(fe_sep[[k]])[paste0("gp_", k)]),
    ee = c(se(fe$FE3)[paste0("gp_", k)], se(fe$FE3)[paste0("gm_", k)], se(fe_sep[[k]])[paste0("gp_", k)])))),
  data.frame(clase = res$clase, metodo = paste("EB continuo:", res$esp), est = res$est, ee = res$ee))
fig <- fig[!is.na(fig$est), ]
fig$clase  <- factor(paste("Clase", fig$clase), levels = paste("Clase", cls))
fig$metodo <- factor(fig$metodo, levels = rev(unique(fig$metodo)))
g <- ggplot(fig, aes(x = est, y = metodo)) +
  geom_vline(xintercept = 0, color = "#8a8985", linewidth = 0.4) +
  geom_linerange(aes(xmin = est - 1.96 * ee, xmax = est + 1.96 * ee), color = "#2a78d6", linewidth = 0.9) +
  geom_point(size = 2.6, color = "#2a78d6") +
  geom_text(aes(x = est + 1.96 * ee, label = sprintf("%.3f", est)), hjust = -0.2, size = 2.8, color = "#52514e") +
  facet_wrap(~ clase, ncol = 3) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.25))) +
  labs(x = "Efecto sobre el SSS de una ocupación más de la clase (puntos 0–10), IC 95%", y = NULL,
       title = "Conocer gente de distintas clases y SSS: toda la muestra",
       subtitle = paste0("Efectos fijos de persona y ola (tres clases juntas, ganancias y pérdidas por separado) y entropy balancing\n",
                         "con tratamiento continuo (transiciones apiladas). EE agrupados por persona. ELSOC, muestra original.")) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#e6e5e1", linewidth = 0.3), strip.text = element_text(face = "bold", hjust = 0),
        axis.text.y = element_text(color = "#0b0b0b"), plot.title = element_text(face = "bold"), plot.title.position = "plot",
        plot.background = element_rect(fill = "#fcfcfb", color = NA))
ggsave(here::here("other analysis/output/images/figure_contactos_clase.png"), g, width = 13, height = 6, dpi = 300, bg = "#fcfcfb")
