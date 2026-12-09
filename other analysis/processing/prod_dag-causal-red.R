# DAG del experimento causal de trayectorias de red (prod_sss-networks-causal.R) -------
# Tipos de flecha:
#   efecto       : efecto de interes (red de destino -> SSS en el destino)
#   bloqueada    : ruta de confusion cerrada al condicionar en el conjunto de ajuste
#   amenaza      : ruta de confusion que el ajuste no cierra del todo
#   sin_confusion: no confunde D -> Y1 (SSS de la familia de origen: no tiene flecha hacia D)
# Nota: si la red cambia ANTES que la clase (D -> M -> Y1), M es mediador y no se ajusta;
#       si la clase cambia antes (M -> D), M es confusor variable en el tiempo (amenaza).
# Output: output/images/figure_dag_causal_red.png

if (!require("pacman")) install.packages("pacman")
pacman::p_load(here, ggplot2)

nodos <- data.frame(
  id  = c("A", "Yf", "X0", "N0", "Y0", "W", "U", "M", "D", "Y1"),
  x   = c(0, 0, 2.7, 2.7, 2.7, 5.4, 5.4, 5.4, 5.4, 8.1),
  y   = c(3.6, 0.6, 4.6, 2.6, 0.6, -0.6, 6.4, 4.6, 2.6, 2.6),
  lab = c("Adscritas\nsexo, edad, pueblo indígena,\neducación de los padres",
          "SSS de la familia\nde origen (no incluida)",
          "Covariables en el origen\neducación, clase Oesch + NEET,\nposición política, volumen de red",
          "Red de origen\nbaja / media / alta\n(estratos)",
          "SSS en el origen\n(dependiente rezagada)",
          "Ola de origen\n(largo de la ventana hasta 2023)",
          "Rasgos estables no observados\n(sociabilidad, ambición, personalidad)",
          "Cambios entre t0 y t1\n(clase, empleo, ingresos)",
          "Red de destino\n= trayectoria: estable / ascendente /\ndescendente / heterogénea",
          "SSS propio\nen 2023"),
  tipo = c("ajuste", "fuera", "ajuste", "ajuste", "ajuste", "ajuste", "no_obs", "no_obs", "tratamiento", "resultado"))
# semi-ancho / semi-alto aproximado de cada caja (unidades de datos) para recortar flechas
nl <- lengths(strsplit(nodos$lab, "\n"))
mc <- sapply(strsplit(nodos$lab, "\n"), function(z) max(nchar(z)))
nodos$hw <- 0.021 * mc + 0.17
nodos$hh <- 0.10 * nl + 0.12

e <- function(from, to, tipo, curv = 0) data.frame(from, to, tipo, curv)
aristas <- rbind(
  e("A", "X0", "bloqueada"), e("A", "N0", "bloqueada"), e("A", "Yf", "sin_confusion"),
  e("A", "D", "bloqueada", 0.12), e("A", "Y1", "bloqueada", -0.32),
  e("X0", "N0", "bloqueada"), e("X0", "D", "bloqueada"), e("X0", "M", "bloqueada"), e("X0", "Y1", "bloqueada", -0.15),
  e("N0", "D", "bloqueada"), e("N0", "Y0", "bloqueada"), e("N0", "Y1", "bloqueada", 0.18),
  e("Y0", "D", "bloqueada"), e("Y0", "Y1", "bloqueada", 0.15),
  e("W", "D", "bloqueada"), e("W", "Y1", "bloqueada"),
  e("Yf", "Y0", "sin_confusion"), e("Yf", "Y1", "sin_confusion", 0.42),
  e("U", "X0", "amenaza"), e("U", "N0", "amenaza", 0.15), e("U", "D", "amenaza", -0.35), e("U", "Y1", "amenaza", -0.15),
  e("M", "D", "amenaza"), e("M", "Y1", "amenaza"),
  e("D", "Y1", "efecto"))

# recortar cada flecha en el borde de la caja de origen y de destino
P <- as.matrix(nodos[, c("x", "y", "hw", "hh")]); rownames(P) <- nodos$id
recorte <- function(p, u) { tx <- if (u[1] != 0) p["hw"] / abs(u[1]) else Inf
  ty <- if (u[2] != 0) p["hh"] / abs(u[2]) else Inf; min(tx, ty) + 0.06 }
seg <- do.call(rbind, lapply(seq_len(nrow(aristas)), function(i) {
  a <- P[aristas$from[i], ]; b <- P[aristas$to[i], ]
  v <- b[1:2] - a[1:2]; u <- v / sqrt(sum(v^2))
  p1 <- a[1:2] + u * recorte(a, u); p2 <- b[1:2] - u * recorte(b, u)
  data.frame(aristas[i, ], x = p1[1], y = p1[2], xend = p2[1], yend = p2[2]) }))

col_e <- c(efecto = "#2a78d6", bloqueada = "#a9a8a2", amenaza = "#eb6834", sin_confusion = "#c9c8c2")
lt_e  <- c(efecto = "solid", bloqueada = "solid", amenaza = "dashed", sin_confusion = "dotted")
lw_e  <- c(efecto = 1.6, bloqueada = 0.5, amenaza = 0.8, sin_confusion = 0.6)
lab_e <- c(efecto = "Efecto de interés (ATT por origen)", bloqueada = "Confusión cerrada por el ajuste",
           amenaza = "Confusión no cerrada (amenaza)", sin_confusion = "No confunde red → SSS")
fill_n  <- c(ajuste = "#eef3fb", fuera = "#f4f3ef", no_obs = "#fdf0ea", tratamiento = "#dbe8fa", resultado = "#dbe8fa")
borde_n <- c(ajuste = "#86b6ef", fuera = "#c3c2b7", no_obs = "#eb6834", tratamiento = "#2a78d6", resultado = "#2a78d6")

g <- ggplot()
for (i in seq_len(nrow(seg))) {
  g <- g + geom_curve(data = seg[i, ], aes(x = x, y = y, xend = xend, yend = yend,
                                           color = tipo, linetype = tipo, linewidth = tipo),
                      curvature = seg$curv[i], arrow = arrow(length = unit(2.2, "mm"), type = "closed"))
}
g <- g +
  geom_label(data = nodos, aes(x = x, y = y, label = lab), size = 3, lineheight = 0.95,
             label.padding = unit(0.45, "lines"), fill = fill_n[nodos$tipo], color = "#0b0b0b",
             label.r = unit(0.2, "lines"), linewidth = 0.6, border.colour = borde_n[nodos$tipo]) +
  annotate("text", x = c(0, 2.7, 5.4, 8.1), y = 7.5,
           label = c("Antes del panel", "Ola de origen (t0)", "Entre t0 y t1", "Destino: 2023 (t1)"),
           fontface = "bold", size = 3.5, color = "#52514e") +
  scale_color_manual(values = col_e, labels = lab_e, name = NULL, breaks = names(col_e)) +
  scale_linetype_manual(values = lt_e, labels = lab_e, name = NULL, breaks = names(col_e)) +
  scale_linewidth_manual(values = lw_e, labels = lab_e, name = NULL, breaks = names(col_e)) +
  coord_cartesian(xlim = c(-1.3, 9.4), ylim = c(-1.2, 7.6)) +
  labs(title = "DAG: trayectoria de red y estatus social subjetivo",
       subtitle = paste0("Ajuste: adscritas, covariables en el origen, red de origen (estratos), SSS en el origen y ola de origen. Destino = 2023 para todos.\n",
                         "Cajas naranjas = no observadas o no ajustadas: rasgos estables y cambios de clase/empleo posteriores al origen.")) +
  theme_void(base_size = 11) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"),
        plot.background = element_rect(fill = "#fcfcfb", color = NA), plot.margin = margin(12, 12, 12, 12))
ggsave(here::here("other analysis/output/images/figure_dag_causal_red.png"), g, width = 12, height = 8, dpi = 300, bg = "#fcfcfb")
