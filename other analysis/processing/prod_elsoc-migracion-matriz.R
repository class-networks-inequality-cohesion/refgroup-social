# Matriz de variables de migracion en ELSOC 2016-2023 --------------------------
# Filas: items de actitudes hacia migrantes, contacto y redes con migrantes.
# Columnas: N valido por ola, N de personas con 2+/3+ observaciones validas y
# N con 3+ observaciones referidas al mismo grupo migrante (cuestion_mig).
# Output: output/tables/ELSOC_migracion_matriz.xlsx

if (!require("pacman")) install.packages("pacman")
rm(list = ls())
pacman::p_load(here, readxl, openxlsx)

load(here::here("input/data/original/ELSOC_Long_2016_2023_1.00.RData"))
df  <- elsoc_long_2016_2023
ref <- as.data.frame(readxl::read_excel(here::here("input/data/original/Listado-de-Variables-ELSOC-2.xlsx"),
                                        sheet = "Español"))

miss_codes <- c(-999, -888, -777, -666)
waves      <- c(`1` = 2016, `2` = 2017, `3` = 2018, `4` = 2019, `5` = 2021, `6` = 2022, `7` = 2023)
grupos     <- c(`1` = "PER", `2` = "VEN", `3` = "HAI")

# Seleccion y clasificacion de items -------------------------------------------
# grupo_var = "Si": el item pregunta por el grupo asignado en cuestion_mig
items <- read.table(header = TRUE, sep = "|", strip.white = TRUE, stringsAsFactors = FALSE, text = "
variable | dimension | subdimension                          | grupo_var | nota
r03_04   | Redes     | Conocidos inmigrantes (generador de posiciones) | Si | Modulo de redes en olas impares; en 2021 y 2023 solo muestra original
r05_01   | Redes     | Conocidos en entorno cotidiano         | Si | No se aplico en 2021 (CATI)
r05_02   | Redes     | Amigos en entorno cotidiano            | Si | No se aplico en 2021 (CATI)
r17      | Redes     | Contacto extendido (amigos de amigos)  | Si | En 2023 solo muestra original
r06      | Contacto  | Frecuencia de contacto                 | Si | No se aplico en 2021 (CATI)
r07      | Contacto  | Calidad del contacto (positivo)        | Si | Filtro: solo si r06 > Nunca
r08      | Contacto  | Contacto negativo                      | Si | Filtro r06 > Nunca en 2017, 2019, 2022 y 2023; a todos en 2016 y 2018
r09      | Actitudes | Simpatia (afecto)                      | Si |
r10      | Actitudes | Similitud percibida                    | Si |
r11      | Actitudes | Ansiedad intergrupal                   | Si |
r16      | Actitudes | Confianza en el grupo                  | Si |
c06_06   | Actitudes | Confianza en inmigrantes (modulo Ciudadania) | Si | En 2018 a ambas muestras; en 2023 solo muestra original
r12_01   | Actitudes | Normas: familia valora amigos migrantes | Si |
r12_02   | Actitudes | Normas: amigos valoran amigos migrantes | Si |
r12_03   | Actitudes | Amenaza simbolica (identidad)          | Si |
r12_04   | Actitudes | Amenaza realista (desempleo)           | Si |
r12_05   | Actitudes | Aculturacion: mantener costumbres      | Si |
r12_06   | Actitudes | Aculturacion: adoptar costumbres chilenas | Si |
r12_07   | Actitudes | Aculturacion: tener amigos chilenos    | Si |
r18_01   | Actitudes | Politica: fomentar migracion calificada | Si | En 2023 solo muestra original
r18_02   | Actitudes | Derechos: acceso igualitario a salud   | Si | En 2023 solo muestra original
c37_05   | Actitudes | Politica: restringir ingreso de inmigrantes | No | Inmigrantes en general; solo muestra original
d01_04   | Actitudes | Estatus social percibido del grupo     | Si | En 2023 solo muestra original
f01_05   | Actitudes | Conflicto percibido chilenos-peruanos  | No | Siempre referido a peruanos
")

# Helpers ----------------------------------------------------------------------
is_valid <- function(x) !is.na(x) & !(as.numeric(x) %in% miss_codes)

escala <- function(x) {
  lab <- attr(x, "labels", exact = TRUE)
  lab <- lab[!(lab %in% miss_codes)]
  paste(paste0(lab, "=", names(lab)), collapse = "; ")
}

fraseo <- function(v) {
  r <- ref[ref$codigo_longitudinal == v, ][1, ]
  if (is.na(r$codigo_longitudinal)) return(NA_character_)
  out <- r$fraseo_pregunta
  if (!is.na(r$fraseo_item) && r$fraseo_item != "-") out <- paste0(out, " [Item: ", r$fraseo_item, "]")
  out
}

ola_f   <- factor(df$ola, levels = names(waves))
grp_lab <- grupos[as.character(df$cuestion_mig)]

# Matriz principal -------------------------------------------------------------
mat <- do.call(rbind, lapply(seq_len(nrow(items)), function(i) {
  v     <- items$variable[i]
  x     <- df[[v]]
  valid <- is_valid(x)

  n_wave <- as.vector(tapply(valid, ola_f, sum))
  n_wave[n_wave == 0] <- NA

  obs_id <- rowsum(as.integer(valid), df$idencuesta)[, 1]
  # observaciones validas por persona referidas al mismo grupo (maximo entre grupos)
  obs_same <- if (items$grupo_var[i] == "Si") {
    t <- tapply(valid, list(df$idencuesta, df$cuestion_mig), sum)
    apply(t, 1, max, na.rm = TRUE)
  } else obs_id

  lab <- attr(x, "label", exact = TRUE)
  out <- data.frame(
    dimension    = items$dimension[i],
    subdimension = items$subdimension[i],
    variable     = v,
    etiqueta     = if (is.null(lab)) NA_character_ else lab,
    fraseo       = fraseo(v),
    escala       = escala(x),
    stringsAsFactors = FALSE
  )
  nw <- as.data.frame(t(n_wave)); names(nw) <- as.character(waves)
  cbind(out, nw, data.frame(
    n_olas              = sum(!is.na(n_wave)),
    olas                = paste(waves[!is.na(n_wave)], collapse = ", "),
    N_personas_1mas     = sum(obs_id >= 1),
    N_personas_2mas     = sum(obs_id >= 2),
    N_personas_3mas     = sum(obs_id >= 3),
    N_personas_3mas_mismo_grupo = if (items$grupo_var[i] == "Si") sum(obs_same >= 3) else NA,
    pregunta_por_grupo  = items$grupo_var[i],
    nota                = items$nota[i],
    stringsAsFactors = FALSE
  ))
}))

# N por ola y grupo migrante consultado ----------------------------------------
ng <- do.call(rbind, lapply(items$variable[items$grupo_var == "Si"], function(v) {
  valid <- is_valid(df[[v]])
  t <- table(factor(df$ola[valid], levels = names(waves)),
             factor(grp_lab[valid], levels = grupos))
  cols <- as.vector(t(t))
  names(cols) <- paste(rep(waves, each = length(grupos)), grupos, sep = "_")
  data.frame(variable = v, t(cols), check.names = FALSE)
}))
ng <- ng[, c(TRUE, colSums(ng[, -1]) > 0)]   # quitar combinaciones ola-grupo sin casos
ng[ng == 0] <- NA

# Asignacion del grupo consultado ----------------------------------------------
asig <- as.data.frame.matrix(table(factor(grp_lab, levels = grupos), ola_f))
names(asig) <- as.character(waves)
asig <- cbind(grupo = rownames(asig), asig, row.names = NULL)

n_grp <- tapply(df$cuestion_mig, df$idencuesta, function(z) length(unique(z)))
asig_persona <- data.frame(
  grupos_distintos_por_persona = names(table(n_grp)),
  N_personas = as.vector(table(n_grp))
)

notas <- data.frame(Nota = c(
  "Fuente: ELSOC_Long_2016_2023_1.00.RData (formato largo). Olas: 2016, 2017, 2018, 2019, 2021, 2022, 2023 (no hubo ola en 2020).",
  "Fraseo: Listado-de-Variables-ELSOC-2.xlsx. Escala: etiquetas de valor de la base, sin codigos de perdido.",
  "N valido por ola: excluye NA y codigos -999 (No responde), -888 (No sabe), -777 (error tecnico), -666 (encuesta incompleta). Celda vacia = item no aplicado.",
  "N_personas_Kmas: participantes (idencuesta) con al menos K observaciones validas del item, sin importar el grupo consultado.",
  "N_personas_3mas_mismo_grupo: participantes con 3+ observaciones validas referidas al MISMO grupo migrante (cuestion_mig).",
  "Grupo consultado (cuestion_mig): 2016-2017 todos peruanos; 2018 muestra original peruanos y muestra refresco haitianos; 2019-2023 la muestra original se divide entre peruanos y venezolanos y la muestra refresco siempre responde por haitianos (grupo confundido con muestra). Ver hoja 'Grupo consultado'.",
  "Implicancia: el cambio intra-persona en items [PER/HAI/VEN] puede reflejar cambio del grupo evaluado. Considerar controlar por cuestion_mig o restringir a personas con el mismo grupo.",
  "Ola 2021 (ola 5) se aplico por telefono (CATI) con cuestionario reducido: no incluye r05, r06, r07, r08 ni c06_06.",
  "Muestra original (muestra = 1) y refresco 2018 (muestra = 2): varios items rotativos se aplicaron solo a la muestra original (ver columna nota).",
  "Las redes egocentradas (r13: confidentes) no registran nacionalidad, por lo que no se incluyen."
))

# Excel ------------------------------------------------------------------------
wb <- openxlsx::createWorkbook()
hs   <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#DCE6F1", border = "bottom",
                              wrapText = TRUE, valign = "center")
wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
fill <- c(Redes = "#E2EFDA", Contacto = "#FFF2CC", Actitudes = "#FCE4D6")

add_sheet <- function(name, data, freeze_col = 1) {
  openxlsx::addWorksheet(wb, name)
  openxlsx::writeData(wb, name, data, headerStyle = hs)
  openxlsx::freezePane(wb, name, firstActiveRow = 2, firstActiveCol = freeze_col)
  openxlsx::setColWidths(wb, name, cols = seq_along(data), widths = "auto")
}

add_sheet("Matriz", mat, freeze_col = 4)
openxlsx::setColWidths(wb, "Matriz", cols = 1:6, widths = c(11, 30, 9, 40, 60, 45))
openxlsx::setColWidths(wb, "Matriz", cols = 7:13, widths = 7)
openxlsx::setColWidths(wb, "Matriz", cols = 14:21, widths = c(7, 30, 10, 10, 10, 12, 10, 50))
openxlsx::addStyle(wb, "Matriz", wrap, rows = 2:(nrow(mat) + 1), cols = c(2, 4, 5, 6, 15, 21), gridExpand = TRUE)
for (d in names(fill)) {
  openxlsx::addStyle(wb, "Matriz", openxlsx::createStyle(fgFill = fill[d], wrapText = TRUE, valign = "top"),
                     rows = which(mat$dimension == d) + 1, cols = 1:3, gridExpand = TRUE)
}
openxlsx::conditionalFormatting(wb, "Matriz", cols = 7:13, rows = 2:(nrow(mat) + 1),
                                style = c("#F8F8F8", "#5B9BD5"), type = "colourScale")
openxlsx::addFilter(wb, "Matriz", rows = 1, cols = seq_along(mat))

add_sheet("N por ola y grupo", ng, freeze_col = 2)
openxlsx::writeData(wb, "N por ola y grupo", "PER = peruanos, VEN = venezolanos, HAI = haitianos. Celda vacia = sin casos.",
                    startRow = nrow(ng) + 3)

openxlsx::addWorksheet(wb, "Grupo consultado")
openxlsx::writeData(wb, "Grupo consultado", "N de casos por grupo consultado (cuestion_mig) y ola", startRow = 1)
openxlsx::writeData(wb, "Grupo consultado", asig, startRow = 2, headerStyle = hs)
openxlsx::writeData(wb, "Grupo consultado", "N de personas segun cuantos grupos distintos se le consultaron en el panel",
                    startRow = nrow(asig) + 5)
openxlsx::writeData(wb, "Grupo consultado", asig_persona, startRow = nrow(asig) + 6, headerStyle = hs)
openxlsx::setColWidths(wb, "Grupo consultado", cols = 1:8, widths = c(30, rep(9, 7)))

add_sheet("Notas", notas)
openxlsx::setColWidths(wb, "Notas", cols = 1, widths = 140)

openxlsx::saveWorkbook(wb, here::here("other analysis/output/tables/ELSOC_migracion_matriz.xlsx"), overwrite = TRUE)

print(mat[, c("variable", as.character(waves), "n_olas", "N_personas_3mas", "N_personas_3mas_mismo_grupo")])
