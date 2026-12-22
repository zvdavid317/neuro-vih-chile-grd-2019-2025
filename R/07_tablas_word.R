# =============================================================================
# 07_tablas_word.R — Tablas 1 a 3 del manuscrito en formato Word (.docx)
#
# Entrada : resultados/03_tabla1_caracteristicas.csv, 03_tabla2_desenlaces.csv,
#           03_datos_faltantes.csv, 03_pruebas_letalidad.csv, 03_pruebas_tabla1.csv,
#           05_modelo_mortalidad.csv, 05_modelo_resumen.csv
#           auxiliares/servicio_salud_macrozona.csv (regiones de cada macrozona, nota de la Tabla 1)
# Salidas : tablas/tablas_1_a_3.docx           (Tablas 1 a 3, con título y notas)
#           resultados/07_cifras_texto.csv     (proporción de cada entidad en la cohorte)
#
# Solo usa resultados agregados: puede ejecutarse sin las bases GRD.
# Formato de la Revista Chilena de Infectología: tablas con título arriba, notas
# y abreviaturas abajo, numeración arábiga. Coma decimal y punto de miles.
# =============================================================================

source(file.path("R", "00_config.R"))
suppressPackageStartupMessages({ library(flextable); library(officer) })

dir_tab <- "tablas"; dir.create(dir_tab, showWarnings = FALSE)
fuente <- "Times New Roman"; tam <- 9

# --- Utilidades de formato ---------------------------------------------------
# Coma decimal, guion largo en rangos y símbolos ≥ en etiquetas
es <- function(x) {
  x <- gsub("(\\d)\\.(\\d)", "\\1,\\2", x)                 # 16.3 → 16,3
  x <- gsub("^(\\d)(\\d{3}) \\(", "\\1.\\2 (", x)               # 1712 (84,8) → 1.712 (84,8)
  x <- gsub("(\\d)-(\\d)", "\\1–\\2", x)                   # 12-33 → 12–33
  x <- gsub(">=", "≥", x, fixed = TRUE)
  x
}
mil <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
# p: <0,001; si no, dos cifras significativas con 2 o 3 decimales (0,021; 0,55; 0,70)
fmt_p <- function(p) { p <- as.numeric(p)
  vapply(p, function(z) if (is.na(z)) "" else if (z < 0.001) "<0,001" else {
    d <- max(2, min(3, 1 - floor(log10(z)))); es(formatC(round(z, d), format = "f", digits = d)) }, "") }
p_csv <- function(x) es(ifelse(x == "", "", x))             # p ya formateado en el CSV

estilo <- function(ft, filas_grupo = integer(0), filas_sangria = integer(0)) {
  ft <- font(ft, fontname = fuente, part = "all")
  ft <- fontsize(ft, size = tam, part = "all")
  ft <- bold(ft, part = "header")
  ft <- align(ft, j = -1, align = "center", part = "all")
  ft <- align(ft, j = 1, align = "left", part = "all")
  ft <- valign(ft, valign = "bottom", part = "header")
  ft <- padding(ft, padding.top = 0.5, padding.bottom = 0.5, part = "all")
  ft <- line_spacing(ft, space = 1, part = "all")
  ft <- height_all(ft, height = 0.17, part = "all"); ft <- hrule(ft, rule = "atleast", part = "all")
  if (length(filas_grupo)) ft <- bold(ft, i = filas_grupo, j = 1, part = "body")
  if (length(filas_sangria)) ft <- padding(ft, i = filas_sangria, j = 1, padding.left = 12, part = "body")
  ft <- border_remove(ft)
  ft <- hline_top(ft, border = fp_border(width = 1), part = "header")
  ft <- hline_bottom(ft, border = fp_border(width = 0.75), part = "header")
  ft <- hline_bottom(ft, border = fp_border(width = 1), part = "body")
  ft <- font(ft, fontname = fuente, part = "footer")
  ft <- fontsize(ft, size = tam - 1, part = "footer")
  ft <- align(ft, align = "left", part = "footer")
  ft
}
titulo <- function(doc, num, texto) {
  body_add_fpar(doc, fpar(ftext(paste0("Tabla ", num, ". "), fp_text(bold = TRUE, font.family = fuente, font.size = 12)),
                          ftext(texto, fp_text(font.family = fuente, font.size = 12))))
}

# Regiones de cada macrozona, de norte a sur, desde la tabla de correspondencia
mz <- fread(file.path("auxiliares", "servicio_salud_macrozona.csv"), encoding = "UTF-8")
orden_reg <- c("Arica y Parinacota", "Tarapacá", "Antofagasta", "Atacama", "Coquimbo", "Valparaíso", "O'Higgins", "Maule",
               "Ñuble", "Biobío", "La Araucanía", "Los Ríos", "Los Lagos", "Aysén", "Magallanes")
stopifnot(setequal(mz[macrozona != "RM", region], orden_reg))
regiones <- function(m) { r <- orden_reg[orden_reg %in% mz[macrozona == m, region]]
  paste0(paste(head(r, -1), collapse = ", "), " y ", tail(r, 1)) }

# --- Tabla 1 -----------------------------------------------------------------
t1 <- fread(file.path(dir_result, "03_tabla1_caracteristicas.csv"), encoding = "UTF-8")
falt <- fread(file.path(dir_result, "03_datos_faltantes.csv"), encoding = "UTF-8")
n_edad <- falt[variable == "edad (exacta, 2019-2024)", n_total - n_faltante]
n_mz_ok <- falt[variable == "macrozona", n_total - n_faltante]
n_mz_falt <- falt[variable == "macrozona", n_faltante]; pct_mz_falt <- falt[variable == "macrozona", pct]
col_ent <- names(t1)[3:8]
# La nota de los p nombra solo las pruebas que se usaron (03_pruebas_tabla1.csv)
pt1 <- fread(file.path(dir_result, "03_pruebas_tabla1.csv"), encoding = "UTF-8")
stopifnot(all(pt1$grupos_entidad == 7), pt1[caracteristica == "Macrozona RM", n] == n_mz_ok)
prueba_cat <- if (any(pt1$prueba == "Fisher (simulación)")) "chi cuadrado o exacta de Fisher con simulación" else "chi cuadrado"
n_col <- as.integer(unlist(t1[caracteristica == "Casos, n", c("Total", col_ent), with = FALSE]))
fila <- function(car) unlist(t1[caracteristica == car, c("Total", col_ent), with = FALSE])
p_de <- function(car) t1[caracteristica == car, p]
vacia <- setNames(as.list(rep("", 7)), c("Total", col_ent))
armar <- function(etq, valores, p = "") as.data.table(c(list(caracteristica = etq), as.list(es(valores)), list(p = p_csv(p))))
tab1 <- rbindlist(list(
  armar("Edad, años, mediana (RIC)†", fila("Edad, mediana (RIC), 2019-2024"), p_de("Edad, mediana (RIC), 2019-2024")),
  armar("Grupo de edad", unlist(vacia), p_de("Edad <40 años")),
  armar("<40 años", fila("Edad <40 años")),
  armar("40–59 años", fila("Edad 40-59 años")),
  armar("≥60 años", fila("Edad >=60 años")),
  armar("Hombres", fila("Hombres"), p_de("Hombres")),
  armar("Ingreso por urgencia", fila("Ingreso por urgencia"), p_de("Ingreso por urgencia")),
  armar("Macrozona de residencia‡", unlist(vacia), p_de("Macrozona RM")),
  armar("Región Metropolitana", fila("Macrozona RM")),
  armar("Norte", fila("Macrozona Norte")),
  armar("Centro", fila("Macrozona Centro")),
  armar("Sur", fila("Macrozona Sur")),
  armar("Más de una entidad§", fila("Más de una entidad"))), use.names = FALSE)
encab1 <- c("Característica", paste0(c("Total", col_ent), "\n(n = ", mil(n_col), ")"), "p*")
ft1 <- flextable(tab1)
ft1 <- set_header_labels(ft1, values = setNames(as.list(encab1), names(tab1)))
ft1 <- add_footer_lines(ft1, values = c(
  paste0("Valores expresados como n (%), salvo indicación. Los casos con más de una entidad se cuentan en cada columna, por lo que la suma de las columnas supera el total."),
  paste0("*Los valores p no comparan las columnas de la tabla, sino siete categorías excluyentes: cada una de las seis entidades sin otra asociada y el grupo con más de una entidad. Prueba de Kruskal-Wallis para la edad en años y de ", prueba_cat, " para las demás características; en el grupo de edad y la macrozona, el p es global."),
  paste0("†Calculada para 2019–2024 (n = ", mil(n_edad), "), porque la base de 2025 solo informa tramos quinquenales de edad."),
  paste0("‡Según el servicio de salud de residencia. Porcentajes calculados sobre los casos con dato (", mil(n_mz_ok), " en el total; ", n_mz_falt, " sin dato, ", es(format(pct_mz_falt)), "%). Regiones: Norte (",
         regiones("Norte"), "), Centro (", regiones("Centro"), ") y Sur (", regiones("Sur"), ")."),
  "§Proporción de casos de cada columna que tienen además otra entidad.",
  "LMP: leucoencefalopatía multifocal progresiva; RIC: rango intercuartílico; SNC: sistema nervioso central; TB: tuberculosis."))
ft1 <- estilo(ft1, filas_grupo = c(2, 8), filas_sangria = c(3:5, 9:12))
ft1 <- width(ft1, j = 1, width = 1.9); ft1 <- width(ft1, j = 2:8, width = 0.98); ft1 <- width(ft1, j = 9, width = 0.55)

# --- Tabla 2 -----------------------------------------------------------------
t2 <- fread(file.path(dir_result, "03_tabla2_desenlaces.csv"), encoding = "UTF-8")
pl <- fread(file.path(dir_result, "03_pruebas_letalidad.csv"), encoding = "UTF-8")
t2[, grupo := sub("^Macrozona ", "", sub("^Macrozona RM$", "Región Metropolitana", grupo))]
for (v in names(t2)[-(1:2)]) t2[, (v) := es(get(v))]
t2[, casos := mil(casos)]
enc <- function(txt) as.data.table(c(list(grupo = txt), as.list(setNames(rep("", 7), names(t2)[-1]))))
tab2 <- rbindlist(list(t2[1], enc("Entidad*"), t2[2:7], enc("Macrozona de residencia†"), t2[8:11]))
ft2 <- flextable(tab2)
ft2 <- set_header_labels(ft2, values = list(grupo = "Grupo", casos = "Casos, n", fallecidos = "Fallecidos",
  uci_uti = "UCI/UTI", vm = "Ventilación mecánica", puncion_lumbar = "Punción lumbar",
  derivacion_ventricular = "Derivación ventricular", estadia_sobrevivientes = "Estadía en sobrevivientes, días, mediana (RIC)"))
ft2 <- add_footer_lines(ft2, values = c(
  "Valores expresados como n (%), salvo indicación.",
  paste0("*Categorías superpuestas: los casos con más de una entidad se cuentan en cada una, por lo que los casos y la letalidad difieren de los de la Tabla 3, que usa categorías excluyentes. Letalidad entre entidades, como categorías excluyentes: p ",
         ifelse(pl[prueba == "entidad", valor] < 0.001, "<0,001", paste("=", fmt_p(pl[prueba == "entidad", valor]))), " (chi cuadrado)."),
  paste0("†Según el servicio de salud de residencia; sin dato en ", n_mz_falt, " casos. Regiones de cada macrozona en la nota de la Tabla 1. Letalidad entre macrozonas: p = ",
         fmt_p(pl[prueba == "macrozona", valor]), " (chi cuadrado)."),
  "Procedimientos según CIE-9-MC: ventilación mecánica, 96.70–96.72; punción lumbar, 03.31; derivación ventricular, 02.3.",
  "LMP: leucoencefalopatía multifocal progresiva; RIC: rango intercuartílico; SNC: sistema nervioso central; TB: tuberculosis; UCI/UTI: unidad de cuidados intensivos o intermedios."))
ft2 <- estilo(ft2, filas_grupo = c(1, 2, 9), filas_sangria = c(3:8, 10:13))
ft2 <- width(ft2, j = 1, width = 1.9); ft2 <- width(ft2, j = 2, width = 0.7); ft2 <- width(ft2, j = 3:7, width = 1.0); ft2 <- width(ft2, j = 8, width = 1.3)

# --- Tabla 3 -----------------------------------------------------------------
t3 <- fread(file.path(dir_result, "05_modelo_mortalidad.csv"), encoding = "UTF-8")
rs <- fread(file.path(dir_result, "05_modelo_resumen.csv"), encoding = "UTF-8")
nombres_var <- c(edad_cat = "Edad, años", sexo_f = "Sexo", entidad_excl = "Entidad neurológica*",
                 ingreso_urgencia = "Tipo de ingreso", periodo = "Período", macrozona = "Macrozona de residencia")
filas <- list(); grupo <- integer(0); sangria <- integer(0); k <- 0
for (v in unique(t3$variable)) {
  pg <- rs[[paste0("p_global_", v)]]
  k <- k + 1; grupo <- c(grupo, k)
  filas[[k]] <- data.table(cat = paste0(nombres_var[v], " (p global ", ifelse(pg < 0.001, "<0,001", paste("=", fmt_p(pg))), ")"),
                           n = "", fall = "", orc = "", ora = "", p = "")
  x <- t3[variable == v]
  for (i in seq_len(nrow(x))) {
    k <- k + 1; sangria <- c(sangria, k)
    etq <- es(x$categoria[i]); etq <- sub("^RM$", "Región Metropolitana", etq)
    filas[[k]] <- data.table(cat = etq, n = mil(x$n[i]),
      fall = sprintf("%s (%s)", mil(x$fallecidos[i]), es(formatC(x$letalidad_pct[i], format = "f", digits = 1))),
      orc = es(sub("1 \\(referencia\\)", "1 (ref.)", x$or_crudo_ic95[i])),
      ora = es(sub("1 \\(referencia\\)", "1 (ref.)", x$or_ajustado_ic95[i])),
      p = ifelse(x$p_ajustado[i] %in% c("", NA), "", ifelse(x$p_ajustado[i] == "<0.001", "<0,001", fmt_p(x$p_ajustado[i]))))
  }
}
tab3 <- rbindlist(filas)
ft3 <- flextable(tab3)
ft3 <- set_header_labels(ft3, values = list(cat = "Variable", n = "n", fall = "Fallecidos, n (%)",
  orc = "OR crudo\n(IC 95%)", ora = "OR ajustado\n(IC 95%)", p = "p†"))
ft3 <- add_footer_lines(ft3, values = c(
  paste0("Regresión logística con errores estándar robustos agrupados por hospital de ingreso (", rs$hospitales_cluster, " hospitales con al menos un caso analizado). Se analizaron ",
         mil(rs$casos_completos), " casos con datos completos (se excluyeron ", rs$excluidos_por_faltantes, " sin macrozona), con ",
         mil(rs$fallecidos_modelo), " fallecidos. Estadístico C = ", es(format(rs$estadistico_c)), ". El OR ajustado considera todas las variables de la tabla."),
  "*Categorías excluyentes: cada entidad incluye solo los casos sin otra entidad, por lo que los casos y la letalidad difieren de los de la Tabla 2, que usa categorías superpuestas. La referencia es la neurosífilis (categoría más frecuente).",
  "†Prueba de Wald robusta de cada OR ajustado. El p global corresponde a la prueba de Wald robusta conjunta de cada variable en el modelo ajustado.",
  "IC 95%: intervalo de confianza de 95%; LMP: leucoencefalopatía multifocal progresiva; OR: odds ratio; ref.: categoría de referencia; SNC: sistema nervioso central; TB: tuberculosis."))
ft3 <- estilo(ft3, filas_grupo = grupo, filas_sangria = sangria)
ft3 <- width(ft3, j = 1, width = 2.25); ft3 <- width(ft3, j = 2, width = 0.5); ft3 <- width(ft3, j = 3, width = 0.9)
ft3 <- width(ft3, j = 4:5, width = 1.1); ft3 <- width(ft3, j = 6, width = 0.6)

# --- Documento Word ----------------------------------------------------------
horizontal <- prop_section(page_size = page_size(orient = "landscape", width = 11, height = 8.5),
                           page_margins = page_mar(top = 1, bottom = 1, left = 1, right = 1), type = "nextPage")
vertical <- prop_section(page_size = page_size(orient = "portrait", width = 8.5, height = 11),
                         page_margins = page_mar(top = 1, bottom = 1, left = 1, right = 1), type = "nextPage")
doc <- read_docx()
doc <- titulo(doc, 1, "Características de los casos persona-año de complicaciones neurológicas seleccionadas en personas que viven con VIH hospitalizadas, según entidad. Red pública chilena, GRD 2019–2025.")
doc <- body_add_flextable(doc, ft1, align = "left")
doc <- body_end_block_section(doc, block_section(horizontal))
doc <- titulo(doc, 2, "Muerte intrahospitalaria, uso de recursos y estadía según entidad neurológica y macrozona de residencia. Red pública chilena, GRD 2019–2025.")
doc <- body_add_flextable(doc, ft2, align = "left")
doc <- body_end_block_section(doc, block_section(horizontal))
doc <- titulo(doc, 3, "Factores asociados a la muerte intrahospitalaria en personas que viven con VIH hospitalizadas con complicaciones neurológicas seleccionadas. Regresión logística.")
doc <- body_add_flextable(doc, ft3, align = "left")
doc <- body_set_default_section(doc, vertical)
print(doc, target = file.path(dir_tab, "tablas_1_a_3.docx"))

# --- Cifras para el texto que no están en otras salidas -----------------------
cif <- data.table(entidad = col_ent, casos = n_col[-1], total = n_col[1])
cif[, pct_cohorte := round(100 * casos / total, 1)]
fwrite(cif, file.path(dir_result, "07_cifras_texto.csv"))
print(cif)
print(tab3)
