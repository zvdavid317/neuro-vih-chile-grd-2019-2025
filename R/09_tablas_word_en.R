# =============================================================================
# 09_tablas_word_en.R — Tablas 1 a 3 en inglés, en formato Word (.docx)
# Versión en inglés de 07_tablas_word.R: mismas entradas, cifras y diseño.
#
# Entrada : resultados/03_tabla1_caracteristicas.csv, 03_tabla2_desenlaces.csv,
#           03_datos_faltantes.csv, 03_pruebas_letalidad.csv, 03_pruebas_tabla1.csv,
#           05_modelo_mortalidad.csv, 05_modelo_resumen.csv
#           auxiliares/servicio_salud_macrozona.csv (regiones de cada macrozona, nota de la Tabla 1)
# Salidas : tablas/tables_1_to_3_en.docx       (Tablas 1 a 3, con título y notas)
#
# Solo usa resultados agregados: puede ejecutarse sin las bases GRD.
# Formato de la Revista Chilena de Infectología: tablas con título arriba, notas
# y abreviaturas abajo, numeración arábiga. Punto decimal y coma de miles.
# =============================================================================

source(file.path("R", "00_config.R"))
suppressPackageStartupMessages({ library(flextable); library(officer) })

dir_tab <- "tablas"; dir.create(dir_tab, showWarnings = FALSE)
fuente <- "Times New Roman"; tam <- 9

# --- Utilidades de formato ---------------------------------------------------
# Coma de miles, guion largo en rangos y símbolos ≥ en etiquetas
es <- function(x) {
  x <- gsub("^(\\d)(\\d{3}) \\(", "\\1,\\2 (", x)               # 1712 (84.8) → 1,712 (84.8)
  x <- gsub("(\\d)-(\\d)", "\\1–\\2", x)                   # 12-33 → 12–33
  x <- gsub(">=", "≥", x, fixed = TRUE)
  x
}
mil <- function(x) formatC(x, format = "d", big.mark = ",")
# p: <0.001; si no, dos cifras significativas con 2 o 3 decimales (0.021; 0.55; 0.70)
fmt_p <- function(p) { p <- as.numeric(p)
  vapply(p, function(z) if (is.na(z)) "" else if (z < 0.001) "<0.001" else {
    d <- max(2, min(3, 1 - floor(log10(z)))); es(formatC(round(z, d), format = "f", digits = d)) }, "") }
p_csv <- function(x) es(ifelse(x == "", "", x))             # p ya formateado en el CSV

# Etiquetas en inglés de las categorías de los CSV (se detiene si falta alguna)
traduccion <- c("Total" = "Total", "Toxoplasmosis cerebral" = "Cerebral toxoplasmosis", "Criptococosis meníngea" = "Cryptococcal meningitis",
  "TB del SNC" = "CNS TB", "Neurosífilis" = "Neurosyphilis", "LMP" = "PML", "Encefalopatía por VIH" = "HIV encephalopathy",
  "Más de una entidad" = "More than one entity", "RM" = "Metropolitan Region", "Norte" = "North", "Centro" = "Central", "Sur" = "South",
  "Hombre" = "Male", "Mujer" = "Female", "No urgencia" = "Non-emergency", "Urgencia" = "Emergency",
  "<40" = "<40", "40-59" = "40-59", ">=60" = ">=60", "2019" = "2019", "2020-2021" = "2020-2021", "2022-2025" = "2022-2025")
ing <- function(x) { stopifnot(all(x %in% names(traduccion))); unname(traduccion[x]) }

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
  body_add_fpar(doc, fpar(ftext(paste0("Table ", num, ". "), fp_text(bold = TRUE, font.family = fuente, font.size = 12)),
                          ftext(texto, fp_text(font.family = fuente, font.size = 12))))
}

# Regiones de cada macrozona, de norte a sur, desde la tabla de correspondencia
mz <- fread(file.path("auxiliares", "servicio_salud_macrozona.csv"), encoding = "UTF-8")
orden_reg <- c("Arica y Parinacota", "Tarapacá", "Antofagasta", "Atacama", "Coquimbo", "Valparaíso", "O'Higgins", "Maule",
               "Ñuble", "Biobío", "La Araucanía", "Los Ríos", "Los Lagos", "Aysén", "Magallanes")
stopifnot(setequal(mz[macrozona != "RM", region], orden_reg))
regiones <- function(m) { r <- orden_reg[orden_reg %in% mz[macrozona == m, region]]
  paste0(paste(head(r, -1), collapse = ", "), ", and ", tail(r, 1)) }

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
prueba_cat <- "chi-square"; stopifnot(!any(grepl("Fisher", pt1$prueba)))
n_col <- as.integer(unlist(t1[caracteristica == "Casos, n", c("Total", col_ent), with = FALSE]))
fila <- function(car) unlist(t1[caracteristica == car, c("Total", col_ent), with = FALSE])
p_de <- function(car) t1[caracteristica == car, p]
vacia <- setNames(as.list(rep("", 7)), c("Total", col_ent))
armar <- function(etq, valores, p = "") as.data.table(c(list(caracteristica = etq), as.list(es(valores)), list(p = p_csv(p))))
tab1 <- rbindlist(list(
  armar("Age, years, median (IQR)†", fila("Edad, mediana (RIC), 2019-2024"), p_de("Edad, mediana (RIC), 2019-2024")),
  armar("Age group", unlist(vacia), p_de("Edad <40 años")),
  armar("<40 years", fila("Edad <40 años")),
  armar("40–59 years", fila("Edad 40-59 años")),
  armar("≥60 years", fila("Edad >=60 años")),
  armar("Men", fila("Hombres"), p_de("Hombres")),
  armar("Emergency admission", fila("Ingreso por urgencia"), p_de("Ingreso por urgencia")),
  armar("Macrozone of residence‡", unlist(vacia), p_de("Macrozona RM")),
  armar("Metropolitan Region", fila("Macrozona RM")),
  armar("North", fila("Macrozona Norte")),
  armar("Central", fila("Macrozona Centro")),
  armar("South", fila("Macrozona Sur")),
  armar("More than one entity§", fila("Más de una entidad"))), use.names = FALSE)
encab1 <- c("Characteristic", paste0(c("Total", ing(col_ent)), "\n(n = ", mil(n_col), ")"), "p*")
ft1 <- flextable(tab1)
ft1 <- set_header_labels(ft1, values = setNames(as.list(encab1), names(tab1)))
ft1 <- add_footer_lines(ft1, values = c(
  paste0("Values are n (%) unless otherwise indicated. Cases with more than one entity are counted in each column, so the columns add up to more than the total."),
  paste0("*The p values do not compare the columns of the table but seven mutually exclusive categories: each of the six entities without another one, and the group with more than one entity. Kruskal–Wallis test for age in years and ", prueba_cat, " test for the other characteristics; for age group and macrozone, the p value is global."),
  paste0("†Calculated for 2019–2024 (n = ", mil(n_edad), "), because the 2025 database reports only five-year age bands."),
  paste0("‡According to the health service of residence. Percentages are based on cases with available data (", mil(n_mz_ok), " in the total; ", n_mz_falt, " missing, ", es(format(pct_mz_falt)), "%). Regions: North (",
         regiones("Norte"), "); Central (", regiones("Centro"), "); and South (", regiones("Sur"), ")."),
  "§Proportion of cases in each column that also have another entity.",
  "CNS: central nervous system; IQR: interquartile range; PML: progressive multifocal leukoencephalopathy; TB: tuberculosis."))
ft1 <- estilo(ft1, filas_grupo = c(2, 8), filas_sangria = c(3:5, 9:12))
ft1 <- width(ft1, j = 1, width = 1.9); ft1 <- width(ft1, j = 2:7, width = 0.94); ft1 <- width(ft1, j = 8, width = 1.22); ft1 <- width(ft1, j = 9, width = 0.55)

# --- Tabla 2 -----------------------------------------------------------------
t2 <- fread(file.path(dir_result, "03_tabla2_desenlaces.csv"), encoding = "UTF-8")
pl <- fread(file.path(dir_result, "03_pruebas_letalidad.csv"), encoding = "UTF-8")
t2[, grupo := ing(sub("^Macrozona ", "", grupo))]
for (v in names(t2)[-(1:2)]) t2[, (v) := es(get(v))]
t2[, casos := mil(casos)]
enc <- function(txt) as.data.table(c(list(grupo = txt), as.list(setNames(rep("", 7), names(t2)[-1]))))
tab2 <- rbindlist(list(t2[1], enc("Entity*"), t2[2:7], enc("Macrozone of residence†"), t2[8:11]))
ft2 <- flextable(tab2)
ft2 <- set_header_labels(ft2, values = list(grupo = "Group", casos = "Cases, n", fallecidos = "Deaths",
  uci_uti = "ICU/IMCU", vm = "Mechanical ventilation", puncion_lumbar = "Lumbar puncture",
  derivacion_ventricular = "Ventricular shunt", estadia_sobrevivientes = "Length of stay in survivors, days, median (IQR)"))
ft2 <- add_footer_lines(ft2, values = c(
  "Values are n (%) unless otherwise indicated.",
  paste0("*Overlapping categories: cases with more than one entity are counted in each, so cases and case fatality differ from those in Table 3, which uses mutually exclusive categories. Case fatality across entities, as mutually exclusive categories: p ",
         ifelse(pl[prueba == "entidad", valor] < 0.001, "<0.001", paste("=", fmt_p(pl[prueba == "entidad", valor]))), " (chi-square)."),
  paste0("†According to the health service of residence; missing in ", n_mz_falt, " cases. The regions of each macrozone are listed in the footnote to Table 1. Case fatality across macrozones: p = ",
         fmt_p(pl[prueba == "macrozona", valor]), " (chi-square)."),
  "Procedures according to ICD-9-CM: mechanical ventilation, 96.70–96.72; lumbar puncture, 03.31; ventricular shunt, 02.3.",
  "CNS: central nervous system; ICD-9-CM: International Classification of Diseases, Ninth Revision, Clinical Modification; ICU/IMCU: intensive or intermediate care unit; IQR: interquartile range; PML: progressive multifocal leukoencephalopathy; TB: tuberculosis."))
ft2 <- estilo(ft2, filas_grupo = c(1, 2, 9), filas_sangria = c(3:8, 10:13))
ft2 <- width(ft2, j = 1, width = 1.9); ft2 <- width(ft2, j = 2, width = 0.7); ft2 <- width(ft2, j = 3:7, width = 1.0); ft2 <- width(ft2, j = 8, width = 1.3)

# --- Tabla 3 -----------------------------------------------------------------
t3 <- fread(file.path(dir_result, "05_modelo_mortalidad.csv"), encoding = "UTF-8")
rs <- fread(file.path(dir_result, "05_modelo_resumen.csv"), encoding = "UTF-8")
nombres_var <- c(edad_cat = "Age, years", sexo_f = "Sex", entidad_excl = "Neurological entity*",
                 ingreso_urgencia = "Type of admission", periodo = "Period", macrozona = "Macrozone of residence")
filas <- list(); grupo <- integer(0); sangria <- integer(0); k <- 0
for (v in unique(t3$variable)) {
  pg <- rs[[paste0("p_global_", v)]]
  k <- k + 1; grupo <- c(grupo, k)
  filas[[k]] <- data.table(cat = paste0(nombres_var[v], " (global p ", ifelse(pg < 0.001, "<0.001", paste("=", fmt_p(pg))), ")"),
                           n = "", fall = "", orc = "", ora = "", p = "")
  x <- t3[variable == v]
  for (i in seq_len(nrow(x))) {
    k <- k + 1; sangria <- c(sangria, k)
    etq <- es(ing(x$categoria[i]))
    filas[[k]] <- data.table(cat = etq, n = mil(x$n[i]),
      fall = sprintf("%s (%s)", mil(x$fallecidos[i]), es(formatC(x$letalidad_pct[i], format = "f", digits = 1))),
      orc = es(sub("1 \\(referencia\\)", "1 (ref.)", x$or_crudo_ic95[i])),
      ora = es(sub("1 \\(referencia\\)", "1 (ref.)", x$or_ajustado_ic95[i])),
      p = ifelse(x$p_ajustado[i] %in% c("", NA), "", ifelse(x$p_ajustado[i] == "<0.001", "<0.001", fmt_p(x$p_ajustado[i]))))
  }
}
tab3 <- rbindlist(filas)
ft3 <- flextable(tab3)
ft3 <- set_header_labels(ft3, values = list(cat = "Variable", n = "n", fall = "Deaths, n (%)",
  orc = "Crude OR\n(95% CI)", ora = "Adjusted OR\n(95% CI)", p = "p†"))
ft3 <- add_footer_lines(ft3, values = c(
  paste0("Logistic regression with robust standard errors clustered by admitting hospital (", rs$hospitales_cluster, " hospitals with at least one case analyzed). The analysis included ",
         mil(rs$casos_completos), " cases with complete data (", rs$excluidos_por_faltantes, " without macrozone were excluded), with ",
         mil(rs$fallecidos_modelo), " deaths. C statistic = ", es(format(rs$estadistico_c)), ". The adjusted OR accounts for all variables in the table."),
  "*Mutually exclusive categories: each entity includes only cases without another entity, so cases and case fatality differ from those in Table 2, which uses overlapping categories. The reference is neurosyphilis (the most frequent category).",
  "†Robust Wald test for each adjusted OR. The global p value corresponds to the joint robust Wald test for each variable in the adjusted model.",
  "95% CI: 95% confidence interval; CNS: central nervous system; OR: odds ratio; PML: progressive multifocal leukoencephalopathy; ref.: reference category; TB: tuberculosis."))
ft3 <- estilo(ft3, filas_grupo = grupo, filas_sangria = sangria)
ft3 <- width(ft3, j = 1, width = 2.45); ft3 <- width(ft3, j = 2, width = 0.45); ft3 <- width(ft3, j = 3, width = 0.9)
ft3 <- width(ft3, j = 4, width = 1.12); ft3 <- width(ft3, j = 5, width = 1.05); ft3 <- width(ft3, j = 6, width = 0.52)

# --- Documento Word ----------------------------------------------------------
horizontal <- prop_section(page_size = page_size(orient = "landscape", width = 11, height = 8.5),
                           page_margins = page_mar(top = 1, bottom = 1, left = 1, right = 1), type = "nextPage")
vertical <- prop_section(page_size = page_size(orient = "portrait", width = 8.5, height = 11),
                         page_margins = page_mar(top = 1, bottom = 1, left = 1, right = 1), type = "nextPage")
doc <- read_docx()
doc <- titulo(doc, 1, "Characteristics of annual cases (one per person per year) of selected neurological complications in hospitalized people living with HIV, by entity. Chilean public health network, DRG 2019–2025.")
doc <- body_add_flextable(doc, ft1, align = "left")
doc <- body_end_block_section(doc, block_section(horizontal))
doc <- titulo(doc, 2, "In-hospital death, resource use, and length of stay by neurological entity and macrozone of residence. Chilean public health network, DRG 2019–2025.")
doc <- body_add_flextable(doc, ft2, align = "left")
doc <- body_end_block_section(doc, block_section(horizontal))
doc <- titulo(doc, 3, "Factors associated with in-hospital death in people living with HIV hospitalized with selected neurological complications. Logistic regression.")
doc <- body_add_flextable(doc, ft3, align = "left")
doc <- body_set_default_section(doc, vertical)
print(doc, target = file.path(dir_tab, "tables_1_to_3_en.docx"))
