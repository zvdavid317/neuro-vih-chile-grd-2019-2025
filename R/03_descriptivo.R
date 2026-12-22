# =============================================================================
# 03_descriptivo.R — Variables de análisis, Tabla 1 y Tabla 2
#
# Entrada : salidas_privadas/cohorte_neuro_paciente_anio.rds   (de 02)
#           salidas_privadas/episodios_vih_2019_2025.rds        (de 02; sensibilidad estricta)
#           auxiliares/servicio_salud_macrozona.csv              (tabla de correspondencia)
# Salidas : salidas_privadas/cohorte_analisis.rds                (NO se sube)
#           salidas_privadas/cohorte_analisis_estricta.rds       (NO se sube)
#           resultados/03_tabla1_caracteristicas.csv             (Tabla 1)
#           resultados/03_tabla2_desenlaces.csv                  (Tabla 2)
#           resultados/03_datos_faltantes.csv
#           resultados/03_pruebas_letalidad.csv  (chi cuadrado de letalidad y biopsia cerebral)
#           resultados/03_pruebas_tabla1.csv     (prueba, grupos y n de cada p de la Tabla 1)
#           resultados/03_uci_uti_por_anio.csv   (paso por UCI/UTI por año)
#
# Decisiones (fase 2):
#   - Edad: <40, 40–59, ≥60 (límite inferior del tramo quinquenal; en 2025 solo
#     existe TRAMO_EDAD). La mediana de edad se calcula solo para 2019–2024.
#   - Macrozona: Norte, Centro, Sur y Región Metropolitana (RM), a partir del
#     campo SERVICIO_SALUD del primer egreso del episodio. En la auditoría de
#     la fase 2 este campo coincidió con el servicio de la comuna de residencia
#     en 99,6% de los egresos de 2019 (y con el del hospital en 93,7%), por lo
#     que se interpreta como servicio de salud de RESIDENCIA.
#   - Período: 2019 (prepandemia), 2020–2021 (pandemia de COVID-19), 2022–2025.
#   - Tipo de ingreso: urgencia frente a no urgencia (programada u obstétrica).
#   - Entidad excluyente (modelo de mortalidad): seis entidades más "más de una".
#   - Tabla 2: sin columna de biopsia cerebral (6 casos); se informa en el texto.
#   - Tabla 1: los casos con más de una entidad se cuentan en cada columna; los
#     valores p se calculan con las categorías excluyentes (grupos independientes).
#   - Paso por UCI/UTI por año (revisión por pares, fase R2): solo descriptivo, sin
#     prueba de tendencia, porque el registro o la oferta de camas pueden haber cambiado.
# =============================================================================

source(file.path("R", "00_config.R"))

ent <- c("toxo", "cripto", "tb_snc", "neurosifilis", "lmp", "encef_vih")
nombres_ent <- c(toxo = "Toxoplasmosis cerebral", cripto = "Criptococosis meníngea",
                 tb_snc = "TB del SNC", neurosifilis = "Neurosífilis", lmp = "LMP",
                 encef_vih = "Encefalopatía por VIH")

# --- 1. Variables de análisis ------------------------------------------------
normalizar <- function(x) gsub("[^A-Z ]", "", toupper(iconv(x, "UTF-8", "ASCII//TRANSLIT")))
mz <- fread(file.path("auxiliares", "servicio_salud_macrozona.csv"), encoding = "UTF-8")
mz <- unique(mz[, .(clave = normalizar(servicio_salud), macrozona)])

preparar <- function(d, toxo_var = "toxo") {
  d <- copy(d)
  if (toxo_var != "toxo") d[, toxo := get(toxo_var)]
  d[, n_entidades := rowSums(.SD), .SDcols = ent]
  d[, edad_cat := factor(fcase(edad_tramo_inf < 40, "<40", edad_tramo_inf < 60, "40-59",
                               edad_tramo_inf >= 60, ">=60"), levels = c("<40", "40-59", ">=60"))]
  d[, sexo_f := factor(fcase(sexo == "HOMBRE", "Hombre", sexo == "MUJER", "Mujer"),
                       levels = c("Hombre", "Mujer"))]
  d[, ingreso_urgencia := factor(fcase(tipo_ingreso == "URGENCIA", "Urgencia",
                                       tipo_ingreso %in% c("PROGRAMADA", "OBSTETRICA"), "No urgencia"),
                                 levels = c("No urgencia", "Urgencia"))]
  d[, periodo := factor(fcase(anio == 2019, "2019", anio %in% 2020:2021, "2020-2021",
                              anio >= 2022, "2022-2025"), levels = c("2019", "2020-2021", "2022-2025"))]
  d[, macrozona := factor(mz$macrozona[match(normalizar(servicio_salud), mz$clave)],
                          levels = c("RM", "Norte", "Centro", "Sur"))]
  d[, entidad_excl := fifelse(n_entidades > 1, "Más de una entidad",
                              nombres_ent[ent][max.col(as.matrix(.SD) * 1L, ties.method = "first")]),
    .SDcols = ent]
  d[n_entidades == 0, entidad_excl := NA_character_]
  d[]
}

coh <- preparar(readRDS(file.path(dir_privado, "cohorte_neuro_paciente_anio.rds")))

# Cohorte con toxoplasmosis estricta (sensibilidad): primer episodio por paciente-año
ep <- readRDS(file.path(dir_privado, "episodios_vih_2019_2025.rds"))
x <- ep[nucleo_estricto == TRUE][order(anio, ID_BENEFICIARIO, fecha_ingreso)]
x[, orden := seq_len(.N), by = .(anio, ID_BENEFICIARIO)]
x[is.na(ID_BENEFICIARIO), orden := 1L]
coh_est <- preparar(x[orden == 1L & (is.na(edad_tramo_inf) | edad_tramo_inf >= 15)], toxo_var = "toxo_estricta")
rm(ep, x)

# Nivel de referencia de la entidad excluyente: la categoría más frecuente
ref_ent <- coh[, .N, by = entidad_excl][order(-N)][1, entidad_excl]
niveles_ent <- c(ref_ent, setdiff(c(nombres_ent, "Más de una entidad"), ref_ent))
coh[, entidad_excl := factor(entidad_excl, levels = niveles_ent)]
coh_est[, entidad_excl := factor(entidad_excl, levels = niveles_ent)]
saveRDS(coh, file.path(dir_privado, "cohorte_analisis.rds"))
saveRDS(coh_est, file.path(dir_privado, "cohorte_analisis_estricta.rds"))

# --- 2. Datos faltantes ------------------------------------------------------
falt <- data.table(variable = c("edad_cat", "edad (exacta, 2019-2024)", "sexo_f", "ingreso_urgencia", "macrozona", "hosp_ingreso"),
                   n_faltante = c(sum(is.na(coh$edad_cat)), sum(is.na(coh[anio <= 2024, edad])),
                                  sum(is.na(coh$sexo_f)), sum(is.na(coh$ingreso_urgencia)),
                                  sum(is.na(coh$macrozona)), sum(is.na(coh$hosp_ingreso))),
                   n_total = c(nrow(coh), nrow(coh[anio <= 2024]), rep(nrow(coh), 4)))
falt[, pct := round(100 * n_faltante / n_total, 1)]
fwrite(falt, file.path(dir_result, "03_datos_faltantes.csv"))
print(falt)

# --- 3. Tabla 1: características por entidad ---------------------------------
n_pct <- function(x) sprintf("%d (%.1f)", sum(x, na.rm = TRUE), 100 * sum(x, na.rm = TRUE) / sum(!is.na(x)))
med_ric <- function(x) { q <- quantile(x, c(.5, .25, .75), na.rm = TRUE); sprintf("%.0f (%.0f-%.0f)", q[1], q[2], q[3]) }

describir <- function(d) {
  c("Casos, n"                          = as.character(nrow(d)),
    "Edad, mediana (RIC), 2019-2024"   = med_ric(d[anio <= 2024, edad]),
    "Edad <40 años"                     = n_pct(d$edad_cat == "<40"),
    "Edad 40-59 años"                   = n_pct(d$edad_cat == "40-59"),
    "Edad >=60 años"                    = n_pct(d$edad_cat == ">=60"),
    "Hombres"                           = n_pct(d$sexo_f == "Hombre"),
    "Ingreso por urgencia"              = n_pct(d$ingreso_urgencia == "Urgencia"),
    "Macrozona RM"                      = n_pct(d$macrozona == "RM"),
    "Macrozona Norte"                   = n_pct(d$macrozona == "Norte"),
    "Macrozona Centro"                  = n_pct(d$macrozona == "Centro"),
    "Macrozona Sur"                     = n_pct(d$macrozona == "Sur"),
    "Más de una entidad"                = n_pct(d$n_entidades > 1))
}
t1 <- data.table(caracteristica = names(describir(coh)), Total = describir(coh))
for (e in ent) t1[, (nombres_ent[e]) := describir(coh[get(e) == TRUE])]

# Valores p con categorías excluyentes (grupos independientes)
p_cat <- function(v) { tb <- table(coh[[v]], coh$entidad_excl)
  p <- suppressWarnings(chisq.test(tb)$p.value)
  if (any(suppressWarnings(chisq.test(tb))$expected < 5)) p <- fisher.test(tb, simulate.p.value = TRUE, B = 1e5)$p.value
  p }
set.seed(2026)
pv <- c("Edad, mediana (RIC), 2019-2024" = kruskal.test(edad ~ entidad_excl, data = coh[anio <= 2024])$p.value,
        "Edad <40 años" = p_cat("edad_cat"), "Hombres" = p_cat("sexo_f"),
        "Ingreso por urgencia" = p_cat("ingreso_urgencia"), "Macrozona RM" = p_cat("macrozona"))
t1[, p := fifelse(caracteristica %in% names(pv), format.pval(pv[caracteristica], digits = 2, eps = 0.001), "")]
fwrite(t1, file.path(dir_result, "03_tabla1_caracteristicas.csv"))
print(t1)

# Detalle de cada p de la Tabla 1: qué prueba se usó, entre qué grupos y con cuántos
# casos (fase R2). Usa la misma regla que p_cat(): Fisher si algún esperado es < 5.
detalle_p <- function(v, etiqueta) {
  ch <- suppressWarnings(chisq.test(table(coh[[v]], coh$entidad_excl)))
  data.table(caracteristica = etiqueta, categorias = nlevels(coh[[v]]), grupos_entidad = ncol(ch$observed),
             n = sum(ch$observed), prueba = if (any(ch$expected < 5)) "Fisher (simulación)" else "Chi cuadrado",
             esperado_minimo = round(min(ch$expected), 1))
}
kw <- coh[anio <= 2024 & !is.na(edad)]
pruebas_t1 <- rbind(
  data.table(caracteristica = "Edad, mediana (RIC), 2019-2024", categorias = NA_integer_,
             grupos_entidad = uniqueN(kw$entidad_excl), n = nrow(kw), prueba = "Kruskal-Wallis", esperado_minimo = NA_real_),
  detalle_p("edad_cat", "Edad <40 años"), detalle_p("sexo_f", "Hombres"),
  detalle_p("ingreso_urgencia", "Ingreso por urgencia"), detalle_p("macrozona", "Macrozona RM"))
pruebas_t1[, p := signif(pv[caracteristica], 2)]
fwrite(pruebas_t1, file.path(dir_result, "03_pruebas_tabla1.csv"))
print(pruebas_t1)

# --- 4. Tabla 2: desenlaces por entidad y por macrozona ----------------------
desenlaces <- function(d, grupo) data.table(
  grupo = grupo, casos = nrow(d),
  fallecidos = n_pct(d$fallecido),
  uci_uti = n_pct(d$uci),
  vm = n_pct(d$vm),
  puncion_lumbar = n_pct(d$puncion_lumbar),
  derivacion_ventricular = n_pct(d$derivacion_ventricular),
  estadia_sobrevivientes = med_ric(d[fallecido == FALSE, estadia]))
t2 <- rbindlist(c(
  list(desenlaces(coh, "Total")),
  lapply(ent, function(e) desenlaces(coh[get(e) == TRUE], nombres_ent[e])),
  lapply(levels(coh$macrozona), function(m) desenlaces(coh[macrozona == m], paste("Macrozona", m)))))
fwrite(t2, file.path(dir_result, "03_tabla2_desenlaces.csv"))
# Biopsia cerebral: muy infrecuente; se informa en el texto y no como columna (decisión del autor, fase 2)
cat("Biopsia cerebral en la cohorte: n =", sum(coh$biopsia_cerebral), "de", nrow(coh), "\n")
print(t2)

# Prueba de letalidad entre macrozonas y entre entidades (categorías excluyentes)
pruebas <- data.table(
  prueba = c("macrozona", "entidad", "biopsia_cerebral_n", "biopsia_cerebral_pct"),
  valor = c(chisq.test(table(coh$macrozona, coh$fallecido))$p.value,
        chisq.test(table(coh$entidad_excl, coh$fallecido))$p.value,
        sum(coh$biopsia_cerebral), round(100 * mean(coh$biopsia_cerebral), 1)))
# (Fase 5) Se guardan en CSV para las notas de la Tabla 2 y el texto de Resultados
fwrite(pruebas, file.path(dir_result, "03_pruebas_letalidad.csv"))
cat("Letalidad por macrozona, chi cuadrado p =", format.pval(pruebas$valor[1], digits = 2), "\n")
cat("Letalidad por entidad excluyente, chi cuadrado p =", format.pval(pruebas$valor[2], digits = 2), "\n")

# --- 5. Paso por UCI/UTI por año (fase R2) -----------------------------------
# Servicio de ingreso, traslado o alta de cuidados intensivos o intermedios (02).
# La última columna repite el porcentaje en los episodios atendidos solo en los 65
# hospitales presentes los siete años (descarta el efecto de los hospitales nuevos).
uci_anio <- coh[, .(casos = .N, uci_uti = sum(uci), pct = round(100 * mean(uci), 1),
                    pct_65_hospitales = round(100 * mean(uci[hosp_todos_anios]), 1)), keyby = anio]
fwrite(uci_anio, file.path(dir_result, "03_uci_uti_por_anio.csv"))
print(uci_anio)
