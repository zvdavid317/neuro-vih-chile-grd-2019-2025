# =============================================================================
# 02_definicion_caso.R — Unión de traslados, definición de caso y cohorte
#
# Entrada : salidas_privadas/egresos_vih_2019_2025.rds        (de 01_carga.R)
#           resultados/01_control_calidad_por_anio.csv
# Salidas : salidas_privadas/episodios_vih_2019_2025.rds        (NO se sube)
#           salidas_privadas/cohorte_neuro_paciente_anio.rds    (NO se sube)
#           resultados/02_flujo_seleccion.csv                   (Figura 1)
#           resultados/02_conteos_anio_entidad.csv              (nacional, por año y entidad)
#
# Decisiones aprobadas por el autor (fase 1, 16/12/2026):
#   - Población: egresos con B20–B24 o Z21 en cualquier posición diagnóstica.
#   - Traslados: egresos del mismo ID, dentro del mismo año, se unen en un
#     episodio si el ingreso siguiente ocurre ≤ 1 día después del alta previa.
#   - Unidad de análisis: primer episodio neurológico por paciente-año (el ID no
#     es enlazable entre 2019–2020 y los años siguientes).
#   - Toxoplasmosis cerebral (definición principal): B58.2; o B58.x + G05.2; o
#     B58.8/B58.9 con al menos un marcador de compromiso del SNC en el episodio.
#     Se excluyen B58.0 (ocular), B58.1 (hepatitis) y B58.3 (pulmonar).
#     Sensibilidad: definición estricta (B58.2 o B58.x + G05.2).
#   - Se excluyen los menores de 15 años (coherencia con el denominador INE).
#   - Casos con más de una entidad: se cuentan en cada entidad (se informa el solapamiento).
# =============================================================================

source(file.path("R", "00_config.R"))

eg <- readRDS(file.path(dir_privado, "egresos_vih_2019_2025.rds"))
qc <- fread(file.path(dir_result, "01_control_calidad_por_anio.csv"))
hosp <- fread(file.path(dir_result, "01_hospitales_por_anio.csv"), colClasses = c(COD_HOSPITAL = "character"))
hosp_todos_anios <- hosp[, .N, by = COD_HOSPITAL][N == length(anios), COD_HOSPITAL]

# --- 1. Variables a nivel de egreso ------------------------------------------
sv <- c("SERVICIOINGRESO", paste0("SERVICIOTRASLADO", 1:9), "SERVICIOALTA")
rx_uci <- "CUIDADOS INTENSIVOS|TRATAMIENTOS? INTERMEDIO|^UTI "        # UCI o UTI (se excluye psiquiatría)
eg[, uci := Reduce(`|`, lapply(.SD, function(x) grepl(rx_uci, x) & !grepl("PSIQUIATR", x))), .SDcols = sv]
eg[, fallecido := TIPOALTA == "FALLECIDO"]

# --- 2. Unión de traslados en episodios --------------------------------------
setorder(eg, anio, ID_BENEFICIARIO, fecha_ingreso, fecha_alta)
eg[, nuevo := TRUE]
eg[!is.na(ID_BENEFICIARIO) & !is.na(fecha_ingreso), nuevo := {
  alta_previa <- shift(cummax(as.integer(fecha_alta)))     # cummax: maneja estadías superpuestas
  is.na(alta_previa) | (as.integer(fecha_ingreso) - alta_previa) > 1L
}, by = .(anio, ID_BENEFICIARIO)]
eg[, episodio := cumsum(nuevo)]

ep <- eg[, .(
  anio = anio[1], ID_BENEFICIARIO = ID_BENEFICIARIO[1], n_egresos = .N,
  hosp_ingreso = COD_HOSPITAL[1], hosp_alta = COD_HOSPITAL[.N],
  hosp_todos_anios = all(COD_HOSPITAL %in% hosp_todos_anios),
  servicio_salud = SERVICIO_SALUD[1], sexo = SEXO[1], edad = edad[1], edad_tramo_inf = edad_tramo_inf[1],
  tipo_ingreso = TIPO_INGRESO[1], fecha_ingreso = min(fecha_ingreso), fecha_alta = max(fecha_alta),
  fallecido = any(fallecido), uci = any(uci),
  severidad_grd = { s <- suppressWarnings(as.integer(IR_29301_SEVERIDAD))
                    if (all(is.na(s))) NA_integer_ else max(s, na.rm = TRUE) },
  dx = paste(dx_cadena, collapse = "|"), px = paste(px_cadena, collapse = "|")), by = episodio]
ep[, estadia := as.integer(fecha_alta - fecha_ingreso)]

# --- 3. Definición de caso (a nivel de episodio) -----------------------------
marcador_snc <- tiene_cod(ep$dx, "G0[0-46-9]|G9[1-6]|G40|G41|G81|G83|R29|R40|R41|R47|R51|R56|I67") |
                tiene_cod(ep$px, "87\\.03|87\\.04|88\\.91|88\\.92|03\\.31|01\\.1")
ep[, `:=`(
  toxo_estricta = tiene_cod(dx, "B58\\.2") | (tiene_cod(dx, "B58") & tiene_cod(dx, "G05\\.2")),
  cripto        = tiene_cod(dx, "B45\\.1") | (tiene_cod(dx, "B45") & tiene_cod(dx, "G02\\.1")),
  tb_snc        = tiene_cod(dx, "A17"),
  neurosifilis  = tiene_cod(dx, "A52\\.[123]"),
  lmp           = tiene_cod(dx, "A81\\.2"),
  encef_vih     = tiene_cod(dx, "B22\\.0"),
  menin_encef_ne = tiene_cod(dx, "G03|G04"),                             # exploratorio, fuera del núcleo
  vm            = tiene_cod(px, "96\\.7[012]"),
  puncion_lumbar = tiene_cod(px, "03\\.31"),
  biopsia_cerebral = tiene_cod(px, "01\\.1[34]"),
  derivacion_ventricular = tiene_cod(px, "02\\.3"))]
ep[, toxo := toxo_estricta | (tiene_cod(dx, "B58\\.[89]") & marcador_snc)]
ent <- c("toxo", "cripto", "tb_snc", "neurosifilis", "lmp", "encef_vih")
ep[, n_entidades := rowSums(.SD), .SDcols = ent]
ep[, nucleo := n_entidades > 0]
ep[, nucleo_estricto := toxo_estricta | cripto | tb_snc | neurosifilis | lmp | encef_vih]
ep[, `:=`(dx = NULL, px = NULL)]
saveRDS(ep, file.path(dir_privado, "episodios_vih_2019_2025.rds"))

# --- 4. Primer episodio neurológico por paciente-año --------------------------
primer_episodio <- function(d, var) {
  x <- d[get(var) == TRUE][order(anio, ID_BENEFICIARIO, fecha_ingreso)]
  x[, orden := seq_len(.N), by = .(anio, ID_BENEFICIARIO)]
  x[is.na(ID_BENEFICIARIO), orden := 1L]                # sin ID: cada episodio cuenta por sí mismo
  x[orden == 1L][, orden := NULL][]
}
coh_todas_edades <- primer_episodio(ep, "nucleo")
# Exclusión de menores de 15 años (aprobada por el autor): coherencia con el
# denominador INE de 15 años o más. Se conservan los casos con edad desconocida.
adulto  <- function(d) d[is.na(edad_tramo_inf) | edad_tramo_inf >= 15]
coh     <- adulto(coh_todas_edades)
coh_est <- adulto(primer_episodio(ep, "nucleo_estricto"))
saveRDS(coh, file.path(dir_privado, "cohorte_neuro_paciente_anio.rds"))

# --- 5. Flujo de selección (Figura 1) ----------------------------------------
flujo <- rbind(
  data.table(paso = "1. Egresos totales GRD", n = sum(qc$egresos)),
  data.table(paso = "2. Egresos con código de VIH (B20-B24, Z21)", n = nrow(eg)),
  data.table(paso = "3. Episodios de hospitalización (traslados unidos)", n = nrow(ep)),
  data.table(paso = "4. Episodios con evento neuro-infeccioso (núcleo)", n = sum(ep$nucleo)),
  data.table(paso = "5. Primer episodio por paciente-año", n = nrow(coh_todas_edades)),
  data.table(paso = "6. Excluidos: menores de 15 años", n = sum(coh_todas_edades$edad_tramo_inf < 15, na.rm = TRUE)),
  data.table(paso = "7. Cohorte principal (15 años o más)", n = nrow(coh)),
  data.table(paso = "7b. Ídem, toxoplasmosis estricta (sensibilidad)", n = nrow(coh_est)),
  data.table(paso = "Cohorte: edad desconocida (conservados)", n = sum(is.na(coh$edad_tramo_inf))),
  data.table(paso = "Cohorte: casos con más de una entidad (se cuentan en cada una)", n = sum(coh$n_entidades > 1)),
  data.table(paso = "Exploratorio: episodios con G03/G04 sin entidad del núcleo", n = sum(ep$menin_encef_ne & !ep$nucleo)))
fwrite(flujo, file.path(dir_result, "02_flujo_seleccion.csv"))
print(flujo)

# --- 6. Conteos por año y entidad (paciente-año) -----------------------------
conteo <- function(d, e) d[get(e) == TRUE, .(entidad = e, casos = .N, fallecidos = sum(fallecido)), by = anio]
tab <- rbindlist(c(lapply(c(ent, "nucleo"), function(e) conteo(coh, e)),
                   list(conteo(coh_est, "toxo_estricta")[, entidad := "toxo_estricta (sensibilidad)"],
                        conteo(coh_est, "nucleo_estricto")[, entidad := "nucleo_estricto (sensibilidad)"])))
tab <- merge(tab, qc[, .(anio, egresos_vih)], by = "anio")
tab[, letalidad_pct := round(100 * fallecidos / casos, 1)]
# Conteos nacionales por año y entidad: no requieren supresión (la regla de < 5
# se aplica a celdas por hospital o comuna; ver suprimir() en 00_config.R).
setorder(tab, entidad, anio)
fwrite(tab, file.path(dir_result, "02_conteos_anio_entidad.csv"))
print(dcast(tab, entidad ~ anio, value.var = "casos"))
