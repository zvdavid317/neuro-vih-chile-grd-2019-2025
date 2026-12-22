# =============================================================================
# 01_carga.R — Carga, armonización y control de calidad de las bases GRD
#
# Entrada : datos/grd/*.txt (una base GRD pública por año, 2019–2025)
# Salidas : salidas_privadas/egresos_vih_2019_2025.rds  (egresos con VIH; NO se sube)
#           resultados/01_control_calidad_por_anio.csv   (agregado; sí se sube)
#
# Problemas de formato detectados y resueltos (auditoría fase 1):
#   - Codificación variable: UTF-8 (2019–2021, 2025), UTF-16LE con BOM (2022–2023)
#     y latin-1 (2024). Se detecta automáticamente y se convierte a UTF-8.
#   - Formato de fechas: AAAA-MM-DD hasta 2022 y DD-MM-AAAA desde 2023.
#   - Identificador: CIP_ENCRIPTADO (2019–2023) e ID_BENEFICIARIO (2024–2025).
#     Se renombra a ID_BENEFICIARIO.
#   - 2025: sin FECHA_NACIMIENTO ni COMUNA; trae TRAMO_EDAD (tramos de 5 años).
#   - 2022: una línea con un campo de más (130 en vez de 129); se excluye.
# =============================================================================

source(file.path("R", "00_config.R"))

# Lee una base GRD con detección de codificación y exclusión de líneas mal formadas
leer_grd <- function(ruta) {
  bom <- readBin(ruta, "raw", 2)
  if (identical(bom, as.raw(c(0xff, 0xfe)))) {
    con <- file(ruta, encoding = "UTF-16LE"); lin <- readLines(con, warn = FALSE); close(con)
    lin[1] <- sub("^\ufeff", "", lin[1])
    enc <- "UTF-16LE"
  } else {
    lin <- readLines(ruta, warn = FALSE)
    if (all(validUTF8(lin))) enc <- "UTF-8" else { lin <- iconv(lin, "latin1", "UTF-8"); enc <- "latin-1" }
  }
  lin <- sub("\r$", "", lin)
  n_campos <- nchar(lin) - nchar(gsub("|", "", lin, fixed = TRUE)) + 1L
  esperado <- n_campos[1]                                # número de columnas del encabezado
  malas <- sum(n_campos != esperado)
  lin <- lin[n_campos == esperado]
  dt <- fread(text = lin, sep = "|", colClasses = "character", quote = "",
              na.strings = c("", "NA"), strip.white = TRUE, showProgress = FALSE)
  list(datos = dt, codificacion = enc, lineas_excluidas = malas)
}

archivos <- list.files(dir_grd, pattern = "\\.txt$", full.names = TRUE)
qc <- list(); vih <- list(); hosp <- list()

for (anio in anios) {
  ruta <- grep(as.character(anio), archivos, value = TRUE)[1]
  if (is.na(ruta)) { message("Falta la base ", anio); next }
  message("Procesando ", basename(ruta))
  lec <- leer_grd(ruta); g <- lec$datos
  n_col_original <- ncol(g)                              # antes de cualquier modificación

  # --- Armonización de nombres y columnas ------------------------------------
  if ("CIP_ENCRIPTADO" %in% names(g)) setnames(g, "CIP_ENCRIPTADO", "ID_BENEFICIARIO")
  for (v in c("FECHA_NACIMIENTO", "COMUNA", "TRAMO_EDAD")) if (!v %in% names(g)) g[, (v) := NA_character_]
  n_bruto <- nrow(g)
  g <- unique(g)                                         # elimina filas duplicadas exactas
  g[, anio := anio]

  # --- Fechas y edad ---------------------------------------------------------
  g[, `:=`(fecha_ingreso = parse_fecha(FECHA_INGRESO),
           fecha_alta    = parse_fecha(FECHAALTA),
           fecha_nac     = parse_fecha(FECHA_NACIMIENTO))]
  g[, edad := floor(as.numeric(fecha_ingreso - fecha_nac) / 365.25)]
  # 2025: límite inferior del tramo de edad (los tramos de 5 años calzan con <40, 40–59, ≥60)
  g[is.na(edad) & !is.na(TRAMO_EDAD), edad_tramo_inf := as.numeric(sub("^\\[(\\d+).*", "\\1", TRAMO_EDAD))]
  g[!is.na(edad), edad_tramo_inf := 5 * floor(edad / 5)]

  # --- Identificación de egresos con VIH (B20–B24 o Z21, cualquier posición) --
  dx <- grep("^DIAGNOSTICO[0-9]+$", names(g), value = TRUE)
  g[, dx_cadena := pegar_codigos(g, dx)]
  g[, vih := tiene_cod(dx_cadena, "B2[0-4]|Z21")]

  # --- Control de calidad agregado -------------------------------------------
  qc[[as.character(anio)]] <- data.table(
    anio = anio, archivo = basename(ruta), codificacion = lec$codificacion,
    columnas = n_col_original, lineas_excluidas = lec$lineas_excluidas,
    filas_brutas = n_bruto, duplicados_exactos = n_bruto - nrow(g) + 0L,
    egresos = nrow(g), hospitales = uniqueN(g$COD_HOSPITAL),
    id_faltante = sum(is.na(g$ID_BENEFICIARIO)),
    fecha_ingreso_invalida = sum(is.na(g$fecha_ingreso)),
    fecha_alta_invalida = sum(is.na(g$fecha_alta)),
    alta_antes_ingreso = sum(g$fecha_alta < g$fecha_ingreso, na.rm = TRUE),
    egresos_vih = sum(g$vih),
    pacientes_vih_en_anio = uniqueN(g[vih == TRUE, ID_BENEFICIARIO]),
    vih_diagnostico_principal = sum(tiene_cod(g$DIAGNOSTICO1, "B2[0-4]|Z21"), na.rm = TRUE))

  hosp[[as.character(anio)]] <- data.table(anio = anio, COD_HOSPITAL = unique(g$COD_HOSPITAL))

  # --- Subconjunto de egresos con VIH (columnas necesarias) -------------------
  sv <- c("SERVICIOINGRESO", paste0("SERVICIOTRASLADO", 1:9), "SERVICIOALTA")
  px <- grep("^PROCEDIMIENTO[0-9]+$", names(g), value = TRUE)
  g[, px_cadena := pegar_codigos(g, px)]
  keep <- c("anio", "COD_HOSPITAL", "ID_BENEFICIARIO", "SEXO", "edad", "edad_tramo_inf", "SERVICIO_SALUD",
            "TIPO_INGRESO", "fecha_ingreso", "fecha_alta", "TIPOALTA", sv, "dx_cadena", "px_cadena",
            "IR_29301_SEVERIDAD")
  vih[[as.character(anio)]] <- g[vih == TRUE, ..keep]
  rm(g, lec); invisible(gc())
}

qc  <- rbindlist(qc)
vih <- rbindlist(vih, fill = TRUE)

# Hospitales por año (para la sensibilidad restringida a hospitales presentes todos los años)
hosp <- rbindlist(hosp)
fwrite(hosp, file.path(dir_result, "01_hospitales_por_anio.csv"))
fwrite(qc, file.path(dir_result, "01_control_calidad_por_anio.csv"))
saveRDS(vih, file.path(dir_privado, "egresos_vih_2019_2025.rds"))
print(qc)
