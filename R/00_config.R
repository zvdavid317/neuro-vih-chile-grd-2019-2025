# =============================================================================
# 00_config.R — Configuración común del proyecto
# Complicaciones neurológicas en personas que viven con VIH (PVVIH)
# hospitalizadas en la red pública chilena: análisis nacional GRD 2019–2025
#
# Todas las rutas son RELATIVAS a la raíz del repositorio. Para reproducir:
#   1. Descargar las bases GRD públicas desde el portal de datos abiertos de
#      FONASA y descomprimir cada archivo .txt en datos/grd/ (un .txt por año;
#      el nombre debe contener el año, p. ej. GRD_PUBLICO_2019.txt).
#   2. Ejecutar los scripts en orden desde la raíz del repositorio.
# Las bases originales y la cohorte individual NO se suben al repositorio.
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
})

# --- Rutas (relativas) -------------------------------------------------------
dir_grd       <- file.path("datos", "grd")          # bases GRD originales (no se versionan)
dir_privado   <- file.path("salidas_privadas")      # cohortes individuales (no se versionan)
dir_result    <- file.path("resultados")            # resultados agregados (sí se versionan)
for (d in c(dir_privado, dir_result)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

anios <- 2019:2025

# --- Funciones auxiliares ----------------------------------------------------

# Fechas: hasta 2022 vienen como AAAA-MM-DD; desde 2023, como DD-MM-AAAA.
parse_fecha <- function(x) {
  out <- as.IDate(rep(NA_character_, length(x)))
  i1 <- grepl("^\\d{4}-\\d{2}-\\d{2}$", x)
  i2 <- grepl("^\\d{2}-\\d{2}-\\d{4}$", x)
  out[i1] <- as.IDate(x[i1], format = "%Y-%m-%d")
  out[i2] <- as.IDate(x[i2], format = "%d-%m-%Y")
  out
}

# Concatena columnas de códigos en una sola cadena "|COD1|COD2|..." por fila,
# para buscar códigos con expresiones regulares ancladas.
pegar_codigos <- function(dt, cols) {
  do.call(paste, c(lapply(dt[, ..cols], function(x)
    fifelse(is.na(x), "", toupper(trimws(x)))), sep = "|"))
}

# TRUE si alguna posición diagnóstica (cadena de pegar_codigos) empieza con el patrón
tiene_cod <- function(cadena, patron) grepl(paste0("(^|\\|)(", patron, ")"), cadena, perl = TRUE)

# Supresión de celdas pequeñas (< 5) en resultados agregados
suprimir <- function(x) fifelse(!is.na(x) & x > 0 & x < 5, NA_integer_, as.integer(x))
