# =============================================================================
# 04_tendencias.R — Tasas anuales y modelos de tendencia
#
# Entrada : salidas_privadas/cohorte_analisis.rds, cohorte_analisis_estricta.rds (de 03)
#           salidas_privadas/egresos_vih_2019_2025.rds (de 01; egresos con VIH por hospital)
#           resultados/01_control_calidad_por_anio.csv, 01_hospitales_por_anio.csv
#           auxiliares/pvvih_onusida_chile_2019_2025.csv  (PVVIH ≥15 años, ONUSIDA 2026)
#           datos/ine_proyecciones_2002-2050_base2024_regional.xlsx (INE base 2024; no se versiona)
# Salidas : resultados/04_tasas_anuales.csv     (datos de la Figura 2)
#           resultados/04_tendencias_modelos.csv (cambio porcentual anual, IC 95%)
#
# Modelo (aprobado): log E[casos_t] = b0 + b1·(año − 2019) + b2·COVID(2020–2021) + log(denominador_t)
#   Cambio porcentual anual (CPA) = (exp(b1) − 1) × 100, IC 95% de Wald.
#   Poisson; si la dispersión de Pearson (chi2/gl) es > 1,5, binomial negativa
#   (MASS::glm.nb); si esta no converge, cuasi-Poisson. Umbral de 1,5: criterio
#   práctico, con solo 7 puntos anuales.
#   Offset principal: PVVIH ≥15 años; secundario: egresos con VIH.
#   Sensibilidades: toxoplasmosis estricta; excluir 2020–2021 (sin término COVID);
#   solo episodios en los 65 hospitales presentes los 7 años.
# =============================================================================

source(file.path("R", "00_config.R"))
suppressPackageStartupMessages({ library(MASS); library(readxl) })

ent <- c("toxo", "cripto", "tb_snc", "neurosifilis", "lmp", "encef_vih")
coh     <- readRDS(file.path(dir_privado, "cohorte_analisis.rds"))
coh_est <- readRDS(file.path(dir_privado, "cohorte_analisis_estricta.rds"))
qc      <- fread(file.path(dir_result, "01_control_calidad_por_anio.csv"))

# --- 1. Denominadores --------------------------------------------------------
pvvih <- fread(file.path("auxiliares", "pvvih_onusida_chile_2019_2025.csv"))[, .(anio, pvvih = pvvih_15mas)]

ine <- as.data.frame(read_excel(file.path("datos", "ine_proyecciones_2002-2050_base2024_regional.xlsx"),
                                sheet = "Nacional", col_names = FALSE, .name_repair = "minimal"))
fila <- function(etiqueta) as.numeric(ine[which(trimws(ine[[1]]) == etiqueta)[1], -1])
ine <- data.table(anio = fila("Indicador"), total = fila("Población Total"), p0_14 = fila("Población 0-14 años"))
ine <- ine[anio %in% anios, .(anio, pob15 = total - p0_14)]

# Egresos con VIH en los 65 hospitales presentes todos los años (sensibilidad)
hosp <- fread(file.path(dir_result, "01_hospitales_por_anio.csv"), colClasses = c(COD_HOSPITAL = "character"))
hosp65 <- hosp[, .N, by = COD_HOSPITAL][N == length(anios), COD_HOSPITAL]
eg <- readRDS(file.path(dir_privado, "egresos_vih_2019_2025.rds"))
eg65 <- eg[COD_HOSPITAL %in% hosp65, .(egresos_vih_65 = .N), by = anio]
rm(eg)

den <- Reduce(function(a, b) merge(a, b, by = "anio"),
              list(pvvih, qc[, .(anio, egresos_vih)], eg65, ine))

# --- 2. Casos por año --------------------------------------------------------
contar <- function(d, cond, nombre) {
  x <- d[eval(parse(text = cond)), .(casos = .N), by = anio]
  x <- merge(data.table(anio = anios), x, by = "anio", all.x = TRUE)
  x[is.na(casos), casos := 0L][, resultado := nombre][]
}
casos <- rbindlist(c(
  list(contar(coh, "TRUE", "nucleo")),
  lapply(ent, function(e) contar(coh, paste0(e, " == TRUE"), e)),
  list(contar(coh_est, "TRUE", "nucleo_estricto"),
       contar(coh_est, "toxo == TRUE", "toxo_estricta"),
       contar(coh[hosp_todos_anios == TRUE], "TRUE", "nucleo_65hosp")),
  lapply(ent, function(e) contar(coh[hosp_todos_anios == TRUE], paste0(e, " == TRUE"), paste0(e, "_65hosp")))))
casos <- merge(casos, den, by = "anio")

# Tasas descriptivas (Figura 2)
tasas <- casos[, .(anio, resultado, casos,
                   por_1000_pvvih = round(1000 * casos / pvvih, 2),
                   por_1000_egresos_vih = round(1000 * casos / egresos_vih, 1),
                   por_100mil_15mas = round(1e5 * casos / pob15, 2))]
fwrite(tasas, file.path(dir_result, "04_tasas_anuales.csv"))
print(dcast(tasas[resultado == "nucleo"], . ~ anio, value.var = c("casos", "por_1000_pvvih")))

# --- 3. Modelos de tendencia --------------------------------------------------
ajustar <- function(d, denominador, covid = TRUE) {
  d <- copy(d)[, `:=`(t = anio - 2019, covid = as.integer(anio %in% 2020:2021), lo = log(get(denominador)))]
  f <- if (covid) casos ~ t + covid + offset(lo) else casos ~ t + offset(lo)
  m <- glm(f, family = poisson, data = d)
  disp <- sum(residuals(m, type = "pearson")^2) / df.residual(m)
  familia <- "Poisson"
  if (disp > 1.5) {
    mnb <- tryCatch(glm.nb(f, data = d), error = function(e) NULL, warning = function(w) NULL)
    # Si la BN no converge (theta tiende a infinito con 7 puntos), se usa
    # cuasi-Poisson, que corrige los errores estándar por la sobredispersión.
    if (!is.null(mnb)) { m <- mnb; familia <- "Binomial negativa" } else {
      m <- glm(f, family = quasipoisson, data = d); familia <- "Cuasi-Poisson (BN no convergió)" }
  }
  b <- coef(summary(m))["t", ]; ci <- confint.default(m)["t", ]
  data.table(familia = familia, dispersion_poisson = round(disp, 2),
             cpa = round(100 * (exp(b[1]) - 1), 1),
             cpa_li = round(100 * (exp(ci[1]) - 1), 1), cpa_ls = round(100 * (exp(ci[2]) - 1), 1),
             p = signif(b[4], 2), n_anios = nrow(d), casos_total = sum(d$casos))
}

esc <- list(
  list(analisis = "Principal (offset PVVIH)",           res = c("nucleo", ent), den = "pvvih", covid = TRUE, excl = FALSE),
  list(analisis = "Offset egresos con VIH",             res = c("nucleo", ent), den = "egresos_vih", covid = TRUE, excl = FALSE),
  list(analisis = "Sens.: toxoplasmosis estricta",      res = c("nucleo_estricto", "toxo_estricta"), den = "pvvih", covid = TRUE, excl = FALSE),
  list(analisis = "Sens.: excluye 2020-2021",           res = c("nucleo", ent), den = "pvvih", covid = FALSE, excl = TRUE),
  list(analisis = "Sens.: 65 hospitales (offset PVVIH)", res = c("nucleo_65hosp", paste0(ent, "_65hosp")), den = "pvvih", covid = TRUE, excl = FALSE),
  list(analisis = "Sens.: 65 hospitales (offset egresos VIH en ellos)", res = c("nucleo_65hosp", paste0(ent, "_65hosp")), den = "egresos_vih_65", covid = TRUE, excl = FALSE))

mod <- rbindlist(lapply(esc, function(s) rbindlist(lapply(s$res, function(r) {
  d <- casos[resultado == r]
  if (s$excl) d <- d[!anio %in% 2020:2021]
  cbind(data.table(analisis = s$analisis, resultado = r, offset = s$den), ajustar(d, s$den, s$covid))
}))))
fwrite(mod, file.path(dir_result, "04_tendencias_modelos.csv"))
print(mod)
