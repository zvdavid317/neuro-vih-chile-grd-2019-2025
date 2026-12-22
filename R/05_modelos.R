# =============================================================================
# 05_modelos.R — Mortalidad intrahospitalaria: regresión logística
#
# Entrada : salidas_privadas/cohorte_analisis.rds, cohorte_analisis_estricta.rds (de 03)
# Salidas : resultados/05_modelo_mortalidad.csv          (Tabla 3: OR crudos y ajustados)
#           resultados/05_modelo_sensibilidad.csv         (OR ajustados en las sensibilidades)
#           resultados/05_modelo_resumen.csv              (n, eventos, casos completos, C)
#           resultados/05_hospitales.csv                  (qué hospitales agrupa el modelo)
#
# Modelo (aprobado): fallecido ~ edad_cat + sexo + entidad (excluyente) +
#   tipo de ingreso + período + macrozona. Errores estándar robustos agrupados
#   por hospital de ingreso (sandwich::vcovCL, HC1) e IC 95% de Wald.
#   No se ajusta por UCI, VM, estadía ni severidad GRD (mediadores de gravedad).
#   Casos completos; se informa el número excluido por datos faltantes.
# =============================================================================

source(file.path("R", "00_config.R"))
suppressPackageStartupMessages({ library(sandwich); library(lmtest) })

coh     <- readRDS(file.path(dir_privado, "cohorte_analisis.rds"))
coh_est <- readRDS(file.path(dir_privado, "cohorte_analisis_estricta.rds"))

covars <- c("edad_cat", "sexo_f", "entidad_excl", "ingreso_urgencia", "periodo", "macrozona")
formula_aj <- reformulate(covars, response = "fallecido")

# Ajusta un modelo logístico y devuelve OR con IC 95% robustos por hospital
or_robusto <- function(f, d) {
  m  <- glm(f, family = binomial, data = d)
  ct <- coeftest(m, vcov. = vcovCL(m, cluster = d$hosp_ingreso, type = "HC1"))
  ci <- coefci(m, vcov. = vcovCL(m, cluster = d$hosp_ingreso, type = "HC1"))
  out <- data.table(termino = rownames(ct), or = exp(ct[, 1]), li = exp(ci[, 1]), ls = exp(ci[, 2]), p = ct[, 4])
  list(modelo = m, or = out[termino != "(Intercept)"])
}

# Estadístico C (área bajo la curva ROC) por la fórmula de Mann-Whitney
estadistico_c <- function(m) { p <- fitted(m); y <- m$y
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }

# --- 1. Modelo principal -----------------------------------------------------
dcc <- coh[complete.cases(coh[, c("fallecido", covars, "hosp_ingreso"), with = FALSE])]
aj  <- or_robusto(formula_aj, dcc)

# OR crudos (cada covariable por separado, misma muestra de casos completos)
crudos <- rbindlist(lapply(covars, function(v) or_robusto(reformulate(v, "fallecido"), dcc)$or))

# Tabla con todas las categorías (referencias incluidas) y n/fallecidos por categoría
filas <- rbindlist(lapply(covars, function(v) {
  x <- dcc[, .(n = .N, fallecidos = sum(fallecido)), keyby = c(v)]
  setnames(x, v, "categoria")
  x[, `:=`(variable = v, termino = paste0(v, categoria), categoria = as.character(categoria))]
}))
fmt <- function(o, l, s) fifelse(is.na(o), "1 (referencia)", sprintf("%.2f (%.2f-%.2f)", o, l, s))
t3 <- merge(filas, crudos[, .(termino, or_c = or, li_c = li, ls_c = ls)], by = "termino", all.x = TRUE, sort = FALSE)
t3 <- merge(t3, aj$or[, .(termino, or_a = or, li_a = li, ls_a = ls, p_a = p)], by = "termino", all.x = TRUE, sort = FALSE)
t3[, `:=`(letalidad_pct = round(100 * fallecidos / n, 1),
          or_crudo_ic95 = fmt(or_c, li_c, ls_c), or_ajustado_ic95 = fmt(or_a, li_a, ls_a),
          p_ajustado = fifelse(is.na(p_a), "", format.pval(p_a, digits = 2, eps = 0.001)))]
t3 <- t3[order(match(variable, covars), match(categoria, unlist(lapply(covars, function(v) levels(dcc[[v]])))))]
t3_out <- t3[, .(variable, categoria, n, fallecidos, letalidad_pct, or_crudo_ic95, or_ajustado_ic95, p_ajustado,
                 or_a = round(or_a, 3), li_a = round(li_a, 3), ls_a = round(ls_a, 3))]
fwrite(t3_out, file.path(dir_result, "05_modelo_mortalidad.csv"))
print(t3_out[, 1:8])

# Prueba global (Wald robusta) de cada covariable
wald_global <- function(m, v) {
  idx <- grep(paste0("^", v), names(coef(m))); V <- vcovCL(m, cluster = dcc$hosp_ingreso, type = "HC1")[idx, idx]
  b <- coef(m)[idx]; pchisq(as.numeric(t(b) %*% solve(V) %*% b), df = length(idx), lower.tail = FALSE)
}
resumen <- data.table(
  cohorte = nrow(coh), casos_completos = nrow(dcc), excluidos_por_faltantes = nrow(coh) - nrow(dcc),
  fallecidos_modelo = sum(dcc$fallecido), parametros = length(coef(aj$modelo)) - 1,
  eventos_por_parametro = round(sum(dcc$fallecido) / (length(coef(aj$modelo)) - 1), 1),
  hospitales_cluster = uniqueN(dcc$hosp_ingreso), estadistico_c = round(estadistico_c(aj$modelo), 3))
for (v in covars) resumen[, (paste0("p_global_", v)) := signif(wald_global(aj$modelo, v), 2)]
fwrite(resumen, file.path(dir_result, "05_modelo_resumen.csv"))
print(t(resumen))

# Hospitales: de los presentes en las bases GRD a los que agrupa el modelo (fase R2).
# El clúster es el hospital de ingreso del episodio; solo cuentan los que tienen casos.
hosp <- fread(file.path(dir_result, "01_hospitales_por_anio.csv"), colClasses = c(COD_HOSPITAL = "character"))
eg   <- readRDS(file.path(dir_privado, "egresos_vih_2019_2025.rds"))
h_todos <- hosp[, .N, by = COD_HOSPITAL][N == length(anios), COD_HOSPITAL]
h_mod   <- unique(dcc$hosp_ingreso)
hospitales <- data.table(
  grupo = c("Presentes en las bases GRD en al menos un año", "Presentes los siete años",
            "Con al menos un egreso con VIH", "Hospital de ingreso de al menos un caso de la cohorte",
            "Hospital de ingreso de al menos un caso del modelo (clúster)",
            "Clúster del modelo: presentes los siete años", "Clúster del modelo: incorporados después de 2019"),
  hospitales = c(uniqueN(hosp$COD_HOSPITAL), length(h_todos), uniqueN(eg$COD_HOSPITAL),
                 uniqueN(coh$hosp_ingreso), length(h_mod), sum(h_mod %in% h_todos),
                 sum(!h_mod %in% hosp[anio == 2019, COD_HOSPITAL])))
fwrite(hospitales, file.path(dir_result, "05_hospitales.csv"))
print(hospitales)

# --- 2. Sensibilidades (OR ajustados) ----------------------------------------
cc <- function(d) d[complete.cases(d[, c("fallecido", covars, "hosp_ingreso"), with = FALSE])]
sens <- list(
  "Principal"                     = list(d = dcc, f = formula_aj),
  "Toxoplasmosis estricta"        = list(d = cc(coh_est), f = formula_aj),
  "Excluye 2020-2021"             = list(d = dcc[!anio %in% 2020:2021],
                                         f = reformulate(setdiff(covars, "periodo"), "fallecido")),
  "65 hospitales constantes"      = list(d = dcc[hosp_todos_anios == TRUE], f = formula_aj))
# Nota: al excluir 2020–2021, el período queda con 2019 frente a 2022–2025; se omite
# para no estimar un contraste distinto del principal.
ts <- rbindlist(lapply(names(sens), function(s) {
  r <- or_robusto(sens[[s]]$f, sens[[s]]$d)
  r$or[, `:=`(analisis = s, n = nrow(sens[[s]]$d), fallecidos = sum(sens[[s]]$d$fallecido))][]
}))
ts[, `:=`(or = round(or, 2), li = round(li, 2), ls = round(ls, 2), p = signif(p, 2))]
fwrite(ts, file.path(dir_result, "05_modelo_sensibilidad.csv"))
print(dcast(ts, termino ~ analisis, value.var = "or"))
