# =============================================================================
# 08_figuras_en.R — Figuras 1 y 2 con rótulos en inglés
# Versión en inglés de 06_figuras.R: mismas cifras y diseño.
#
# Entrada : resultados/02_flujo_seleccion.csv, resultados/03_tabla1_caracteristicas.csv,
#           resultados/03_tabla2_desenlaces.csv, resultados/04_tasas_anuales.csv,
#           resultados/04_tendencias_modelos.csv
# Salidas : figuras/figure1_flow_en.tiff, figuras/figure2_trend_en.tiff
#
# Solo usa resultados agregados: puede ejecutarse sin las bases GRD.
# Formato: TIFF de 600 dpi con compresión LZW, 183 mm de ancho. Texto mínimo: 7 pt a ese ancho.
# Paleta Okabe-Ito (segura para daltonismo); cada entidad tiene además su
# propio marcador y una etiqueta directa al final de su línea.
# =============================================================================

source(file.path("R", "00_config.R"))
suppressPackageStartupMessages({ library(ggplot2); library(patchwork) })

dpi <- 600
dir_fig <- "figuras"; dir.create(dir_fig, showWarnings = FALSE)
pt  <- function(x) x / ggplot2::.pt                    # puntos tipográficos → tamaño de ggplot
mil <- function(x) formatC(as.integer(x), format = "d", big.mark = ",")
dec <- function(x, d = 1) sub("^-", "\u2212", formatC(x, format = "f", digits = d))
guardar <- function(nombre, g, alto) ggsave(file.path(dir_fig, nombre), g, width = 183, height = alto,
                                            units = "mm", dpi = dpi, bg = "white", compression = "lzw")

tema <- theme_classic(base_size = 9) +
  theme(axis.text = element_text(size = 7, colour = "black"), axis.title = element_text(size = 8),
        plot.title = element_text(size = 9, hjust = 0), plot.tag = element_text(size = 10, face = "bold"),
        legend.position = "none", axis.ticks = element_line(colour = "black"))

# --- Figura 1: flujo de selección ---------------------------------------------
fl <- fread(file.path(dir_result, "02_flujo_seleccion.csv"), encoding = "UTF-8")
n  <- setNames(fl$n, sub("^([0-9b]+)\\..*", "\\1", fl$paso))
t1 <- fread(file.path(dir_result, "03_tabla1_caracteristicas.csv"), encoding = "UTF-8")
t2 <- fread(file.path(dir_result, "03_tabla2_desenlaces.csv"), encoding = "UTF-8")
primero <- function(x) as.integer(sub(" .*", "", x))   # "329 (16.3)" → 329
n_coh  <- as.integer(t1[caracteristica == "Casos, n", Total])
n_fall <- primero(t2[grupo == "Total", fallecidos])
n_mas  <- primero(t1[caracteristica == "Más de una entidad", Total])
stopifnot(n_coh == n[["7"]], n[["5"]] - n[["6"]] == n_coh)

cajas <- data.table(x = 0, y = c(6, 5, 4, 3, 2, 0.6), txt = c(
  paste0("DRG hospital discharges 2019–2025\nn = ", mil(n[["1"]])),
  paste0("Discharges with an HIV code (B20–B24 or Z21)\nn = ", mil(n[["2"]])),
  paste0("Hospitalization episodes (transfers merged)\nn = ", mil(n[["3"]])),
  paste0("Episodes with a selected neurological complication\nn = ", mil(n[["4"]])),
  paste0("First episode per person per year\nn = ", mil(n[["5"]])),
  paste0("Analysis cohort (15 years or older)\nn = ", mil(n_coh), "; in-hospital deaths = ", mil(n_fall))))
ent_en <- c("Cerebral toxoplasmosis" = "Toxoplasmosis cerebral", "Cryptococcal meningitis" = "Criptococosis meníngea",
            "CNS TB" = "TB del SNC", "Neurosyphilis" = "Neurosífilis", "PML" = "LMP",
            "HIV encephalopathy" = "Encefalopatía por VIH")
ent_n <- vapply(ent_en, function(v) as.integer(t1[caracteristica == "Casos, n"][[v]]), 1L)
lado <- data.table(x = 1.45, y = c(1.55, 0.35, -0.6), txt = c(
  paste0("Excluded: younger than 15 years\nn = ", mil(n[["6"]])),
  paste0("By entity*:\n", paste0(names(ent_n), ": ", mil(ent_n), collapse = "\n")),
  paste0("*Cases with more than one entity,\ncounted in each: ", mil(n_mas))))

f1 <- ggplot() +
  geom_segment(data = data.table(y = c(6, 5, 4, 3, 2)), aes(x = 0, xend = 0, y = y - 0.27, yend = y - 0.73 - (y == 2) * 0.4),
               arrow = arrow(length = unit(1.5, "mm"), type = "closed"), linewidth = 0.4) +
  annotate("segment", x = 0, xend = 1.03, y = 1.55, yend = 1.55, linewidth = 0.4,
           arrow = arrow(length = unit(1.5, "mm"), type = "closed")) +
  annotate("segment", x = 0.56, xend = 1.1, y = 0.6, yend = 0.6, linewidth = 0.3, linetype = "22") +
  geom_label(data = cajas, aes(x, y, label = txt), size = pt(8), label.r = unit(0, "pt"),
             label.padding = unit(4, "pt"), lineheight = 0.95, linewidth = 0.4) +
  geom_label(data = lado, aes(x, y, label = txt), size = pt(7.5), label.r = unit(0, "pt"), hjust = 0.5,
             label.padding = unit(4, "pt"), lineheight = 0.95, linewidth = 0.3, fill = "grey96") +
  coord_cartesian(xlim = c(-0.85, 2.15), ylim = c(-0.9, 6.35), expand = FALSE) +
  theme_void()
guardar("figure1_flow_en.tiff", f1, 140)

# --- Figura 2: tendencia anual -------------------------------------------------
ta  <- fread(file.path(dir_result, "04_tasas_anuales.csv"))
mod <- fread(file.path(dir_result, "04_tendencias_modelos.csv"), encoding = "UTF-8")
etiq_cpa <- function(an, r) { x <- mod[analisis == an & resultado == r]
  paste0("APC ", dec(x$cpa), "% (95% CI ", dec(x$cpa_li), " to ", dec(x$cpa_ls), ")") }
covid <- annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf, fill = "grey90")
nuc   <- ta[resultado == "nucleo"]
eje_x <- scale_x_continuous(breaks = anios, labels = c("2019", "", "2021", "", "2023", "", "2025"))

pa <- ggplot(nuc, aes(anio, casos)) + covid + geom_line(linewidth = 0.5) + geom_point(size = 1.6) +
  annotate("text", x = 2020.5, y = 15, label = "COVID-19", size = pt(7), colour = "grey35") +
  scale_y_continuous(limits = c(0, max(nuc$casos) * 1.12), expand = expansion(0)) + eje_x +
  labs(x = NULL, y = "Cases (n)", title = "Cases per year", tag = "A") + tema
pb <- ggplot(nuc, aes(anio, por_1000_pvvih)) + covid + geom_line(linewidth = 0.5) + geom_point(size = 1.6) +
  annotate("text", x = 2025, y = max(nuc$por_1000_pvvih) * 1.08, hjust = 1, size = pt(7),
           label = etiq_cpa("Principal (offset PVVIH)", "nucleo")) +
  scale_y_continuous(limits = c(0, max(nuc$por_1000_pvvih) * 1.15), expand = expansion(0)) + eje_x +
  labs(x = NULL, y = "Cases per 1,000 PLHIV", title = "Rate per 1,000 PLHIV (15 years or older)", tag = "B") + tema
pc <- ggplot(nuc, aes(anio, por_1000_egresos_vih)) + covid + geom_line(linewidth = 0.5) + geom_point(size = 1.6) +
  annotate("text", x = 2025, y = max(nuc$por_1000_egresos_vih) * 1.1, hjust = 1, size = pt(7),
           label = etiq_cpa("Offset egresos con VIH", "nucleo")) +
  scale_y_continuous(limits = c(0, max(nuc$por_1000_egresos_vih) * 1.17), expand = expansion(0)) + eje_x +
  labs(x = NULL, y = "Cases per 1,000 HIV discharges", title = "Rate per 1,000 HIV discharges", tag = "C") + tema

nombres_ent <- c(toxo = "Toxoplasmosis", cripto = "Cryptococcosis", tb_snc = "CNS TB",
                 neurosifilis = "Neurosyphilis", lmp = "PML", encef_vih = "HIV encephalopathy")
okabe <- c(toxo = "#E69F00", cripto = "#0072B2", tb_snc = "#D55E00", neurosifilis = "#009E73",
           lmp = "#CC79A7", encef_vih = "#666666")
# Tonos más oscuros para las etiquetas de texto (contraste >= 4,5:1 sobre blanco)
okabe_txt <- c(toxo = "#9A6700", cripto = "#0072B2", tb_snc = "#B34E00", neurosifilis = "#007A59",
               lmp = "#A8487F", encef_vih = "#666666")
formas <- c(toxo = 16, cripto = 17, tb_snc = 15, neurosifilis = 18, lmp = 1, encef_vih = 2)
en  <- ta[resultado %in% names(nombres_ent)]
fin <- en[anio == 2025][order(-por_1000_pvvih)]
fin[, y_lab := por_1000_pvvih]
# Evita el solapamiento de etiquetas: separación mínima y recentrado de cada grupo desplazado
sep <- 0.085
for (i in 2:nrow(fin)) if (fin$y_lab[i - 1] - fin$y_lab[i] < sep) fin$y_lab[i] <- fin$y_lab[i - 1] - sep
fin[, grupo := cumsum(c(TRUE, diff(y_lab) < -sep - 1e-9))]
fin[, y_lab := y_lab + mean(por_1000_pvvih - y_lab), by = grupo]
pd <- ggplot(en, aes(anio, por_1000_pvvih, colour = resultado, shape = resultado)) + covid +
  geom_line(linewidth = 0.5) + geom_point(size = 1.5) +
  geom_text(data = fin, aes(x = 2025.2, y = y_lab, label = nombres_ent[resultado]), hjust = 0, size = pt(7),
            colour = unname(okabe_txt[fin$resultado]), inherit.aes = FALSE) +
  scale_colour_manual(values = okabe) + scale_shape_manual(values = formas) +
  scale_y_continuous(limits = c(0, max(en$por_1000_pvvih) * 1.08), expand = expansion(0),
                     labels = function(x) formatC(x, format = "f", digits = 1)) + eje_x +
  coord_cartesian(xlim = c(2019, 2025), clip = "off") +
  labs(x = NULL, y = "Cases per 1,000 PLHIV", title = "Rate by entity, per 1,000 PLHIV", tag = "D") +
  tema + theme(plot.margin = margin(5.5, 72, 5.5, 5.5))
guardar("figure2_trend_en.tiff", wrap_plots(pa, pb, pc, pd, ncol = 2), 130)
