# =============================================================================
# 06_figuras.R — Figura 1 (flujo de selección) y Figura 2 (tendencia anual)
#
# Entrada : resultados/02_flujo_seleccion.csv, resultados/04_tasas_anuales.csv,
#           resultados/04_tendencias_modelos.csv
# Salidas : figuras/figura1_flujo.<formato>, figuras/figura2_tendencia.<formato>
#
# Formato: TIFF de 600 dpi con compresión LZW para el envío a la revista (acepta
# JPG o TIFF de 300 dpi o más). Para revisión rápida, cambiar `formato` a "png".
# Ancho final: 183 mm (doble columna). Texto mínimo: 7 pt a ese ancho.
# Paleta Okabe-Ito (segura para daltonismo); cada entidad tiene además su
# propio marcador y una etiqueta directa al final de su línea.
# =============================================================================

source(file.path("R", "00_config.R"))
suppressPackageStartupMessages({ library(ggplot2) })

formato <- "tiff"
dpi <- 600
dir_fig <- "figuras"; dir.create(dir_fig, showWarnings = FALSE)
pt <- function(x) x / ggplot2::.pt                                 # puntos tipográficos → tamaño de ggplot
mil <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
coma <- function(x, d = 1) sub("^-", "\u2212", formatC(x, format = "f", digits = d, decimal.mark = ","))  # signo menos tipográfico

tema <- theme_classic(base_size = 9) +
  theme(axis.text = element_text(size = 7, colour = "black"), axis.title = element_text(size = 8),
        plot.title = element_text(size = 9, hjust = 0), plot.tag = element_text(size = 10, face = "bold"),
        legend.position = "none", axis.ticks = element_line(colour = "black"))

# --- Figura 1: flujo de selección ---------------------------------------------
fl <- fread(file.path(dir_result, "02_flujo_seleccion.csv"))
n <- setNames(fl$n, sub("^([0-9b]+)\\..*", "\\1", fl$paso))
cajas <- data.table(
  x = 0, y = c(6, 5, 4, 3, 2, 0.6),
  txt = c(paste0("Egresos hospitalarios GRD 2019–2025\nn = ", mil(n["1"])),
          paste0("Egresos con código de VIH (B20–B24 o Z21)\nn = ", mil(n["2"])),
          paste0("Episodios de hospitalización (traslados unidos)\nn = ", mil(n["3"])),
          paste0("Episodios con complicación neurológica seleccionada\nn = ", mil(n["4"])),
          paste0("Primer episodio por persona-año\nn = ", mil(n["5"])),
          ""))
# El número de fallecidos se lee de la cohorte
coh <- readRDS(file.path(dir_privado, "cohorte_analisis.rds"))
cajas[6, txt := paste0("Cohorte de análisis (15 años o más)\nn = ", mil(nrow(coh)),
                       "; fallecidos intrahospitalarios = ", mil(sum(coh$fallecido)))]
ent_n <- c("Toxoplasmosis cerebral" = sum(coh$toxo), "Criptococosis meníngea" = sum(coh$cripto),
           "TB del SNC" = sum(coh$tb_snc), "Neurosífilis" = sum(coh$neurosifilis),
           "LMP" = sum(coh$lmp), "Encefalopatía por VIH" = sum(coh$encef_vih))
# "Más de una entidad" va en su propia caja: no es una séptima entidad, sino casos
# que ya están contados en dos o más entidades del listado (fase R2)
lado <- data.table(x = 1.45, y = c(1.55, 0.35, -0.6),
  txt = c(paste0("Excluidos: menores de 15 años\nn = ", mil(n["6"])),
          paste0("Por entidad*:\n", paste0(names(ent_n), ": ", mil(ent_n), collapse = "\n")),
          paste0("*Casos con más de una entidad,\ncontados en cada una: ", mil(sum(coh$n_entidades > 1)))))

f1 <- ggplot() +
  geom_segment(data = data.table(y = c(6, 5, 4, 3, 2)), aes(x = 0, xend = 0, y = y - 0.27, yend = y - 0.73 - (y == 2) * 0.4),
               arrow = arrow(length = unit(1.5, "mm"), type = "closed"), linewidth = 0.4) +
  geom_segment(aes(x = 0, xend = 1.07, y = 1.55, yend = 1.55), arrow = arrow(length = unit(1.5, "mm"), type = "closed"), linewidth = 0.4) +
  geom_label(data = cajas, aes(x, y, label = txt), size = pt(8), label.r = unit(0, "pt"),
             label.padding = unit(4, "pt"), lineheight = 0.95, linewidth = 0.4) +
  geom_label(data = lado, aes(x, y, label = txt), size = pt(7.5), label.r = unit(0, "pt"), hjust = 0.5,
             label.padding = unit(4, "pt"), lineheight = 0.95, linewidth = 0.3, fill = "grey96") +
  geom_segment(aes(x = 0.56, xend = 1.1, y = 0.6, yend = 0.6), linewidth = 0.3, linetype = "22") +
  coord_cartesian(xlim = c(-0.85, 2.15), ylim = c(-0.9, 6.35), expand = FALSE) +
  theme_void()
extra <- if (formato == "tiff") list(compression = "lzw") else list()
do.call(ggsave, c(list(file.path(dir_fig, paste0("figura1_flujo.", formato)), f1, width = 183, height = 140, units = "mm", dpi = dpi, bg = "white"), extra))

# --- Figura 2: tendencia anual -----------------------------------------------
ta  <- fread(file.path(dir_result, "04_tasas_anuales.csv"))
mod <- fread(file.path(dir_result, "04_tendencias_modelos.csv"))
etiq_cpa <- function(an, r) { x <- mod[analisis == an & resultado == r]
  paste0("CPA ", coma(x$cpa), "% (IC 95% ", coma(x$cpa_li), " a ", coma(x$cpa_ls), ")") }
covid <- annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf, fill = "grey90")
nuc <- ta[resultado == "nucleo"]
eje_x <- scale_x_continuous(breaks = anios, labels = c("2019", "", "2021", "", "2023", "", "2025"))

pa <- ggplot(nuc, aes(anio, casos)) + covid + geom_line(linewidth = 0.5) + geom_point(size = 1.6) +
  annotate("text", x = 2020.5, y = 15, label = "COVID-19", size = pt(7), colour = "grey35") +
  scale_y_continuous(limits = c(0, max(nuc$casos) * 1.12), expand = expansion(0)) + eje_x +
  labs(x = NULL, y = "Casos (n)", title = "Casos anuales", tag = "A") + tema
pb <- ggplot(nuc, aes(anio, por_1000_pvvih)) + covid + geom_line(linewidth = 0.5) + geom_point(size = 1.6) +
  annotate("text", x = 2025, y = max(nuc$por_1000_pvvih) * 1.08, hjust = 1, size = pt(7),
           label = etiq_cpa("Principal (offset PVVIH)", "nucleo")) +
  scale_y_continuous(limits = c(0, max(nuc$por_1000_pvvih) * 1.15), expand = expansion(0)) + eje_x +
  labs(x = NULL, y = "Casos por 1.000 PVVIH", title = "Tasa por 1.000 PVVIH (15 años o más)", tag = "B") + tema
pc <- ggplot(nuc, aes(anio, por_1000_egresos_vih)) + covid + geom_line(linewidth = 0.5) + geom_point(size = 1.6) +
  annotate("text", x = 2025, y = max(nuc$por_1000_egresos_vih) * 1.1, hjust = 1, size = pt(7),
           label = etiq_cpa("Offset egresos con VIH", "nucleo")) +
  scale_y_continuous(limits = c(0, max(nuc$por_1000_egresos_vih) * 1.17), expand = expansion(0)) + eje_x +
  labs(x = NULL, y = "Casos por 1.000 egresos con VIH", title = "Tasa por 1.000 egresos con VIH", tag = "C") + tema

nombres_ent <- c(toxo = "Toxoplasmosis", cripto = "Criptococosis", tb_snc = "TB del SNC",
                 neurosifilis = "Neurosífilis", lmp = "LMP", encef_vih = "Encefalopatía por VIH")
okabe <- c(toxo = "#E69F00", cripto = "#0072B2", tb_snc = "#D55E00", neurosifilis = "#009E73",
           lmp = "#CC79A7", encef_vih = "#666666")
# Tonos más oscuros para las etiquetas de texto (contraste >= 4,5:1 sobre blanco)
okabe_txt <- c(toxo = "#9A6700", cripto = "#0072B2", tb_snc = "#B34E00", neurosifilis = "#007A59",
               lmp = "#A8487F", encef_vih = "#666666")
formas <- c(toxo = 16, cripto = 17, tb_snc = 15, neurosifilis = 18, lmp = 1, encef_vih = 2)
en <- ta[resultado %in% names(nombres_ent)]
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
                     labels = function(x) formatC(x, format = "f", digits = 1, decimal.mark = ",")) +
  scale_x_continuous(breaks = anios, labels = c("2019", "", "2021", "", "2023", "", "2025")) +
  coord_cartesian(xlim = c(2019, 2025), clip = "off") +
  labs(x = NULL, y = "Casos por 1.000 PVVIH", title = "Tasa por entidad, por 1.000 PVVIH", tag = "D") +
  tema + theme(plot.margin = margin(5.5, 72, 5.5, 5.5))

if (requireNamespace("patchwork", quietly = TRUE)) {
  f2 <- patchwork::wrap_plots(pa, pb, pc, pd, ncol = 2)
  do.call(ggsave, c(list(file.path(dir_fig, paste0("figura2_tendencia.", formato)), f2, width = 183, height = 130, units = "mm", dpi = dpi, bg = "white"), extra))
} else {
  # Sin patchwork: grilla 2 × 2 con grid
  dev_fun <- switch(formato, png = grDevices::png, tiff = grDevices::tiff)
  do.call(dev_fun, c(list(file.path(dir_fig, paste0("figura2_tendencia.", formato)), width = 183, height = 130, units = "mm", res = dpi,
          type = "cairo", bg = "white"), extra))
  grid::grid.newpage(); lay <- grid::grid.layout(2, 2)
  grid::pushViewport(grid::viewport(layout = lay))
  for (k in 1:4) print(list(pa, pb, pc, pd)[[k]], vp = grid::viewport(layout.pos.row = (k - 1) %/% 2 + 1, layout.pos.col = (k - 1) %% 2 + 1))
  invisible(grDevices::dev.off())
}
