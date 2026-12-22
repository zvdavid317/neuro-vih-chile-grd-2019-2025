# Complicaciones neurológicas seleccionadas en personas con VIH hospitalizadas en la red pública chilena: análisis de egresos GRD 2019–2025

Código de análisis del artículo de investigación (en preparación) para la *Revista Chilena de Infectología*.

## Fuente de datos

Bases públicas de Grupos Relacionados por el Diagnóstico (GRD) de FONASA, años 2019 a 2025, disponibles en el portal de datos abiertos de FONASA. Las bases están despersonalizadas por la autoridad sanitaria y tienen un identificador encriptado (seudonimizadas). **Este repositorio no incluye las bases originales ni la cohorte individual derivada.**

Denominadores:
- Principal: personas que viven con VIH de 15 años o más, estimaciones de ONUSIDA 2026 (AIDSinfo), en `auxiliares/pvvih_onusida_chile_2019_2025.csv`.
- Secundario: estimaciones y proyecciones de población del INE, base 2024 (población nacional de 15 años o más al 30 de junio). El archivo del INE se descarga y se guarda en `datos/ine_proyecciones_2002-2050_base2024_regional.xlsx`.

## Cómo reproducir

1. Descargar las bases GRD 2019–2025 y descomprimir cada `.txt` en `datos/grd/` (el nombre del archivo debe contener el año).
2. Abrir R en la raíz del repositorio y ejecutar en orden:
   ```r
   source("R/01_carga.R")
   source("R/02_definicion_caso.R")
   source("R/03_descriptivo.R")
   source("R/04_tendencias.R")
   source("R/05_modelos.R")
   source("R/06_figuras.R")
   source("R/07_tablas_word.R")
   source("R/08_figuras_en.R")
   source("R/09_tablas_word_en.R")
   ```
3. Los resultados agregados se escriben en `resultados/`; las cohortes individuales, en `salidas_privadas/` (excluida del repositorio).

Los scripts 01 y 02 leen las bases completas (varios minutos); los demás tardan menos de un minuto.

Paquetes: `data.table`, `readxl`, `MASS`, `sandwich`, `lmtest`, `ggplot2` y `patchwork`; para las tablas en Word, `officer` y `flextable`. Ver `resultados/sessionInfo.txt`.

## Scripts

| Script | Contenido |
|---|---|
| `R/00_config.R` | Rutas relativas y funciones auxiliares |
| `R/01_carga.R` | Lectura con detección de codificación, armonización de columnas entre años, control de calidad, egresos con VIH |
| `R/02_definicion_caso.R` | Unión de traslados, definición de caso, primer episodio neurológico por paciente-año, flujo de selección y conteos |
| `R/03_descriptivo.R` | Variables de análisis (edad, sexo, ingreso, período, macrozona de residencia, entidad excluyente), Tabla 1, Tabla 2 y paso por UCI/UTI por año |
| `R/04_tendencias.R` | Tasas anuales (por 1.000 PVVIH, por 1.000 egresos con VIH y por 100.000 habitantes de 15 años o más) y modelos de Poisson o binomial negativa |
| `R/05_modelos.R` | Regresión logística de mortalidad intrahospitalaria con errores robustos por hospital (Tabla 3), hospitales que agrupa el modelo y sensibilidades |
| `R/06_figuras.R` | Figura 1 (flujo de selección) y Figura 2 (tendencia anual), en TIFF de 600 dpi |
| `R/07_tablas_word.R` | Tablas 1 a 3 en Word (.docx), a partir de los resultados agregados (no requiere las bases GRD) |
| `R/08_figuras_en.R` | Figuras 1 y 2 con rótulos en inglés, a partir de los resultados agregados (no requiere las bases GRD) |
| `R/09_tablas_word_en.R` | Tablas 1 a 3 en inglés, en Word (.docx), a partir de los resultados agregados (no requiere las bases GRD) |
| `auxiliares/servicio_salud_macrozona.csv` | Correspondencia servicio de salud → macrozona (Norte, Centro, Sur, RM) |

## Resultados agregados

- `resultados/01_control_calidad_por_anio.csv`: estructura y calidad de cada base.
- `resultados/01_hospitales_por_anio.csv`: hospitales presentes por año.
- `resultados/02_flujo_seleccion.csv`: flujo de selección de casos (Figura 1).
- `resultados/02_conteos_anio_entidad.csv`: casos y fallecidos por año y entidad (nivel nacional).
- `resultados/diccionario_codigos.csv`: códigos CIE-10 y CIE-9-MC usados, con su descripción oficial.
- `resultados/03_tabla1_caracteristicas.csv`, `03_tabla2_desenlaces.csv`, `03_datos_faltantes.csv`: Tablas 1 y 2.
- `resultados/03_pruebas_letalidad.csv`: chi cuadrado de la letalidad por entidad y por macrozona, y número de biopsias cerebrales.
- `resultados/03_pruebas_tabla1.csv`: prueba, grupos comparados y número de casos de cada valor p de la Tabla 1.
- `resultados/03_uci_uti_por_anio.csv`: paso por UCI/UTI por año (descriptivo).
- `resultados/04_tasas_anuales.csv`, `04_tendencias_modelos.csv`: tasas y cambio porcentual anual.
- `resultados/05_modelo_mortalidad.csv`, `05_modelo_resumen.csv`, `05_modelo_sensibilidad.csv`: Tabla 3 y sensibilidades.
- `resultados/05_hospitales.csv`: de los hospitales presentes en las bases a los que agrupa el modelo.
- `resultados/07_cifras_texto.csv`: proporción de cada entidad en la cohorte (texto de Resultados).
- `figuras/`: Figuras 1 y 2 en español (`figura1_flujo.tiff`, `figura2_tendencia.tiff`) y en inglés (`figure1_flow_en.tiff`, `figure2_trend_en.tiff`), en TIFF de 600 dpi.
- `tablas/`: Tablas 1 a 3 del manuscrito en español (`tablas_1_a_3.docx`) y en inglés (`tables_1_to_3_en.docx`).

## Licencia

Código: MIT. Datos agregados: CC BY 4.0.
