# ==============================================================================
# SCRIPT:   08_consolidar_transiciones.R   [STUB — Fase 1]
# OBJETIVO: Consolidar las tablas de extensión y transición exportadas por
#           06_SCRIPTS/GEE/07 y calcular, por zona (núcleo/ZA/fuera):
#             - trayectoria de extensión 1985–2024 + pérdida neta
#             - ganancia / pérdida / persistencia (matriz de transición)
#             - indicador de efectividad núcleo vs ZA (cuasi-contrafactual, estilo BCI)
#             - tasa de conversión manglar→antrópico (ha/año) por zona
# INPUTS:   04_DATA_PROCESSED/ (CSV exportados de GEE)  [pendientes]
# OUTPUTS:  08_OUTPUTS/extension_por_zona_1985-2024.csv
#           08_OUTPUTS/transiciones_manglar_por_zona.csv
#           08_OUTPUTS/indicador_efectividad_nucleo_ZA.csv
# ==============================================================================

source("00_paths.R")
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

# TODO Fase 1:
#   [ ] leer los CSV de extensión/transición que exporte el script GEE 07
#   [ ] calcular pérdida neta y tasas por zona
#   [ ] indicador de efectividad (núcleo vs ZA como cuasi-contrafactual)
#   [ ] escribir las 3 tablas de OUTPUTS

message("STUB 08 — pendiente de implementación (Fase 1). PROJECT_DIR = ", PROJECT_DIR)
