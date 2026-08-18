# ==============================================================================
# SCRIPT:   00_paths.R
# OBJETIVO: Config único de rutas para MANGLARES_v3. Reemplaza los PROJECT_DIR
#           absolutos heredados de una versión previa del proyecto. Detecta la raíz
#           del proyecto de forma portable (macOS/Windows/Linux) y define los
#           punteros a las fuentes reusadas por referencia (v2 y legacy).
# USO:      source("00_paths.R") al inicio de cada script. Convención: ejecutar
#           con working directory = 06_SCRIPTS/R/ (o abrir el proyecto ahí).
# DEFINE:   PROJECT_DIR, DATA_DIR, OUT_DIR, FIG_DIR   (dentro del proyecto)
#           LEGACY_DIR, RAW_DATOS                     (capas vectoriales referenciadas)
# ==============================================================================

# Raíz del proyecto: sube desde getwd() hasta encontrar PROJECT_STATUS.md
.find_root <- function(marker = "PROJECT_STATUS.md", start = getwd()) {
  d <- normalizePath(start, mustWork = FALSE)
  repeat {
    if (file.exists(file.path(d, marker))) return(d)
    parent <- dirname(d)
    if (identical(parent, d))
      stop("No se encontró la raíz del proyecto (falta ", marker,
           "). Ejecuta el script desde dentro de MANGLARES_v3/06_SCRIPTS/R/.")
    d <- parent
  }
}

PROJECT_DIR <- .find_root()
DATA_DIR    <- file.path(PROJECT_DIR, "04_DATA_PROCESSED")
OUT_DIR     <- file.path(PROJECT_DIR, "08_OUTPUTS")
FIG_DIR     <- file.path(PROJECT_DIR, "09_FIGURES")

# --- Capas vectoriales referenciadas (no incluidas en el repositorio) ------
LEGACY_DIR <- normalizePath(file.path(PROJECT_DIR, ".."), mustWork = FALSE)
RAW_DATOS  <- file.path(LEGACY_DIR, "03_DATOS")   # shapefiles (límite del Santuario, ZA)

for (d in c(DATA_DIR, OUT_DIR, FIG_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
