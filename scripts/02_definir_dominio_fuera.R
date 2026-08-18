# ==============================================================================
# SCRIPT:   02_definir_dominio_fuera.R   [Fase 1 — Paso 0]
# OBJETIVO: Fijar el bounding box del delta de Tumbes para el export de MapBiomas
#           (debe cubrir Santuario + ZA + manglar FUERA del AOI) y dejar una
#           referencia del dominio "fuera del ANP" (delta − AOI).
# INPUTS (legacy, por referencia): AOI y GMW en 03_DATOS/SHAPEFILES/
# OUTPUT:   08_OUTPUTS/bbox_export_delta.csv  (extent lon/lat para EE)
#           09_FIGURES/... (opcional)
# ==============================================================================

source("00_paths.R")
suppressPackageStartupMessages(library(terra))
SHP <- file.path(RAW_DATOS, "SHAPEFILES")

aoi <- vect(file.path(SHP, "AOI_manglares_tumbes_final.shp"))
gmw <- vect(file.path(SHP, "gmw_v3_tumbes_recortado_2020.shp"))   # manglar GMW 2020 del delta

# Homogeneizar a lon/lat (EPSG:4326) para definir la región de EE
to4326 <- function(v) if (is.lonlat(v)) v else project(v, "EPSG:4326")
aoi <- to4326(aoi); gmw <- to4326(gmw)

# Extensión unión (AOI ∪ GMW) + buffer ~1 km (0.01°) para no cortar bordes
e <- union(ext(aoi), ext(gmw))
buf <- 0.01
xmin <- xmin(e)-buf; xmax <- xmax(e)+buf
ymin <- ymin(e)-buf; ymax <- ymax(e)+buf

cat(sprintf("AOI  extent (lon/lat): [%.4f, %.4f] x [%.4f, %.4f]\n", xmin(aoi),xmax(aoi),ymin(aoi),ymax(aoi)))
cat(sprintf("GMW  extent (lon/lat): [%.4f, %.4f] x [%.4f, %.4f]\n", xmin(gmw),xmax(gmw),ymin(gmw),ymax(gmw)))
cat(sprintf("BBOX export (+buffer): xmin=%.4f ymin=%.4f xmax=%.4f ymax=%.4f\n", xmin,ymin,xmax,ymax))

# Diagnóstico: ¿cuánto manglar GMW cae fuera del AOI? (grupo "fuera")
gmw_out <- erase(gmw, aoi)
ha_out  <- sum(expanse(gmw_out, unit="ha"))
cat(sprintf("Manglar GMW FUERA del AOI: %.1f ha (candidato a grupo 'fuera')\n", ha_out))

write.csv(data.frame(xmin=xmin, ymin=ymin, xmax=xmax, ymax=ymax),
          file.path(OUT_DIR, "bbox_export_delta.csv"), row.names=FALSE)
cat("[OK] escrito 08_OUTPUTS/bbox_export_delta.csv\n")
