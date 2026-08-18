# ==============================================================================
# SCRIPT:   03_zonas.R   [Fase 1 — Paso 2]
# OBJETIVO: Construir el ráster de zonas (núcleo/ZA/fuera) alineado a la grilla
#           MapBiomas del DOMINIO AMPLIADO. Reproyecta VECTORES al CRS del ráster
#           (no al revés). Área geodésica con cellSize.
# INPUT:    03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif
#           SHAPEFILES/SNTUMBES.shp  ·  AOI_manglares_tumbes_final.shp
# OUTPUT:   08_OUTPUTS/zonas_manglar.tif  ·  08_OUTPUTS/zona_areas.csv
#           09_FIGURES/qa_zonas_dominio.png
# ==============================================================================
source("00_paths.R")
suppressPackageStartupMessages(library(terra))
SHP <- file.path(RAW_DATOS, "SHAPEFILES")

r <- rast(file.path(PROJECT_DIR, "03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y", 1985:2024)
tmpl <- r[[1]]

san <- project(vect(file.path(SHP, "SNTUMBES.shp")), crs(r))
aoi <- project(vect(file.path(SHP, "AOI_manglares_tumbes_final.shp")), crs(r))

# --- Zonas: 1 núcleo (Santuario) · 2 ZA (AOI-Santuario) · 3 fuera (resto) ------
z_aoi <- rasterize(aoi, tmpl, field=1, background=0)
z_san <- rasterize(san, tmpl, field=1, background=0)
zona  <- ifel(z_san==1, 1, ifel(z_aoi==1, 2, 3))
names(zona) <- "zona"
levels(zona) <- data.frame(value=1:3, zona=c("nucleo","ZA","fuera"))
writeRaster(zona, file.path(OUT_DIR, "zonas_manglar.tif"), overwrite=TRUE, datatype="INT1U")

# --- Áreas por zona + manglar (ever>=3 años y 2024) por zona ------------------
csz   <- cellSize(zona, unit="ha")
area  <- zonal(csz, zona, "sum")
mever <- sum(r==5, na.rm=TRUE) >= 3
m2024 <- r[["y2024"]]==5
ever_ha <- zonal(csz*mever, zona, "sum", na.rm=TRUE)
m24_ha  <- zonal(csz*m2024, zona, "sum", na.rm=TRUE)
tab <- data.frame(zona=area$zona, area_ha=round(area$area,1),
                  manglar_ever_ha=round(ever_ha[,2],1),
                  manglar_2024_ha=round(m24_ha[,2],1))
write.csv(tab, file.path(OUT_DIR, "zona_areas.csv"), row.names=FALSE)
cat("=== Áreas por zona ===\n"); print(tab)
cat(sprintf("\nQC núcleo ~2974 ha? -> %.1f | ZA ~5211 ha? -> %.1f\n",
    tab$area_ha[tab$zona=="nucleo"], tab$area_ha[tab$zona=="ZA"]))
cat(sprintf("Manglar peruano FUERA del ANP (ever): %.1f ha de %.1f ha totales (%.0f%%)\n",
    tab$manglar_ever_ha[tab$zona=="fuera"], sum(tab$manglar_ever_ha),
    100*tab$manglar_ever_ha[tab$zona=="fuera"]/sum(tab$manglar_ever_ha)))

# --- QA PNG: zonas + manglar (ever) + ANP ------------------------------------
out <- file.path(FIG_DIR, "qa_zonas_dominio.png")
png(out, width=1600, height=1150, res=150); par(mar=c(4,4,3,1))
plot(zona, col=c("#2ca02c","#e8a33d","#ededed"), plg=list(x="bottomleft"),
     main="Zonas sobre el dominio ampliado (núcleo/ZA/fuera) + manglar")
plot(ifel(mever,1,NA), col="#04381d", add=TRUE, legend=FALSE)
plot(aoi, border="blue", lwd=2, add=TRUE)
dev.off()
cat("[OK] figura:", out, "\n")
