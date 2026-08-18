# ==============================================================================
# SCRIPT:   ganancia_desde_agua_mapa.R   [Fase 1 — apoyo Paso 06]
# OBJETIVO: ¿Dónde apareció manglar donde antes (1985-87) había agua? Mapa.
# OUTPUT:   09_FIGURES/ganancia_desde_agua_donde.png
# ==============================================================================
source("00_paths.R"); suppressPackageStartupMessages(library(terra))
SHP <- file.path(RAW_DATOS, "SHAPEFILES")
r <- rast(file.path(PROJECT_DIR, "03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y", 1985:2024)
mod <- function(yy) modal(r[[paste0("y", yy)]])
mE0 <- mod(1985:1987); mE3 <- mod(2022:2024)
gw  <- (mE0==33) & (mE3==5)                    # manglar-desde-agua
aoi <- project(vect(file.path(SHP,"AOI_manglares_tumbes_final.shp")), crs(r))
san <- project(vect(file.path(SHP,"SNTUMBES.shp")), crs(r))

# cuantificar: ganancia-desde-agua dentro vs fuera del AOI (para rotular el mapa)
csz <- cellSize(r[[1]], unit="ha")
ha_tot  <- as.numeric(global(ifel(gw,1,0)*csz, "sum", na.rm=TRUE))
gw_in   <- mask(ifel(gw,1,NA), aoi)
ha_in   <- as.numeric(global(ifel(!is.na(gw_in),1,0)*csz, "sum", na.rm=TRUE))
ha_out  <- ha_tot - ha_in; pct_out <- round(100*ha_out/ha_tot)
cat(sprintf("ganancia-desde-agua: total %.0f ha | dentro AOI %.0f | fuera %.0f (%d%%)\n",
            ha_tot, ha_in, ha_out, pct_out))

out <- file.path(FIG_DIR, "ganancia_desde_agua_donde.png")
png(out, width=1950, height=1350, res=150)
par(mar=c(4,4.2,5.4,1))
plot(ext(r), col=NA, xlab="Longitud (°)", ylab="Latitud (°)", main="")
plot(ifel(mE3==33,1,NA), col="#cfe8ff", add=TRUE, legend=FALSE)   # agua 2024
plot(ifel(mE3==5, 1,NA), col="#0a3f22", add=TRUE, legend=FALSE)   # manglar 2024
plot(ifel(gw,     1,NA), col="#ff2e2e", add=TRUE, legend=FALSE)   # ganancia desde agua
plot(aoi, border="#122ec8", lwd=2.4, add=TRUE)
plot(san, border="#f28a00", lwd=2.4, add=TRUE)
title(main="¿Dónde apareció el manglar nuevo? Casi todo fuera del ANP",
      line=2.7, cex.main=1.3)
mtext("Rojo = lo que en 1985-87 era agua y hoy (2022-24) es manglar (acreción natural)",
      side=3, line=1.0, cex=0.86, col="gray30")

sbar(10, xy="bottomleft", type="bar", divs=2, below="km", cex=0.85, halo=TRUE)
north(xy="topright", type=2, cex=0.9)

# anotación 1: la nube roja está fuera del ANP
arrows(-80.515,-3.437, -80.475,-3.487, length=0.10, lwd=2, col="gray20")
text(-80.55,-3.417, sprintf("Acreción del delta\n%d%% del manglar nuevo (%.0f ha)\nFUERA del ANP",
     pct_out, ha_out), adj=c(0,1), cex=0.9, font=2, col="#c0392b")

# anotación 2: dentro del ANP casi no hay ganancia nueva
arrows(-80.325,-3.508, -80.305,-3.452, length=0.10, lwd=2, col="gray20")
text(-80.355,-3.520, "Dentro del ANP:\ncasi sin ganancia nueva",
     adj=c(0,1), cex=0.9, font=2, col="#1d5aa8")

legend("bottomright", inset=c(0.02,0.05), bg="white", box.col="gray75", cex=0.88,
  legend=c("Manglar nuevo desde agua (ganancia)","Manglar 2024","Agua 2024",
           "AOI (SNLMT + ZA)","Núcleo (Santuario)"),
  fill=c("#ff2e2e","#0a3f22","#cfe8ff", NA, NA),
  border=c("gray30","gray30","gray30", NA, NA),
  lty=c(NA,NA,NA,1,1), col=c(NA,NA,NA,"#122ec8","#f28a00"), lwd=c(NA,NA,NA,2.4,2.4))
dev.off(); cat("[OK]", out, "\n")
