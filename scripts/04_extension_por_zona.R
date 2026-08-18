# ==============================================================================
# SCRIPT:   04_extension_por_zona.R   [Fase 1 — Paso 3]
# OBJETIVO: Serie anual de extensión de MANGLAR (clase 5) por zona 1985–2024.
#           ¿El límite del ANP defendió el ÁREA del manglar? (mitad "extensión").
# INPUT:    mapbiomas_c3_manglar_tumbes_1985-2024.tif · 08_OUTPUTS/zonas_manglar.tif
# OUTPUT:   08_OUTPUTS/extension_manglar_por_zona_1985-2024.csv
#           09_FIGURES/serie_extension_zonas.png
# ==============================================================================
source("00_paths.R")
suppressPackageStartupMessages(library(terra))

r <- rast(file.path(PROJECT_DIR, "03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y", 1985:2024)
zona <- rast(file.path(OUT_DIR, "zonas_manglar.tif"))
csz  <- cellSize(r[[1]], unit="ha")

# --- Área de manglar (clase 5) por zona, cada año -----------------------------
mha  <- zonal((r==5)*csz, zona, "sum", na.rm=TRUE)          # 3 zonas x 40 años
vals <- as.matrix(mha[,-1]); rownames(vals) <- as.character(mha$zona)
wide <- data.frame(year=1985:2024, round(t(vals[c("nucleo","ZA","fuera"),]),1))
names(wide) <- c("year","nucleo","ZA","fuera")
wide$AOI   <- round(wide$nucleo + wide$ZA, 1)      # dentro del ANP
wide$total <- round(wide$nucleo + wide$ZA + wide$fuera, 1)
write.csv(wide, file.path(OUT_DIR, "extension_manglar_por_zona_1985-2024.csv"), row.names=FALSE)

# --- Resumen 1985 vs 2024 -----------------------------------------------------
f <- wide[wide$year==1985,]; l <- wide[wide$year==2024,]
cat("=== Extensión de manglar (ha): 1985 -> 2024 ===\n")
for (z in c("nucleo","ZA","fuera","AOI","total")) {
  d <- l[[z]]-f[[z]]; cat(sprintf("  %-7s %8.1f -> %8.1f   (%+7.1f ha, %+5.1f%%)\n",
      z, f[[z]], l[[z]], d, 100*d/f[[z]]))
}
cat(sprintf("\nQC 2024: dentro del ANP (AOI) = %.0f ha (T5 persist75 AOI ~2858) | ",l$AOI))
cat(sprintf("núcleo = %.0f ha (T5 ~1774)\n", l$nucleo))

# --- Figura: serie por zona con hitos ----------------------------------------
out <- file.path(FIG_DIR, "serie_extension_zonas.png")
png(out, width=1600, height=1050, res=150); par(mar=c(4,4,3,1))
cols <- c(nucleo="#1f8a3b", ZA="#e07e22", fuera="#c0392b")
ylim <- c(0, max(wide[,c("nucleo","ZA","fuera")]) * 1.05)
plot(NA, xlim=c(1985,2024), ylim=ylim, xlab="Año", ylab="Manglar (ha)",
     main="Extensión de manglar por zona · dominio ampliado (MapBiomas C3)")
hitos <- c(1988,1997,2016); labs <- c("Creación SNLMT","Ramsar","R. Biósfera")
abline(v=hitos, col="gray70", lty=3)
text(hitos, ylim[2], labs, srt=90, adj=c(1,-0.2), col="gray45", cex=0.7)
for (z in names(cols)) lines(wide$year, wide[[z]], col=cols[z], lwd=2.4)
legend("bottomleft", bg="white", lwd=2.4, col=cols, cex=0.95,
       legend=sprintf("%s: %.0f → %.0f ha (%+.0f%%)", names(cols),
                      as.numeric(f[names(cols)]), as.numeric(l[names(cols)]),
                      100*(as.numeric(l[names(cols)])-as.numeric(f[names(cols)]))/as.numeric(f[names(cols)])))
dev.off(); cat("[OK] figura:", out, "\n")
