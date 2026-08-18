# ==============================================================================
# SCRIPT:   06_perdida_recuperacion.R   [Fase 1 — Paso 5]
# OBJETIVO: Descomponer el cambio de manglar E0(1985-87)->E3(2022-24) en
#           PÉRDIDA bruta (manglar->no manglar) y GANANCIA (no manglar->manglar),
#           por zona, y la FUENTE del manglar nuevo (¿de qué salió?).
# NOTA:     Los módulos "Pérdida" y "Vegetación secundaria" de MapBiomas están
#           "en construcción" (sin asset) -> se DERIVA de las bandas (clase modal).
# INPUT:    mapbiomas_c3_manglar_tumbes_1985-2024.tif · zonas_manglar.tif · categorias_mapbiomas.R
# OUTPUT:   08_OUTPUTS/perdida_recuperacion_por_zona.csv · 09_FIGURES/perdida_recuperacion.png
# ==============================================================================
source("00_paths.R"); source("categorias_mapbiomas.R")
suppressPackageStartupMessages(library(terra))

r <- rast(file.path(PROJECT_DIR, "03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y", 1985:2024)
zona <- rast(file.path(OUT_DIR, "zonas_manglar.tif")); zonn <- zona; levels(zonn) <- NULL
csz  <- cellSize(r[[1]], unit="ha"); znm <- c("nucleo","ZA","fuera"); AÑOS <- 2023-1986

mod <- function(yy) modal(r[[paste0("y", yy)]])
mE0 <- mod(1985:1987); mE3 <- mod(2022:2024)

stay <- (mE0==5) & (mE3==5)
loss <- (mE0==5) & (mE3!=5) & !is.na(mE3)
gain <- !is.na(mE0) & (mE0!=5) & (mE3==5)
za <- function(x) { v <- zonal(csz*x, zonn, "sum", na.rm=TRUE); v[,2] }

tab <- data.frame(zona=znm,
  base_E0     = round(za((mE0==5)&!is.na(mE0)),1),
  permanece   = round(za(stay),1),
  perdida     = round(za(loss),1),
  ganancia    = round(za(gain),1))
tab$final_E3  <- round(tab$permanece + tab$ganancia,1)
tab$neto      <- round(tab$ganancia - tab$perdida,1)
tab$perdida_ha_ano  <- round(tab$perdida/AÑOS,1)
tab$ganancia_ha_ano <- round(tab$ganancia/AÑOS,1)
write.csv(tab, file.path(OUT_DIR,"perdida_recuperacion_por_zona.csv"), row.names=FALSE)
cat("=== Pérdida vs recuperación de manglar E0(1985-87) -> E3(2022-24) ===\n"); print(tab, row.names=FALSE)
cat(sprintf("\nDominio: pérdida bruta %.0f ha | ganancia %.0f ha | neto %+.0f ha\n",
    sum(tab$perdida), sum(tab$ganancia), sum(tab$neto)))

# --- ¿De qué salió el manglar NUEVO? (categoría en E0 de los píxeles 'gain') ---
srccat <- classify(mE0, as.matrix(CAT[,c("code","cat_code")]), others=NA)
src <- zonal(csz*gain, srccat, "sum", na.rm=TRUE); names(src) <- c("cat_code","ha")
src$categoria <- CAT_LABELS[as.character(src$cat_code)]; src$ha <- round(src$ha,1)
src <- src[order(-src$ha),]
cat("\n=== Fuente del manglar NUEVO (qué era en 1985-87 antes de volverse manglar) ===\n")
print(src[src$ha>0.5, c("categoria","ha")], row.names=FALSE)

# --- Figura -------------------------------------------------------------------
out <- file.path(FIG_DIR,"perdida_recuperacion.png")
png(out, width=1700, height=800, res=150); par(mfrow=c(1,2))
par(mar=c(4,4,3,1))
M <- t(as.matrix(tab[,c("perdida","ganancia")])); colnames(M) <- tab$zona
barplot(M, beside=TRUE, col=c("#c0392b","#1f8a3b"), ylab="ha (E0->E3)",
        main="Pérdida vs recuperación por zona")
legend("topleft", c("Pérdida (manglar->otro)","Ganancia (otro->manglar)"),
       fill=c("#c0392b","#1f8a3b"), bty="n", cex=0.85)
par(mar=c(4,10,3,1))
s <- src[src$ha>0.5,]; s <- s[order(s$ha),]
barplot(s$ha, horiz=TRUE, names.arg=s$categoria, las=1, col="#1f8a3b",
        xlab="ha", main="¿De qué salió el manglar nuevo?", cex.names=0.85)
dev.off(); cat("\n[OK] figura:", out, "\n")
