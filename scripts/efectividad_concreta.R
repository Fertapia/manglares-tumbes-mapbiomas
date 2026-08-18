# ==============================================================================
# SCRIPT:   efectividad_concreta.R   [Fase 1 — Eje 3, apoyo comunicacional]
# OBJETIVO: La efectividad de la protección, tangible: del manglar que en 1985-87
#           estaba JUNTO a una langostinera (misma exposición), ¿qué fracción
#           había desaparecido en 2022-24, por zona? Es el matching hecho intuición.
# OUTPUT:   consola (cifras citadas en el walkthrough).
# ==============================================================================
source("00_paths.R"); suppressPackageStartupMessages(library(terra))
r <- rast(file.path(PROJECT_DIR,"03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y",1985:2024)
zona <- rast(file.path(OUT_DIR,"zonas_manglar.tif")); levels(zona)<-NULL
mod <- function(yy) modal(r[[paste0("y",yy)]])
mE0 <- mod(1985:1987); mE3 <- mod(2022:2024)
orig <- mE0==5; lost <- orig & (mE3!=5) & !is.na(mE3)
csz  <- cellSize(r[[1]], unit="ha"); znm <- c("nucleo","ZA","fuera")
d_lang <- distance(ifel(mE0==31,1,NA))            # dist. a langostinera existente en 1985-87

zv<-values(zona)[,1]; ov<-values(orig)[,1]; lv<-values(lost)[,1]
dv<-values(d_lang)[,1]; av<-values(csz)[,1]
resumen <- function(sel, etq){ cat(sprintf("\n=== %s ===\n", etq))
  for (z in 1:3){ b <- which(ov==1 & zv==z & sel & !is.na(dv))
    nb<-length(b); nl<-sum(lv[b]==1,na.rm=TRUE)
    cat(sprintf("  %-7s base=%5d px (%6.1f ha) | perdió=%5d px | %%perdido=%4.1f%%\n",
        znm[z], nb, sum(av[b]), nl, 100*nl/nb)) } }
resumen(dv<=250, "JUNTO a langostinera (<=250 m)")
resumen(dv<=500, "CERCA de langostinera (<=500 m)")
resumen(dv>1000, "LEJOS de langostinera (>1000 m) [contraste]")

# --- Figura 6 (reemplaza panel temporal por igual-exposición) ------------------
pctz <- function(sel,z){ b<-which(ov==1 & zv==z & sel & !is.na(dv)); 100*sum(lv[b]==1,na.rm=TRUE)/length(b) }
bands <- list("≤250 m\n(junto)"=(dv<=250), "≤500 m\n(cerca)"=(dv>500 & FALSE | dv<=500), ">1000 m\n(lejos)"=(dv>1000))
M <- sapply(bands, function(s) c(pctz(s,1),pctz(s,2),pctz(s,3))); rownames(M)<-c("núcleo","ZA","fuera")
mt <- read.csv(file.path(OUT_DIR,"efectividad_matching.csv"))
png(file.path(FIG_DIR,"efectividad.png"), width=1850, height=820, res=150)
par(mfrow=c(1,2), mar=c(4.5,4.5,4,1)); zc<-c("#1f8a3b","#e07e22","#c0392b")
bp<-barplot(M, beside=TRUE, col=zc, border=NA, ylim=c(0,45),
   ylab="% del manglar que desapareció (1985-87 → 2024)",
   main="(a) A igual cercanía a langostineras,\n¿cuánto manglar desapareció? — por zona")
text(bp, M+1.6, labels=sprintf("%.0f",M), cex=0.72, col="gray20")
legend("topleft", c("núcleo","ZA","fuera"), fill=zc, border=NA, bty="n", cex=0.95)
par(mar=c(4.5,4.5,4,1))
mB<-rbind(mt$dif_cruda,mt$dif_emparejada)      # filas: cruda/emparejada · cols: ZA/núcleo
vals<-as.vector(mB)                            # intercalado por barra: coincide con bp2
bp2<-barplot(mB, beside=TRUE, ylim=c(-57,4),
   names.arg=paste(mt$trt,"vs",mt$ctl), col=c("gray70","#2c7fbf"), border=NA,
   ylab="Conversión evitada vs fuera (%)",
   main="(b) Efecto de protección\n(comparación cruda vs emparejada)")
abline(h=0); text(as.vector(bp2), vals-2.2, labels=sprintf("%.1f",vals), cex=0.74, col="gray15")
legend("bottomleft", c("cruda (sin igualar)","emparejada (igual exposición, CEM)"),
       fill=c("gray70","#2c7fbf"), border=NA, bty="n", cex=0.85)
dev.off(); cat("\n[OK] Figura 6 ->", file.path(FIG_DIR,"efectividad.png"), "\n")
