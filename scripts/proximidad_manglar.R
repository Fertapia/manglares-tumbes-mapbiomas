# ==============================================================================
# SCRIPT:   proximidad_manglar.R   [Fase 1 — Eje 2, contexto de borde]
# OBJETIVO: ¿Qué tan cerca está la PRESIÓN del manglar? (a) distancia de cada
#           píxel de manglar a la langostinera (acuicultura=31) más cercana;
#           (b) composición de lo que BORDEA al manglar (2024). Reemplaza la
#           versión previa (distancia a bosque seco), que no era pertinente a la
#           narrativa de gobernanza.
# OUTPUT:   08_OUTPUTS/proximidad_manglar.csv · 09_FIGURES/proximidad_manglar.png
# ==============================================================================
source("00_paths.R")
suppressPackageStartupMessages(library(terra))
r <- rast(file.path(PROJECT_DIR, "03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y", 1985:2024)
b <- r[["y2024"]]; mang <- b==5
tot_m <- global(mang, "sum", na.rm=TRUE)[1,1]

# --- Distancia de cada píxel de manglar a la langostinera (31) más cercana -----
dd <- distance(ifel(b==31, 1, NA))                 # lonlat -> metros
v  <- values(mask(dd, ifel(mang,1,NA)), na.rm=TRUE); med <- median(v)
cat(sprintf("Dist. manglar -> langostinera (m): mediana %.0f | p25 %.0f | p75 %.0f\n",
    med, quantile(v,.25), quantile(v,.75)))
for (t in c(100,250,500,1000)) cat(sprintf("  <= %4d m: %5.1f%% del manglar\n", t, 100*mean(v<=t)))

# --- ¿Qué bordea al manglar? (adyacencia 3x3, 2024) ----------------------------
adj <- function(code){ a <- focal(b==code, w=3, fun="sum", na.rm=TRUE) > 0
                       global(mang & a, "sum", na.rm=TRUE)[1,1] }
cls <- c("Río/lago/océano"=33,"Acuicultura (langostineras)"=31,"Mosaico agropecuario"=21,
         "Zona pantanosa"=11,"Otra área sin veg."=25,"Arroz"=40,"Matorral"=66,"Salina costera"=32)
res <- sapply(cls, adj)
tab <- data.frame(clase=names(cls), pct_manglar_adyacente=round(100*res/tot_m,1))
# Agricultura = UNIÓN mosaico agropecuario (21) + arroz (40), sin doble-contar
agr <- focal((b==21)|(b==40), w=3, fun="sum", na.rm=TRUE) > 0
agr_pct <- round(100*global(mang & agr, "sum", na.rm=TRUE)[1,1]/tot_m, 1)
tab <- rbind(tab, data.frame(clase="Agricultura (mosaico + arroz)", pct_manglar_adyacente=agr_pct))
tab <- tab[order(-tab$pct_manglar_adyacente),]
write.csv(tab, file.path(OUT_DIR,"proximidad_manglar.csv"), row.names=FALSE)
cat("\n=== % del manglar (2024) que TOCA cada clase (adyacencia) ===\n"); print(tab, row.names=FALSE)

# --- Figura --------------------------------------------------------------------
out <- file.path(FIG_DIR,"proximidad_manglar.png")
png(out, width=1750, height=820, res=150); par(mfrow=c(1,2), mar=c(4.5,4.5,3.5,1))
hist(v[v<=2000], breaks=40, col="#6a0dad", border="white",
     main="Distancia del manglar a la\nlangostinera más cercana", xlab="metros",
     ylab="píxeles de manglar")
abline(v=med, col="#ff7f0e", lwd=2.5)
text(med, par("usr")[4]*0.92, sprintf(" mediana %.0f m", med), col="#d9660a", pos=4, font=2)
par(mar=c(4.5,11.5,3.5,1))
cols <- ifelse(grepl("Agricultura", tab$clase), "#e07e22", "#6a0dad")
barplot(rev(tab$pct_manglar_adyacente), horiz=TRUE, names.arg=rev(tab$clase), las=1, col=rev(cols),
        border=NA, xlab="% del manglar que lo toca", main="¿Qué bordea al manglar? (2024)", cex.names=0.8)
legend("bottomright", bty="n", cex=0.78, fill=c("#6a0dad","#e07e22"), border=NA,
       legend=c("clase individual","agricultura (mosaico + arroz)"))
dev.off(); cat("\n[OK]", out, "\n")
