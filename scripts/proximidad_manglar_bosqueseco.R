# ==============================================================================
# SCRIPT:   proximidad_manglar_bosqueseco.R   [Fase 1 — exploratorio]
# OBJETIVO: ¿Manglar y bosque seco están cerca / interactúan? Distancia
#           manglar→bosque seco y composición de lo que BORDEA al manglar (2024).
# OUTPUT:   08_OUTPUTS/proximidad_manglar.csv · 09_FIGURES/proximidad_manglar.png
# ==============================================================================
source("00_paths.R")
suppressPackageStartupMessages(library(terra))
r <- rast(file.path(PROJECT_DIR, "03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y", 1985:2024)
b <- r[["y2024"]]
mang <- b==5
tot_m <- global(mang, "sum", na.rm=TRUE)[1,1]

# --- Distancia de cada píxel de manglar al bosque seco más cercano (m) --------
dd <- distance(ifel(b==4, 1, NA))          # lonlat -> metros
v  <- values(mask(dd, ifel(mang,1,NA)), na.rm=TRUE)
cat(sprintf("Distancia manglar -> bosque seco (m): mediana %.0f | p25 %.0f | p75 %.0f | máx %.0f\n",
    median(v), quantile(v,.25), quantile(v,.75), max(v)))
thr <- c(60,100,250,500,1000)
pct <- sapply(thr, function(t) round(100*mean(v<=t),1))
for (i in seq_along(thr)) cat(sprintf("  <= %4d m: %5.1f%% del manglar\n", thr[i], pct[i]))

# --- ¿Qué bordea al manglar? (adyacencia queen 3x3, 2024) --------------------
adj <- function(code){ a <- focal(b==code, w=3, fun="sum", na.rm=TRUE) > 0
                       global(mang & a, "sum", na.rm=TRUE)[1,1] }
cls <- c("Bosque seco"=4,"Acuicultura (langostineras)"=31,"Río/lago/océano"=33,
         "Arroz"=40,"Mosaico agropecuario"=21,"Matorral"=66,"Salina costera"=32,
         "Otra área sin veg."=25,"Zona pantanosa"=11)
res <- sapply(cls, adj)
tab <- data.frame(clase=names(cls),
                  pct_manglar_adyacente=round(100*res/tot_m,1))
tab <- tab[order(-tab$pct_manglar_adyacente),]
write.csv(tab, file.path(OUT_DIR,"proximidad_manglar.csv"), row.names=FALSE)
cat("\n=== % del manglar (2024) que TOCA cada clase (adyacencia) ===\n"); print(tab, row.names=FALSE)

# --- Figura: histograma de distancia + barras de adyacencia ------------------
out <- file.path(FIG_DIR,"proximidad_manglar.png")
png(out, width=1700, height=800, res=150); par(mfrow=c(1,2), mar=c(4,4,3,1))
hist(v[v<=2000], breaks=40, col="#04381d", border="white",
     main="Distancia manglar → bosque seco", xlab="metros", ylab="píxeles de manglar")
abline(v=median(v), col="orange", lwd=2); text(median(v),par("usr")[4]*0.9,
     sprintf(" mediana %.0f m", median(v)), col="orange", pos=4)
par(mar=c(4,11,3,1))
barplot(rev(tab$pct_manglar_adyacente), horiz=TRUE, names.arg=rev(tab$clase), las=1,
        col="#6a0dad", xlab="% del manglar que lo toca", main="¿Qué bordea al manglar?", cex.names=0.8)
dev.off(); cat("\n[OK]", out, "\n")
