# ==============================================================================
# SCRIPT:   inventario_dominio.R   [Fase 1 — exploratorio]
# OBJETIVO: ¿Qué hay en el dominio ampliado según MapBiomas? Área por clase
#           (1985 vs 2024) + mapa de cobertura 2024.
# OUTPUT:   08_OUTPUTS/inventario_clases_dominio.csv · 09_FIGURES/cobertura_2024_dominio.png
# ==============================================================================
source("00_paths.R")
suppressPackageStartupMessages(library(terra))

r <- rast(file.path(PROJECT_DIR, "03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y", 1985:2024)

leg <- data.frame(
  code=c(3,4,5,6,9,11,12,13,15,18,21,23,24,25,27,29,30,31,32,33,34,35,40,61,66,68,70,72),
  name=c("Bosque","Bosque seco","Manglar","Bosque inundable","Plantación forestal",
         "Zona pantanosa","Pastizal/herbazal","Otra form. no boscosa","Pasto","Agricultura",
         "Mosaico agropecuario","Playa","Infraestructura urbana","Otra área sin veg.","No observado",
         "Afloramiento rocoso","Minería","Acuicultura (langostineras)","Salina costera",
         "Río/lago/océano","Glaciar","Palma aceitera","Arroz","Salar","Matorral",
         "Otra área nat. sin veg.","Loma costera","Otros cultivos"),
  col=c("#1f8d49","#7dc975","#04381d","#007785","#7a5900","#519799","#d6bc74","#d89f5c","#edde8e",
        "#ffefc3","#f5e7a1","#ffa07a","#af2a2a","#db4d4f","#ffffff","#ff8c00","#9c0027","#6a0dad",
        "#fc8114","#2c7fff","#93dfe6","#9065d0","#f54ca9","#f5d5b8","#b8af4f","#e6ccb3","#cccc66",
        "#f5c2a5"), stringsAsFactors=FALSE)

inv <- function(yr){
  b <- r[[paste0("y",yr)]]
  z <- zonal(cellSize(b, unit="ha"), b, "sum", na.rm=TRUE)
  names(z) <- c("code","ha"); z
}
i85 <- inv(1985); i24 <- inv(2024)
tab <- merge(leg, merge(i85, i24, by="code", all=TRUE, suffixes=c("_1985","_2024")), by="code", all.y=TRUE)
tab$ha_1985 <- round(tab$ha_1985,1); tab$ha_2024 <- round(tab$ha_2024,1)
tab$delta <- round(tab$ha_2024 - tab$ha_1985, 1)
tab <- tab[order(-tab$ha_2024),]
write.csv(tab[,c("code","name","ha_1985","ha_2024","delta")],
          file.path(OUT_DIR,"inventario_clases_dominio.csv"), row.names=FALSE)
cat("=== Qué hay en el dominio según MapBiomas (ha) ===\n")
print(tab[,c("code","name","ha_1985","ha_2024","delta")], row.names=FALSE)

# --- Mapa de cobertura 2024 ---------------------------------------------------
b <- r[["y2024"]]
u <- sort(unique(values(b, na.rm=TRUE)))
lu <- leg[match(u, leg$code),]
bb <- b; levels(bb) <- data.frame(value=u, class=lu$name)
out <- file.path(FIG_DIR,"cobertura_2024_dominio.png")
png(out, width=1600, height=1200, res=150); par(mar=c(4,4,3,1))
plot(bb, col=lu$col, plg=list(cex=0.7, x="bottomleft"),
     main="MapBiomas 2024 — cobertura y uso del suelo en el dominio")
dev.off()
cat("\n[OK] mapa:", out, "\n")
