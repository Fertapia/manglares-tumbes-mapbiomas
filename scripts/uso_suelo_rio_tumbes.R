# ==============================================================================
# SCRIPT:   uso_suelo_rio_tumbes.R   [Fase 1 — Eje 6, hipótesis sedimento/erosión]
# PREGUNTA: ¿El uso de suelo A LO LARGO del Río Tumbes cambió durante el estudio,
#           en franjas de 500 m / 1 / 2 / 5 km? En particular, ¿se expandió la
#           AGRICULTURA (mosaico + arroz), que podría elevar la erosión y explicar
#           la acreción del delta?
# LÍMITE HONESTO: el raster MapBiomas está recortado a la franja costera; solo
#           ~47 de los 149 km del río caen dentro. La cuenca ALTA (erosión) queda
#           FUERA. Esto describe el tramo bajo/costero, no prueba erosión aguas arriba.
# OUTPUT:   08_OUTPUTS/uso_suelo_rio_buffers.csv · 09_FIGURES/uso_suelo_rio_buffers.png
# ==============================================================================
source("00_paths.R"); source("categorias_mapbiomas.R")
suppressPackageStartupMessages(library(terra))
DR <- file.path(PROJECT_DIR,"03_DATA_RAW")
r  <- rast(file.path(DR,"MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y",1985:2024)
riv <- vect(file.path(DR,"hydrorivers_tumbes.geojson"))

# --- Atributos estáticos del río (contexto erosión/sedimento) -----------------
at <- as.data.frame(riv)
cat("=== Río Tumbes — atributos HydroSHEDS (contexto, estáticos) ===\n")
for(f in c("DIS_AV_CMS","ERO_YLD_TO","SED","UPLAND_SKM")) if(f %in% names(at))
  cat(sprintf("  %-11s  máx=%.1f  medio=%.1f\n", f, max(at[[f]],na.rm=TRUE), mean(at[[f]],na.rm=TRUE)))

# --- Buffers métricos (UTM 17S), acumulados, recortados al raster -------------
rivU <- project(riv, "EPSG:32717")
dists <- c(500,1000,2000,5000); dlab <- c("≤500 m","≤1 km","≤2 km","≤5 km")
bufs  <- lapply(dists, function(d) project(aggregate(buffer(rivU, d)), crs(r)))

# --- Épocas modales -----------------------------------------------------------
mod <- function(yy) modal(r[[paste0("y",yy)]])
E <- list(E0=mod(1985:1987), E1=mod(1996:1998), E2=mod(2014:2016), E3=mod(2022:2024))
rcl  <- as.matrix(CAT[,c("code","cat_code")])             # código MapBiomas -> super-cat
recat2 <- function(x) classify(x, rcl, others=NA)
catr <- lapply(E, recat2)                                 # rásters de super-categoría
csz  <- cellSize(r[[1]], unit="ha")

# --- Composición % por buffer × época ----------------------------------------
allcats <- as.integer(names(CAT_LABELS))
COMP <- array(0, dim=c(length(dists), length(E), length(allcats)),
              dimnames=list(dlab, names(E), allcats))
areaHa <- matrix(0, length(dists), length(E), dimnames=list(dlab, names(E)))
for(i in seq_along(dists)){
  bmask <- bufs[[i]]
  for(j in seq_along(E)){
    cc <- mask(catr[[j]], bmask)
    ah <- zonal(csz, cc, "sum", na.rm=TRUE)               # ha por categoría
    tot<- sum(ah[,2]); areaHa[i,j] <- tot
    COMP[i,j, as.character(ah[,1])] <- 100*ah[,2]/tot
  }
}

# --- Guardar CSV largo --------------------------------------------------------
long <- do.call(rbind, lapply(seq_along(dists), function(i) do.call(rbind,
  lapply(seq_along(E), function(j) data.frame(buffer=dlab[i], epoca=names(E)[j],
    categoria=CAT_LABELS[as.character(allcats)], pct=round(COMP[i,j,],2))))))
write.csv(long, file.path(OUT_DIR,"uso_suelo_rio_buffers.csv"), row.names=FALSE)

cat("\n=== AGRICULTURA (% del buffer) por franja y época ===\n")
agr <- sapply(names(E), function(j) COMP[, j, "3"]); print(round(agr,1))
cat("\n=== MANGLAR (%), para referencia ===\n"); print(round(sapply(names(E), function(j) COMP[,j,"1"]),1))
cat("\n=== área de cada buffer (ha) ===\n"); print(round(areaHa,0))

# --- Figura: 4 paneles (buffers) × barras apiladas E0-E3 ----------------------
ord <- c("6","1","9","8","5","3","2","4","7","10")        # orden de apilado (base->tope)
ord <- ord[ord %in% names(which(apply(COMP,3,max)>0.3))]  # solo categorías presentes
cols<- CAT_COLS[ord]; labs<- CAT_LABELS[ord]
out <- file.path(FIG_DIR,"uso_suelo_rio_buffers.png")
png(out, width=1820, height=1160, res=140)
par(mfrow=c(2,2), mar=c(3.2,4.3,3.4,1), oma=c(3.2,0,2.0,0), mgp=c(2.6,0.7,0))
for(i in seq_along(dists)){
  M <- t(COMP[i,, ord]); rownames(M)<-ord
  barplot(M, col=cols, border="white", names.arg=names(E), ylim=c(0,100),
          ylab="% del uso de suelo", main=sprintf("Franja %s del río  ·  %.0f ha", dlab[i], areaHa[i,1]))
  ag <- COMP[i,,"3"]
  text(seq_along(E)*1.2-0.5, 101, sprintf("agr %.0f%%", ag), xpd=NA, cex=0.72, col="#b3007a", font=2)
}
mtext("Uso de suelo a lo largo del Río Tumbes (tramo costero), por franja de distancia y época",
      side=3, outer=TRUE, line=0.3, cex=1.02, font=2)
par(fig=c(0,1,0,1), oma=c(0,0,0,0), mar=c(0,0,0,0), new=TRUE); plot.new()
legend("bottom", legend=labs, fill=cols, border="white", horiz=TRUE, bty="n", cex=0.82, inset=0.005)
dev.off(); cat("\n[OK] figura:", out, "\n")
