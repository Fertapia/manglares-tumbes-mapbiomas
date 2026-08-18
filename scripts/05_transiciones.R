# ==============================================================================
# SCRIPT:   05_transiciones.R   [Fase 1 — Paso 4 ★ núcleo del resultado]
# OBJETIVO: ¿A qué se convirtió el manglar y dónde? Matriz de transición
#           CONFIRMADA (clase modal por época) del manglar base (E0) a su destino
#           por categoría (Acuicultura / Agricultura / degradación / …), por zona.
# MÉTODO:   Época = clase modal de 3 años (filtra parpadeo). Cambio confirmado:
#           modal(E0)=manglar Y modal(Ek)=X.
# INPUT:    mapbiomas_c3_manglar_tumbes_1985-2024.tif · zonas_manglar.tif · categorias_mapbiomas.R
# OUTPUT:   08_OUTPUTS/transiciones_manglar_por_zona.csv
#           08_OUTPUTS/transiciones_manglar_a_langostinera.gpkg  (puente a Fase 2/H4)
#           09_FIGURES/destino_manglar_base_por_zona.png
# ==============================================================================
source("00_paths.R"); source("categorias_mapbiomas.R")
suppressPackageStartupMessages(library(terra))

r <- rast(file.path(PROJECT_DIR, "03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y", 1985:2024)
zona <- rast(file.path(OUT_DIR, "zonas_manglar.tif"))
csz  <- cellSize(r[[1]], unit="ha")
znm  <- c("nucleo","ZA","fuera")

mod    <- function(yy) modal(r[[paste0("y", yy)]])          # clase modal de la época
recatf <- function(x)  classify(x, as.matrix(CAT[,c("code","cat_code")]), others=NA)
mE0 <- mod(1985:1987); mE1 <- mod(1996:1998); mE2 <- mod(2014:2016); mE3 <- mod(2022:2024)
orig <- mE0==5                                              # manglar base (confirmado)

# --- Destino (categoría) del manglar base, por zona, para E0->Ek --------------
fate <- function(destmod, etq){
  dc <- recatf(destmod)
  do.call(rbind, lapply(1:3, function(z){
    fa <- zonal(csz, mask(dc, ifel(orig & zona==z, 1, NA)), "sum", na.rm=TRUE)
    names(fa) <- c("cat_code","ha"); data.frame(epoca=etq, zona=znm[z], fa)
  }))
}
tab <- rbind(fate(mE1,"E1_1996-98"), fate(mE3,"E3_2022-24"))
tab$categoria <- CAT_LABELS[as.character(tab$cat_code)]
tab$ha <- round(tab$ha,1)
write.csv(tab[,c("epoca","zona","categoria","ha")],
          file.path(OUT_DIR,"transiciones_manglar_por_zona.csv"), row.names=FALSE)

# --- Resumen: destino del manglar base (E0) al final (E3), por zona -----------
cat("=== Destino del manglar base 1985-87 -> 2022-24, por zona (ha y % de la base) ===\n")
for (z in znm){
  s <- tab[tab$epoca=="E3_2022-24" & tab$zona==z,]
  base <- sum(s$ha); s <- s[order(-s$ha),]
  cat(sprintf("\n[%s]  manglar base = %.0f ha\n", z, base))
  for (i in seq_len(nrow(s)))
    cat(sprintf("   %-22s %7.1f ha  (%5.1f%%)\n", s$categoria[i], s$ha[i], 100*s$ha[i]/base))
}

# --- Q2: contribución langostinera vs agricultura (pérdida bruta E0->E3) ------
cat("\n=== ¿A qué se PERDIÓ el manglar base? (no permanece manglar) por zona ===\n")
loss <- tab[tab$epoca=="E3_2022-24" & tab$categoria!="Manglar",]
for (z in znm){
  s <- loss[loss$zona==z,]
  acu <- sum(s$ha[s$categoria=="Acuicultura"]); agr <- sum(s$ha[s$categoria=="Agricultura"])
  pan <- sum(s$ha[s$categoria=="Pantano/degradacion"]); tot <- sum(s$ha)
  cat(sprintf("  %-7s pérdida %6.1f ha | Acuicultura %6.1f | Agricultura %6.1f | Degradación %6.1f\n",
      z, tot, acu, agr, pan))
}

# --- Desglose interno de Agricultura (destino, E3) ----------------------------
agr_codes <- CAT$code[CAT$categoria=="Agricultura"]
cat("\n=== Desglose destino Agricultura (E3), total dominio ===\n")
dcodes <- ifel(orig, mE3, NA)
for (cd in agr_codes){
  a <- global(ifel(dcodes==cd, csz, 0), "sum", na.rm=TRUE)[1,1]
  if (a>1) cat(sprintf("   %-20s %7.1f ha\n", CAT$nombre[CAT$code==cd], a))
}

# --- Puente a Fase 2: polígonos manglar(E0) -> langostinera(E3) ---------------
lang <- ifel(orig & recatf(mE3)==2, 1, NA)
lv <- as.polygons(lang, dissolve=TRUE)
if (nrow(lv)>0){ lv$clase <- "manglar_a_langostinera"
  writeVector(lv, file.path(OUT_DIR,"transiciones_manglar_a_langostinera.gpkg"), overwrite=TRUE) }
cat(sprintf("\n[OK] .gpkg langostineras (área %.0f ha) -> insumo H4 Fase 2\n",
    global(ifel(!is.na(lang),csz,0),"sum",na.rm=TRUE)[1,1]))

# --- Figura: destino del manglar base por zona (barras apiladas %) ------------
w <- reshape(tab[tab$epoca=="E3_2022-24",c("zona","categoria","ha")],
             idvar="categoria", timevar="zona", direction="wide")
w[is.na(w)] <- 0; rownames(w) <- w$categoria
M <- as.matrix(w[,-1]); colnames(M) <- sub("ha.","",colnames(M))
M <- M[order(-rowSums(M)),]; Mpct <- sweep(M,2,colSums(M),"/")*100
cols <- CAT_COLS[names(CAT_LABELS)[match(rownames(M), CAT_LABELS)]]
out <- file.path(FIG_DIR,"destino_manglar_base_por_zona.png")
png(out, width=1300, height=1000, res=150); par(mar=c(4,4,4,9))
barplot(Mpct[,c("nucleo","ZA","fuera")], col=cols, ylab="% del manglar base (1985-87)",
        main="¿En qué se convirtió el manglar base?\n(destino 2022-24 por zona)")
legend(par("usr")[2]*1.02, par("usr")[4], rownames(M), fill=cols, xpd=TRUE, bty="n", cex=0.8)
dev.off(); cat("[OK] figura:", out, "\n")
