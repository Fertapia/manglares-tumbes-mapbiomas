# ==============================================================================
# SCRIPT:   10_conversion_reciente.R  [ETAPA 1 del plan de inclusión Alerta]
# OBJETIVO: ¿Sigue habiendo conversión de manglar RECIENTE (E2 2014-16 -> E3
#           2022-24) y en qué zona? Compuerta para decidir si vale traer Alerta.
#           Reporta (R2 del audit): (a) manglar->langostinera (5->31) Y
#           (b) pérdida total de manglar (5->cualquiera), + desglose de destino.
#           Matiz (R1): la ventana es ~decenal (2014-24), NO "2021+"; se mira la
#           serie anual para ubicar el timing dentro de la ventana.
# OUTPUT:   08_OUTPUTS/conversion_reciente_2014-24.csv
# ==============================================================================
source("00_paths.R"); source("categorias_mapbiomas.R")
suppressPackageStartupMessages(library(terra))
DR <- file.path(PROJECT_DIR,"03_DATA_RAW")
r <- rast(file.path(DR,"MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y",1985:2024)
zona <- rast(file.path(OUT_DIR,"zonas_manglar.tif")); zonn<-zona; levels(zonn)<-NULL
csz  <- cellSize(r[[1]],unit="ha"); znm<-c("nucleo","ZA","fuera")
mod<-function(yy) modal(r[[paste0("y",yy)]])
mE2<-mod(2014:2016); mE3<-mod(2022:2024)
orig2 <- mE2==5
za <- function(m) zonal(csz*m, zonn, "sum", na.rm=TRUE)[,2]

base   <- za(orig2)
to_lang<- za(orig2 & (mE3==31))
loss   <- za(orig2 & (mE3!=5) & !is.na(mE3))
tab <- data.frame(zona=znm, base_E2_ha=round(base),
                  a_langostinera_ha=round(to_lang), a_langostinera_pct=round(100*to_lang/base,1),
                  perdida_total_ha=round(loss),     perdida_total_pct=round(100*loss/base,1))
tab <- rbind(tab, data.frame(zona="DOMINIO", base_E2_ha=round(sum(base)),
   a_langostinera_ha=round(sum(to_lang)), a_langostinera_pct=round(100*sum(to_lang)/sum(base),1),
   perdida_total_ha=round(sum(loss)),     perdida_total_pct=round(100*sum(loss)/sum(base),1)))
write.csv(tab, file.path(OUT_DIR,"conversion_reciente_2014-24.csv"), row.names=FALSE)
cat("=== ETAPA 1 · Conversión reciente E2(2014-16) -> E3(2022-24) por zona ===\n"); print(tab, row.names=FALSE)

# --- Desglose de destino de la PÉRDIDA reciente (dominio) ----------------------
catE3 <- classify(mE3, as.matrix(CAT[,c("code","cat_code")]), others=NA)
lostm <- orig2 & (mE3!=5) & !is.na(mE3)
cat("\n--- ¿A qué se convirtió el manglar perdido (dominio, ha) ? ---\n")
ccs <- sort(unique(na.omit(CAT$cat_code)))
dest <- sapply(ccs, function(cc) round(global(csz*(lostm & catE3==cc), "sum", na.rm=TRUE)[1,1]))
names(dest) <- sapply(ccs, function(cc) CAT$categoria[match(cc, CAT$cat_code)])
print(dest[dest>0])

# --- Timing dentro de la ventana: serie anual de manglar 2014-2024 ------------
cat("\n--- Serie anual de manglar (ha) 2014-2024, ¿la caída es temprana o tardía? ---\n")
S <- zonal((r[[paste0("y",2014:2024)]]==5)*csz, zonn, "sum", na.rm=TRUE)
S <- as.matrix(S[,-1]); rownames(S)<-znm; colnames(S)<-2014:2024
print(round(rbind(S, DOMINIO=colSums(S))))
