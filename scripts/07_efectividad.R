# ==============================================================================
# SCRIPT:   07_efectividad.R   [Fase 1 — Paso 6 · efectividad del ANP]
# OBJETIVO: ¿La protección se ASOCIA con menor conversión manglar->antrópico?
#           (a) DESGLOSE TEMPORAL: tasa de conversión por zona en E1/E2/E3.
#           (b) MATCHING (CEM): comparar zonas controlando covariables de aptitud
#               y posición fluvial (dist. a langostinera E0, a canal, a desembocadura).
#           Encuadre: ASOCIACIÓN, no causa. + placebo pre-1988 + refutación.
# INPUT:    mapbiomas...tif · zonas_manglar.tif · hydrorivers_tumbes.geojson · categorias
# OUTPUT:   08_OUTPUTS/efectividad_temporal.csv · efectividad_matching.csv
#           09_FIGURES/efectividad.png
# ==============================================================================
source("00_paths.R"); source("categorias_mapbiomas.R")
suppressPackageStartupMessages(library(terra))
DR <- file.path(PROJECT_DIR,"03_DATA_RAW")
r <- rast(file.path(DR,"MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y",1985:2024)
zona <- rast(file.path(OUT_DIR,"zonas_manglar.tif")); zonn<-zona; levels(zonn)<-NULL
csz  <- cellSize(r[[1]],unit="ha"); znm<-c("nucleo","ZA","fuera")

mod<-function(yy) modal(r[[paste0("y",yy)]])
mE0<-mod(1985:1987); mE1<-mod(1996:1998); mE2<-mod(2014:2016); mE3<-mod(2022:2024)
orig <- mE0==5
recatf<-function(x) classify(x, as.matrix(CAT[,c("code","cat_code")]), others=NA)
anth <- function(m){ c<-recatf(m); (c==2)|(c==3)|(c==4) }          # acui+agri+urbano
a1<-anth(mE1); a2<-anth(mE2); a3<-anth(mE3)

# --- (a) DESGLOSE TEMPORAL: % del manglar base convertido a antrópico, acum. ---
den <- zonal(csz*orig, zonn, "sum", na.rm=TRUE)[,2]
rate <- function(a) round(100*zonal(csz*(orig&a), zonn, "sum", na.rm=TRUE)[,2]/den,1)
temp <- data.frame(zona=znm, base_ha=round(den),
                   E1_1996_98=rate(a1), E2_2014_16=rate(a2), E3_2022_24=rate(a3))
write.csv(temp, file.path(OUT_DIR,"efectividad_temporal.csv"), row.names=FALSE)
cat("=== (a) Conversión manglar->antrópico acumulada por zona (% de la base) ===\n"); print(temp, row.names=FALSE)

# --- Covariables (rásters de distancia, m) ------------------------------------
d_lang <- distance(ifel(mE0==31,1,NA))                    # a langostinera preexistente (E0)
d_can  <- distance(ifel(mE0==33,1,NA))                    # a canal/agua (E0)
riv  <- vect(file.path(DR,"hydrorivers_tumbes.geojson"))
rivr <- rasterize(crop(riv, ext(r)), r[[1]], field=1)     # Río Tumbes dentro del dominio
cat(sprintf("\nCeldas de Río Tumbes en el dominio: %d\n", global(!is.na(rivr),"sum",na.rm=TRUE)[1,1]))
d_des <- distance(rivr)                                    # dist. al Río Tumbes ~ gradiente fluvial (proxy desembocadura)

# --- (b) MATCHING: extraer píxeles de manglar base ----------------------------
idx <- which(values(orig)==1)
df <- data.frame(zone=values(zonn)[idx], conv=as.integer(values(a3)[idx]),
                 dl=values(d_lang)[idx], dc=values(d_can)[idx], dd=values(d_des)[idx])
df <- df[complete.cases(df),]
q4 <- function(x) cut(x, breaks=unique(quantile(x,0:4/4)), include.lowest=TRUE)
df$s <- interaction(q4(df$dl), q4(df$dc), q4(df$dd), drop=TRUE)   # estrato CEM

cem <- function(trt, ctl){       # tasa emparejada trt vs ctl (ATT sobre estratos comunes)
  d <- df[df$zone %in% c(trt,ctl),]
  ag <- aggregate(conv~s+zone, d, function(v) c(m=mean(v), n=length(v)))
  M <- do.call(data.frame, ag); names(M)<-c("s","zone","rate","n")
  w <- reshape(M, idvar="s", timevar="zone", direction="wide")
  w <- w[complete.cases(w),]                          # estratos con ambos grupos
  wt <- w[[paste0("n.",trt)]]                          # peso = nº de tratados
  data.frame(
    trt=znm[trt], ctl=znm[ctl],
    cruda_trt = round(100*mean(df$conv[df$zone==trt]),1),
    cruda_ctl = round(100*mean(df$conv[df$zone==ctl]),1),
    emparejada_trt = round(100*weighted.mean(w[[paste0("rate.",trt)]], wt),1),
    emparejada_ctl = round(100*weighted.mean(w[[paste0("rate.",ctl)]], wt),1),
    n_estratos = nrow(w))
}
mt <- rbind(cem(2,3), cem(1,3))     # ZA vs fuera ; nucleo vs fuera
mt$dif_cruda <- mt$cruda_trt-mt$cruda_ctl
mt$dif_emparejada <- mt$emparejada_trt-mt$emparejada_ctl
mt <- mt[,c("trt","ctl","cruda_trt","cruda_ctl","dif_cruda","emparejada_trt","emparejada_ctl","dif_emparejada","n_estratos")]
write.csv(mt, file.path(OUT_DIR,"efectividad_matching.csv"), row.names=FALSE)
cat("\n=== (b) Efectividad con matching (CEM) — conversión a antrópico (%) ===\n"); print(mt, row.names=FALSE)

# --- Placebo pre-1988 (conversión 1985->1988, antes del SNLMT) ----------------
pl <- 100*zonal(csz*((r[["y1985"]]==5)&anth(r[["y1988"]])), zonn,"sum",na.rm=TRUE)[,2]/
      zonal(csz*(r[["y1985"]]==5), zonn,"sum",na.rm=TRUE)[,2]
cat(sprintf("\nPlacebo pre-1988 (conv. 1985->1988, %%): nucleo %.2f | ZA %.2f | fuera %.2f\n", pl[1],pl[2],pl[3]))

# --- Figura -------------------------------------------------------------------
# La Figura 6 (09_FIGURES/efectividad.png) se genera en efectividad_concreta.R,
# que combina el panel (a) de igual-exposición (bandas de distancia a langostinera
# x zona) con el panel (b) de efecto crudo vs emparejado que lee el CSV de abajo.
# Este script produce los insumos: efectividad_temporal.csv y efectividad_matching.csv.
cat("\n[OK] CSVs de efectividad escritos. La Figura 6 se genera en efectividad_concreta.R\n")
