# ==============================================================================
# SCRIPT:   Q4_distancia_langostinera_nucleo.R   [Fase 1 — pregunta emergente]
# OBJETIVO: ¿La ZA mantiene las langostineras lejos del núcleo (Santuario), o
#           están pegadas a su borde? Distancia acuicultura(31)->núcleo, cuánta
#           hay cerca, y acercamiento temporal (1985->2024).
# INPUT:    mapbiomas_c3_manglar_tumbes_1985-2024.tif · zonas_manglar.tif · SNTUMBES.shp
# OUTPUT:   08_OUTPUTS/Q4_distancia_langostinera_nucleo.csv · 09_FIGURES/Q4_langostinera_nucleo.png
# ==============================================================================
source("00_paths.R")
suppressPackageStartupMessages(library(terra))
SHP <- file.path(RAW_DATOS, "SHAPEFILES")

r <- rast(file.path(PROJECT_DIR, "03_DATA_RAW/MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y", 1985:2024)
zona <- rast(file.path(OUT_DIR, "zonas_manglar.tif"))
csz  <- cellSize(r[[1]], unit="ha")
san  <- project(vect(file.path(SHP, "SNTUMBES.shp")), crs(r))

# --- Distancia de cada celda al núcleo (Santuario), en metros -----------------
nuc      <- rasterize(san, r[[1]], field=1)      # 1 dentro del núcleo, NA fuera
dist_nuc <- distance(nuc)                         # 0 en núcleo, m hacia afuera

# --- Acuicultura 2024: distancia al núcleo ------------------------------------
acu24 <- r[["y2024"]]==31
dv <- values(mask(dist_nuc, ifel(acu24,1,NA)), na.rm=TRUE)
cat(sprintf("Acuicultura 2024 -> núcleo (m): MÍN %.0f | p25 %.0f | mediana %.0f | p75 %.0f\n",
    min(dv), quantile(dv,.25), median(dv), quantile(dv,.75)))
for (t in c(100,250,500,1000,2000))
  cat(sprintf("   <= %4d m del núcleo: %5.1f%% de la langostinera (%.0f ha)\n",
      t, 100*mean(dv<=t), sum(csz[acu24 & dist_nuc<=t][,1], na.rm=TRUE)))

# --- ¿Cuánta langostinera por zona? (2024) ------------------------------------
zonn <- zona; levels(zonn) <- NULL             # a códigos 1/2/3 para mapear
az <- zonal(csz*acu24, zonn, "sum", na.rm=TRUE); names(az) <- c("zona","ha")
az$zona <- c("nucleo","ZA","fuera")[az$zona]; az$ha <- round(az$ha,1)
cat("\nLangostinera 2024 por zona (ha):\n"); print(az, row.names=FALSE)
cat(sprintf("  (dentro del núcleo: %.1f ha -> posible incursión o artefacto de borde)\n",
    az$ha[az$zona=="nucleo"]))

# --- Acercamiento temporal: ha de langostinera DENTRO de 1 km del núcleo -------
yrs   <- c(1985,1990,1995,2000,2005,2010,2015,2020,2024)
near1 <- (dist_nuc>0 & dist_nuc<=1000)          # anillo de 1 km fuera del núcleo
hanear <- sapply(yrs, function(y)
  global(((r[[paste0("y",y)]]==31) & near1)*csz, "sum", na.rm=TRUE)[1,1])
tt <- data.frame(anio=yrs, ha_langostinera_1km=round(hanear))
cat("\nLangostinera dentro de 1 km del núcleo, por año (ha):\n"); print(tt, row.names=FALSE)
write.csv(tt, file.path(OUT_DIR,"Q4_distancia_langostinera_nucleo.csv"), row.names=FALSE)

# anillo de 1 km alrededor del núcleo (lo que mide el panel derecho)
ring1 <- project(aggregate(buffer(project(san,"EPSG:32717"), 1000)), crs(r))
man24 <- ifel(r[["y2024"]]==5, 1, NA)          # manglar 2024 (contexto)

# --- Figura: mapa (núcleo + anillo 1 km + langostineras) + acercamiento --------
out <- file.path(FIG_DIR,"Q4_langostinera_nucleo.png")
# estilo cartográfico consistente con Figuras 1 / S1
haloText <- function(x,y,l,col,cex,f=3){ox<-strwidth("o",cex=cex)*.18;oy<-strheight("o",cex=cex)*.18
  for(dx in c(-ox,ox))for(dy in c(-oy,oy))text(x+dx,y+dy,l,col="white",cex=cex,font=f);text(x,y,l,col=col,cex=cex,font=f)}
northArrow <- function(x,yb,len,w){segments(x,yb,x,yb+len*.55,lwd=2.6,col="gray15")
  polygon(c(x-w,x+w,x),c(yb+len*.5,yb+len*.5,yb+len),col="gray15",border="gray15");text(x,yb+len+len*.42,"N",font=2,cex=.72,col="gray15")}
mE3v  <- modal(r[[paste0("y",2022:2024)]])
land  <- ifel(mE3v==33,NA,1); water <- ifel(mE3v==33,1,NA)
riv   <- crop(project(vect(file.path(PROJECT_DIR,"03_DATA_RAW/hydrorivers_tumbes.geojson")),crs(r)), ext(r))

png(out, width=1950, height=920, res=150); par(mfrow=c(1,2))
par(mar=c(3.6,3.9,0.8,0.8), mgp=c(2.4,0.7,0))
plot(ext(r), col=NA, axes=TRUE, xlab="Longitud (°O)", ylab="Latitud (°S)")
abline(v=seq(-80.6,-80.2,.1), h=seq(-3.65,-3.35,.05), col="gray88", lwd=.6)
plot(land, col="#efe7db", add=TRUE, legend=FALSE); plot(water, col="#d3e9f7", add=TRUE, legend=FALSE)
plot(ifel(zona==2,1,NA), col="#f6d9b0", add=TRUE, legend=FALSE)   # ZA
plot(man24, col="#0a3f22", add=TRUE, legend=FALSE)               # manglar 2024
plot(ifel(acu24,1,NA), col="#6a0dad", add=TRUE, legend=FALSE)    # langostineras 2024
plot(riv, col="#7fb3d5", lwd=1, add=TRUE)
plot(ring1, border="#b3007a", lwd=2, lty=2, add=TRUE)           # anillo 1 km
plot(san, border="#e08a00", lwd=2.6, add=TRUE)                  # núcleo
haloText(-80.520,-3.585,"Río Tumbes","#1a5276",.7); haloText(-80.250,-3.420,"Río Zarumilla","#1a5276",.66)
northArrow(-80.238,-3.400,0.020,0.0052)
sbar(10, xy="bottomleft", type="bar", divs=2, below="km", cex=0.68, halo=TRUE)
legend(-80.40, -3.545, bg="white", box.col="gray70", cex=0.54,
       legend=c("Núcleo (Santuario)","Anillo 1 km del núcleo","Zona de amortiguamiento","Manglar 2024","Langostinera 2024","Agua / océano"),
       fill=c(NA,NA,"#f6d9b0","#0a3f22","#6a0dad","#d3e9f7"),
       border=c(NA,NA,"gray60","gray30","gray30","gray60"),
       lty=c(1,2,NA,NA,NA,NA), col=c("#e08a00","#b3007a",NA,NA,NA,NA), lwd=c(2.6,2,NA,NA,NA,NA))

par(mar=c(3.8,4.4,3.4,1), mgp=c(2.7,0.7,0))
ymax <- max(tt$ha_langostinera_1km)*1.1
plot(tt$anio, tt$ha_langostinera_1km, type="b", pch=19, col="#6a0dad", lwd=2.6, cex=1.1,
     ylim=c(0,ymax), xlab="Año", ylab="Langostinera dentro de 1 km del núcleo (ha)")
abline(v=c(1988,1997,2016), col="gray70", lty=3)
text(c(1988,1997,2016), ymax, c("creación\n1988","Ramsar\n1997","R. Biósfera\n2016"), pos=1, offset=0.2, cex=0.6, col="gray40")
i1<-1; iN<-nrow(tt)
text(tt$anio[i1], tt$ha_langostinera_1km[i1], sprintf("%.0f ha", tt$ha_langostinera_1km[i1]),
     pos=4, cex=0.72, col="#6a0dad", font=2)
text(tt$anio[iN], tt$ha_langostinera_1km[iN], sprintf("%.0f ha", tt$ha_langostinera_1km[iN]),
     pos=1, cex=0.72, col="#6a0dad", font=2)
text(2012, 300, "se estabiliza tras 2000:\nel frente llegó al borde del\nnúcleo y no entró",
     cex=0.72, col="gray30", font=3, adj=c(0.5,1))
dev.off(); cat("\n[OK] figura:", out, "\n")
