# ==============================================================================
# SCRIPT:   08_cambio_temporal.R   [Fase 1 — Paso 8 · tasa vs hitos]
# OBJETIVO: ¿Los hitos de gobernanza torcieron la TASA de cambio del manglar?
#           Test DIRIGIDO: regresión lineal por tramos con knots FIJOS en los
#           hitos (1988 creación SNLMT · 1997 Ramsar · 2016 Reserva de Biósfera).
#           Reporta pendiente (ha/año) por era + IC, y el CAMBIO de pendiente en
#           cada hito + IC. (H3: ¿basta designar? -> gobernanza multinivel.)
# CAVEAT:   El área anual está autocorrelada -> los IC OLS son optimistas; se
#           declara. IC anchos = hallazgo honesto (no sobre-afirmar).
# OUTPUT:   08_OUTPUTS/cambio_tasa_vs_hitos.csv · 09_FIGURES/cambio_tasa.png
# ==============================================================================
source("00_paths.R"); suppressPackageStartupMessages(library(terra))
DR <- file.path(PROJECT_DIR,"03_DATA_RAW")
r <- rast(file.path(DR,"MAPBIOMAS_C3/mapbiomas_c3_manglar_tumbes_1985-2024.tif"))
names(r) <- paste0("y",1985:2024)
zona <- rast(file.path(OUT_DIR,"zonas_manglar.tif")); zonn<-zona; levels(zonn)<-NULL
csz  <- cellSize(r[[1]],unit="ha"); yrs<-1985:2024

# --- Serie anual de área de manglar por zona ----------------------------------
A <- zonal((r==5)*csz, zonn, "sum", na.rm=TRUE)            # zona x 40 años
A <- as.matrix(A[,-1]); rownames(A)<-c("nucleo","ZA","fuera")
dom <- colSums(A)                                          # dominio = suma de zonas
series <- rbind(dominio=dom, A)

# --- Regresión por tramos con knots en los hitos ------------------------------
hitos <- c(1988,1997,2016)
X <- data.frame(yr=yrs, t=yrs-1985,
                h88=pmax(0,yrs-1988), h97=pmax(0,yrs-1997), h16=pmax(0,yrs-2016))
# pendiente de cada era = combinación lineal de coeficientes (t, h88, h97, h16)
cvecs <- list("1985-88"=c(0,1,0,0,0), "1988-97"=c(0,1,1,0,0),
              "1997-2016"=c(0,1,1,1,0), "2016-24"=c(0,1,1,1,1))
lc <- function(m,cv){ b<-coef(m); V<-vcov(m); e<-sum(cv*b); s<-sqrt(t(cv)%*%V%*%cv)
                      c(est=e, lo=e-1.96*s, hi=e+1.96*s) }

out <- list()
for(z in rownames(series)){
  y <- series[z,]; m <- lm(y ~ t + h88 + h97 + h16, data=X)
  # pendientes por era (ha/año)
  for(nm in names(cvecs)){ s<-lc(m,cvecs[[nm]])
    out[[paste(z,nm)]] <- data.frame(zona=z, tipo="pendiente_ha_yr", periodo=nm,
       est=round(s["est"],1), IC95=sprintf("[%.1f, %.1f]",s["lo"],s["hi"])) }
  # cambio de pendiente en cada hito (coeficientes h88/h97/h16) + IC
  ci <- confint(m)
  for(hh in c("h88","h97","h16")){ b<-coef(m)[hh]
    out[[paste(z,hh)]] <- data.frame(zona=z, tipo="cambio_en_hito",
       periodo=c(h88="1988",h97="1997",h16="2016")[hh],
       est=round(b,1), IC95=sprintf("[%.1f, %.1f]",ci[hh,1],ci[hh,2])) }
}
res <- do.call(rbind, out); rownames(res)<-NULL
write.csv(res, file.path(OUT_DIR,"cambio_tasa_vs_hitos.csv"), row.names=FALSE)
cat("=== Tasa de cambio de manglar por era y cambio en cada hito (ha/año) ===\n")
print(res[res$tipo=="pendiente_ha_yr",c("zona","periodo","est","IC95")], row.names=FALSE)
cat("\n--- ¿Cambió la tasa EN cada hito? (Δ pendiente, ha/año) ---\n")
print(res[res$tipo=="cambio_en_hito",c("zona","periodo","est","IC95")], row.names=FALSE)

# --- Figura: serie anual + ajuste por tramos coloreado por signo + hitos -------
# Mejora comunicacional: cada tramo se pinta por el SIGNO de su pendiente
# (rojo=pérdida, verde=recuperación) y se rotula su tasa en ha/año; banda 1988-97
# resaltada (el desplome ocurrió TRAS la creación); hitos nombrados, no solo año.
out_f<-file.path(FIG_DIR,"cambio_tasa.png")
COL_NEG<-"#c0392b"; COL_POS<-"#1f8a3b"; COL_FLAT<-"#8a8f98"; THR<-1.5  # ha/año
BAND<-adjustcolor("#c0392b",0.06)
col_de<-function(s) if(s>THR) COL_POS else if(s< -THR) COL_NEG else COL_FLAT
bounds<-c(1985,1988,1997,2016,2024); eras<-names(cvecs)
titulos<-c(dominio="dominio (todas las zonas)", nucleo="núcleo", ZA="ZA", fuera="fuera")
hito_lab<-c("creación\n1988","Ramsar\n1997","Biósfera\n2016")
png(out_f,width=1720,height=1120,res=140)
par(mfrow=c(2,2), mar=c(3.2,4.4,3.4,1), oma=c(1.8,0,0,0), mgp=c(2.7,0.7,0))
for(z in c("dominio","nucleo","ZA","fuera")){
  y<-series[z,]; m<-lm(y ~ t + h88 + h97 + h16, data=X); fit<-fitted(m)
  slopes<-sapply(cvecs, function(cv) sum(cv*coef(m)))
  rg<-range(y); pad<-diff(rg)*0.16
  plot(yrs,y,pch=19,cex=.55,col="gray50",xlab="",ylab="manglar (ha)",
       main=titulos[z], ylim=c(rg[1]-pad, rg[2]+pad))
  rect(1988,par("usr")[3],1997,par("usr")[4],col=BAND,border=NA)  # banda del desplome
  abline(v=hitos,col="gray70",lty=3)
  for(i in seq_along(eras)){                                       # tramos por signo
    idx<-which(yrs>=bounds[i] & yrs<=bounds[i+1])
    cl<-col_de(slopes[i])
    lines(yrs[idx], fit[idx], col=cl, lwd=3.4)
    xm<-mean(bounds[i:(i+1)]); ym<-approx(yrs[idx],fit[idx],xout=xm)$y
    text(xm, ym, sprintf("%+.0f",slopes[i]), pos=if(slopes[i]>=0)3 else 1,
         offset=0.55, cex=.66, col=cl, font=2)
  }
  text(hitos, par("usr")[4], hito_lab, pos=1, offset=0.15, cex=.6, col="gray35")
  if(z=="dominio") legend("bottomright", c("pérdida (tasa −)","estable (≈0)","recuperación (tasa +)"),
     lwd=3.4, col=c(COL_NEG,COL_FLAT,COL_POS), bty="n", cex=.72, seg.len=1.2)
}
mtext("Puntos = área observada · línea = ajuste por tramos · cifras = pendiente en ha/año · ejes Y independientes",
      side=1, outer=TRUE, line=-1.1, cex=.66, col="gray45")
dev.off(); cat("\n[OK] figura:", out_f, "\n")
