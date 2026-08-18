# Scripts de análisis — Manglar del delta de Tumbes (MapBiomas Perú, 1985–2024)

Scripts de **cálculo** en R usados para analizar la dinámica del manglar en el
delta del río Tumbes (Perú) a partir de la serie de cobertura y uso de
**MapBiomas Perú, Colección 3 (1985–2024)**. Este repositorio contiene únicamente
el código de análisis; no incluye datos, figuras ni documentos.

## Datos de entrada

El código parte de un producto **abierto**; los rásters y capas vectoriales **no**
se distribuyen aquí (ver `.gitignore`).

| Insumo | Fuente |
|---|---|
| Cobertura y uso 1985–2024 (Landsat, ~30 m) | MapBiomas Perú, Colección 3 — https://plataforma.peru.mapbiomas.org |
| Límite del Santuario y zona de amortiguamiento | SERNANP — https://www.sernanp.gob.pe |
| Red hidrográfica | HydroRIVERS — https://www.hydrosheds.org |

Códigos de clase de MapBiomas usados: manglar `5`, agua/río/océano `33`, acuicultura `31`.

## Qué calcula cada script

| Script | Cálculo |
|---|---|
| `00_paths.R` | Resolución portable de rutas del proyecto |
| `categorias_mapbiomas.R` | Diccionario de clases de MapBiomas |
| `02_definir_dominio_fuera.R` | Bounding box del delta y dominio de análisis |
| `03_zonas.R` | Ráster de zonas: núcleo / zona de amortiguamiento / fuera |
| `04_extension_por_zona.R` | Serie anual de extensión de manglar por zona |
| `05_transiciones.R` | Matriz de transición: a qué se convirtió el manglar y dónde |
| `06_perdida_recuperacion.R` | Descomposición del cambio E0→E3 en pérdida y recuperación |
| `07_efectividad.R` | Asociación entre protección y menor conversión |
| `efectividad_concreta.R` | Efectividad de la protección en términos absolutos |
| `08_cambio_temporal.R` | Tasa de cambio del manglar frente a hitos de gobernanza |
| `08_consolidar_transiciones.R` | Consolidación de tablas de extensión y transición |
| `10_conversion_reciente.R` | Conversión reciente de manglar (E2 2014–16 → E3 2022–24) |
| `ganancia_desde_agua_mapa.R` | Manglar nuevo por acreción (aparecido sobre lecho de agua) |
| `cronologia_ganancia_perdida.R` | Ganancia y pérdida de manglar en el tiempo |
| `fragmentacion.R` | Métricas de fragmentación estructural del manglar |
| `Q4_distancia_langostinera_nucleo.R` | Distancia de las langostineras al núcleo y su evolución |
| `proximidad_manglar.R` | Distancia de la presión antrópica al manglar |
| `proximidad_manglar_bosqueseco.R` | Proximidad manglar–bosque seco |
| `inventario_dominio.R` | Área por clase en el dominio de análisis |
| `uso_suelo_rio_tumbes.R` | Uso del suelo a lo largo del cauce del río Tumbes |

## Requisitos

- **R** >= 4.5
- Paquete **terra**

```r
install.packages("terra")
```

## Ejecución

Los scripts resuelven rutas mediante `scripts/00_paths.R`, que localiza la raíz del
proyecto de forma portable y espera la estructura de carpetas de datos original.
Cada script declara en su cabecera sus insumos (`INPUT`) y salidas (`OUTPUT`).
Descarga la serie de MapBiomas Perú Colección 3 recortada al área de Tumbes y las
capas vectoriales indicadas, colócalas según `00_paths.R` y ejecuta los scripts
desde ese directorio.

## Licencia

Código bajo licencia **MIT** (ver `LICENSE`). Los datos de MapBiomas se rigen por
sus propios términos de uso (CC BY-SA); cítese a MapBiomas Perú al reutilizar resultados.

## Autoría

Sandy E. Tenorio · Fernando Tapia · Debra Moya
