\# UCI HAR Tidy Data



Este repositorio contiene `run\_analysis.R`, que procesa el \*UCI HAR Dataset\* y produce un conjunto \*\*ordenado\*\* con la \*\*media\*\* de cada variable (solo `mean()` y `std()`) por \*\*actividad\*\* y por \*\*sujeto\*\*.



\## Requisitos

\- R ≥ 4.0

\- (Opcional) `dplyr`

\- Carpeta `UCI HAR Dataset` en el \*\*directorio de trabajo\*\*.



\## Uso

```r

\# Opción 1: desde R

source("run\_analysis.R")



\# Opción 2: desde terminal

Rscript run\_analysis.R

