# =============================================================
# main.R: corre todo el análisis en orden.
#   Rscript main.R            (intenta descargar lo que falte de la DEIS)
#   SKIP_DOWNLOAD=1 Rscript main.R   (usa solo los archivos ya presentes)
# =============================================================
source("run_all.R")           # tablas de vida, e0, TGF por año
source("analysis_changes.R")  # cambios año a año: Arriaga por edad, TGF por edad
source("analysis_causes.R")   # Arriaga por causa y por edad x causa
source("figuras.R")           # figuras del informe
