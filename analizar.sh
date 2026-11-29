#!/usr/bin/env bash
# Rehace TODOS los resultados a partir de las corridas terminadas (no entrena nada; unos minutos):
#   1. post_ensamble.R: ensamble de los 10 modelos, ganancia suavizada (1001 envios), tablas,
#      hiperparametros, Wilcoxon (con Holm) y Friedman -> exp/drop_ultimos_meses/resultados_config_*_ensamble_suave_1001/
#   2. analisis_presentacion.R: graficos y tablas de la presentacion -> presentacion/figuras y presentacion/tablas
# Se puede correr con corridas a medio terminar: usa solo las que estan completas.
#
# Uso (desde la raiz del repo):   ./analizar.sh
set -e
cd "$(dirname "$0")/experimentos"
Rscript post_ensamble.R config_todas.yaml
Rscript post_ensamble.R config_prop_bajas.yaml
Rscript ../presentacion/analisis_presentacion.R
