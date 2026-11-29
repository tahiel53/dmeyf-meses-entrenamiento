#!/usr/bin/env bash
# El resultado principal: baseline (28 meses) vs SIN los meses de baja proporcion de bajas
# (sin 202002 a 202102, 15 meses), con las 6 semillas primigenias (12 corridas).
# Al terminar hace el ensamble con ganancia suavizada y el Wilcoxon contra el baseline.
#
# Uso (desde la raiz del repo):   ./correr_prop_bajas.sh
cd "$(dirname "$0")/experimentos" || exit 1
mkdir -p ../exp
nohup sh -c "Rscript experimentos.R config_prop_bajas.yaml && Rscript post_ensamble.R config_prop_bajas.yaml" \
  > ../exp/output_prop_bajas.log 2>&1 &
echo "Corriendo en segundo plano. Avance:  tail -f exp/output_prop_bajas.log"
echo "Resultados: exp/drop_ultimos_meses/resultados_config_prop_bajas_ensamble_suave_1001/"
