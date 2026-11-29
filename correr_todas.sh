#!/usr/bin/env bash
# Corre TODOS los experimentos con las 6 semillas primigenias en una sola maquina (54 corridas,
# una detras de otra). Reutiliza las corridas que ya esten hechas (por ejemplo, con correr_pXXXXXX.sh).
#
# Uso (desde la raiz del repo):   ./correr_todas.sh
cd "$(dirname "$0")/experimentos" || exit 1
mkdir -p ../exp
nohup Rscript experimentos.R config_todas.yaml > ../exp/output_todas.log 2>&1 &
echo "Corriendo en segundo plano. Avance:  tail -f exp/output_todas.log"
