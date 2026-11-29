#!/usr/bin/env bash
# Corre los 9 experimentos con la semilla primigenia 370003 (BO + 10 modelos por experimento).
# Pensado para una VM por primigenia: las 6 se pueden correr en paralelo en VMs distintas,
# siempre que todas escriban en la misma carpeta exp/ (por ejemplo, un bucket montado).
# Si se corta, volver a correrlo: sigue desde la ultima evaluacion de la BO / modelo terminado.
#
# Uso (desde la raiz del repo):   ./correr_p370003.sh
cd "$(dirname "$0")/experimentos" || exit 1
mkdir -p ../exp
nohup Rscript experimentos.R config_p370003.yaml > ../exp/output_p370003.log 2>&1 &
echo "Corriendo en segundo plano. Avance:  tail -f exp/output_p370003.log"
