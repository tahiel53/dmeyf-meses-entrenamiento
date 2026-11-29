# Sacar meses de entrenamiento — Grupo B (Competencia 2)

**Pregunta:** ¿sacar meses del entrenamiento mejora la ganancia?

Cada experimento es **el baseline de la materia** (data quality, lags y deltas, partición 70/30,
undersampling 0,1, BO de 12 evaluaciones, 10 modelos finales) en el que solo cambian los meses
de entrenamiento. Siempre se predice **202106**. Cada experimento se corre con **6 semillas primigenias**,
y en cada una el ensamble promedia **10 modelos**. La métrica es la ganancia máxima de la curva
**suavizada** del ensamble (media móvil centrada de 1001 envíos).

## Resultado principal

**Sin los meses de baja proporción de bajas** (sin 202002 a 202102, **15 de 28 meses**), el modelo
llega a la misma ganancia que el baseline, o con tendencia a más, con **~55 % del cómputo**:

| | Meses | Ganancia suavizada del ensamble | vs baseline | Gana en | Tiempo relativo |
|---|---|---|---|---|---|
| Baseline (`hasta_202104`) | 28 | 497,5 M | — | — | 100 % |
| **Sin baja prop. bajas** | **15** | **500,1 M** | **+2,5 M** | **5 de 6** | **55 %** (IC 49–62 %) |
| Sin ASPO (sin 202003–202012) | 18 | 498,7 M | +1,1 M | 4 de 6 | 78 % |
| Sacar los últimos 1 a 3 meses | 25–27 | 495,7–496,3 M | −1,2 a −0,7 M | 1–2 de 5 | 92–97 % |
| Sacar los últimos 4 a 6 meses | 22–24 | 470–488 M | −27 a −9 M | 0 | 84–93 % |

- Wilcoxon apareado por primigenia, unilateral, sobre el ensamble: sin baja prop. bajas p = 0,156;
  sin ASPO p = 0,109 (Holm 0,219 en los dos). Con 6 primigenias no alcanza para que sea significativo.
  Por modelo (59–60 pares), los dos mejoran significativamente (p = 0,006 y p < 0,001).
- Sin esos meses, el máximo de la curva aparece antes: ~10.900 envíos contra ~12.600 del baseline.
- Los meses recientes no se pueden sacar: son los más parecidos a junio.

## Contenido

```
├── correr_p370003.sh … correr_p370061.sh   todos los experimentos con UNA primigenia (una VM cada una)
├── correr_todas.sh                         todos los experimentos con las 6 primigenias en una máquina
├── correr_prop_bajas.sh                    solo baseline vs sin baja prop. bajas, 6 primigenias (+ análisis)
├── analizar.sh                             rehace tablas, tests y gráficos a partir de las corridas
├── experimentos/
│   ├── experimentos.R          corre los experimentos de un config (BO + modelos finales)
│   ├── post_ensamble.R         ensamble + ganancia suavizada + Wilcoxon/Holm + Friedman (no entrena)
│   ├── comun.R                 funciones de post_ensamble.R
│   ├── config_todas.yaml       9 experimentos x 6 primigenias = 54 corridas
│   ├── config_pXXXXXX.yaml     9 experimentos x 1 primigenia
│   └── config_prop_bajas.yaml  2 experimentos x 6 primigenias = 12 corridas
├── presentacion/
│   ├── analisis_presentacion.R gráficos y tablas de la presentación
│   ├── figuras/                (salida)
│   └── tablas/                 (salida)
├── baseline/                   baseline de la cátedra (BASELINE_FINAL.R = el .ipynb) y su config
├── datasets/                   acá va el dataset de la competencia (no está en el repo)
└── exp/drop_ultimos_meses/     resultados (ver abajo)
```

## Experimentos

Todos parten de los 28 meses del baseline (201901 a 202104):

| Experimento | Meses que se sacan | Meses de train |
|---|---|---|
| `hasta_202104` | ninguno (= baseline) | 28 |
| `hasta_202103` / `202102` / `202101` | los últimos 1 / 2 / 3 | 27 / 26 / 25 |
| `hasta_202012` / `202011` / `202010` | los últimos 4 / 5 / 6 | 24 / 23 / 22 |
| `sin_covid_aspo` | 202003 a 202012 (aislamiento por COVID) | 18 |
| `sin_baja_prop_bajas` | 202002 a 202102 (meses con baja proporción de bajas) | 15 |

Los lags y deltas se calculan con todos los meses, como en el baseline. Sacar un mes solo saca
esas filas del entrenamiento: los meses que quedan conservan sus lags.

Las semillas primigenias son 370003, 370009, 370021, 370033, 370057 y 370061. Cada una define la
partición 70/30, la BO y las 10 semillas de los modelos finales. Las semillas finales dependen solo
de la primigenia, así que cada experimento se puede aparear con el baseline, primigenia por primigenia
y modelo por modelo.

## Cómo correr

**Requisitos:** R ≥ 4.3. `experimentos.R` instala solo los paquetes que le falten (`data.table`, `R.utils`,
`rlist`, `bbotk`, `mlr3`, `mlr3mbo`, `mlr3learners`, `DiceKriging`, `lightgbm`, `fst`, `yaml`, `jsonlite`).
Para los gráficos: `ggplot2`, `ggrepel` y `scales`. Usamos VMs de 128 GB de RAM y de 4 a 12 CPUs.

1. Poner el dataset de la competencia en `datasets/`: `competencia_02_crudo.csv`, o `competencia_02.csv`
   si ya tiene `clase_ternaria`. La primera vez se arma `exp/drop_ultimos_meses/dataset_base.fst`
   (data quality + lags y deltas) y después se reutiliza.

2. Correr los experimentos, con cualquiera de estas opciones:

   ```bash
   ./correr_p370003.sh     # una VM por primigenia, en paralelo (las 6 VMs escriben en la misma exp/,
   ./correr_p370009.sh     # por ejemplo un bucket montado)
   ...
   ./correr_todas.sh       # o todo en una sola máquina, una corrida detrás de otra
   ./correr_prop_bajas.sh  # o solo el resultado mas revelador: baseline vs sin baja prop. bajas
   ```

   Cada script corre en segundo plano y dice dónde ver el avance (`tail -f exp/output_*.log`).
   Si se corta, se vuelve a lanzar el mismo script y sigue desde la última evaluación de la BO o el
   último modelo terminado. Las corridas se reutilizan entre configs: si ya corriste las primigenias,
   `correr_prop_bajas.sh` no rehace nada.

   **Tiempo:** cada corrida dura lo mismo que un baseline completo, unas 4 a 14 h según la VM.
   Son 54 corridas en total, o 12 con `correr_prop_bajas.sh`.

3. Rehacer todos los resultados, tablas, tests, hiperparámetros y gráficos. No entrena nada y tarda unos minutos:

   ```bash
   ./analizar.sh
   ```

   Se puede correr con corridas a medio terminar: usa solo las completas.

## Resultados (`exp/drop_ultimos_meses/` y `presentacion/`)

| Dónde | Qué hay |
|---|---|
| `exp/drop_ultimos_meses/corridas/<experimento>__p<primigenia>/` | `resultado.rds` (hiperparámetros, ganancia y AUC de cada modelo y del ensamble, minutos) y `BO_log.txt` (las 12 evaluaciones de la BO) |
| `exp/drop_ultimos_meses/resultados_config_todas_ensamble_suave_1001/` | salida de `post_ensamble.R` con todos los experimentos: `resumen_por_experimento.csv`, `resumen_por_corrida.csv`, `hiperparametros.csv`, `bo_evaluaciones.csv`, `por_semilla.csv`, `ganancia_por_corte_ensamble.csv`, `wilcoxon_vs_referencia.csv` (p, p con Holm), `friedman*.csv`, `resumen_tests.txt` y boxplots y curvas |
| `exp/drop_ultimos_meses/resultados_config_prop_bajas_ensamble_suave_1001/` | lo mismo, solo con baseline vs sin baja prop. bajas |
| `presentacion/tablas/` | resumen por experimento y por corrida, Wilcoxon de sin ASPO y sin baja prop. bajas vs baseline, envíos óptimos y tiempo relativo |
| `presentacion/figuras/` | esquemas de meses, boxplots del ensamble y de los modelos, diferencias pareadas, curvas suavizadas y tiempo relativo |

**Tests:** Wilcoxon de rangos con signo, apareado por primigenia, contra el baseline, con p exacto, la
versión unilateral (¿el experimento gana más?) y la bilateral, y corrección de Holm. Se hace a nivel
ensamble (1 par por primigenia) y a nivel modelo (10 pares por primigenia). Los modelos de una misma
primigenia comparten la BO, así que el nivel modelo es solo un indicio.

**Tiempo relativo:** como las corridas se hicieron en VMs distintas, no se comparan minutos absolutos.
Se ajusta `log(minutos) ~ log(árboles) + log(hojas) + experimento + primigenia` sobre las evaluaciones
de la BO, donde la primigenia absorbe la VM.

**Predicciones:** las predicciones de 202106 de cada modelo (`prob_future_por_semilla.rds`, ~460 MB en
total) no están en el repo. Hacen falta para correr `analizar.sh` sin volver a entrenar. Se bajan de
[Drive](https://drive.google.com/file/d/131Nvi6RsHFKRqSGjzjkPPCjchaxNjdUP/view?usp=sharing) y se descomprimen en la raíz del repo: cada archivo queda en la carpeta de su
corrida. Para eso alcanza con `datasets/competencia_02.csv`, que trae la clase: no hace falta armar
el dataset base.

No llegamos a correr todas las corridas por falta de tiempo: `hasta_202012`, `hasta_202011` y
`hasta_202010` tienen 2 o 3 primigenias (con eso ya se observa que empeora con respecto al baseline), y `hasta_202103`, `hasta_202102` y `hasta_202101` tienen 5.
Los scripts corren todo.
