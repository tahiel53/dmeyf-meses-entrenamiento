# =============================================================================
# POST-PROCESO: metricas del ENSAMBLE con ganancia maxima SUAVIZADA
#
# Toma las corridas ya terminadas por experimentos.R (no entrena nada) y calcula,
# para cada (experimento, primigenia):
#   - el ensamble de los 10 modelos finales (promedio de sus probabilidades)
#   - la ganancia maxima de la curva SUAVIZADA (media movil centrada de 1001 envios,
#     igual que el baseline nuevo de la catedra) y los envios en ese maximo
#   - la ganancia maxima cruda y el AUC, del ensamble y de cada modelo
# y rehace todas las tablas, los tests (Wilcoxon contra la referencia con Holm,
# Friedman global) y los graficos.
#
# Uso (desde esta carpeta, se puede correr mientras experimentos.R sigue corriendo:
# usa solo las corridas terminadas):
#   Rscript post_ensamble.R config_alt2.yaml
#   Rscript post_ensamble.R config_alt2.yaml --ventana 2001     (otra ventana de suavizado)
#
# Salida: <exp>/<experimentos$nombre>/resultados_<config>_ensamble_suave_<ventana>/
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("Uso: Rscript post_ensamble.R <config.yaml> [--ventana 1001]")
archivo_config <- args[1]
ventana_cli <- if ("--ventana" %in% args) as.integer(args[which(args == "--ventana") + 1L]) else NULL

dir_script <- local({
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(a) == 0) getwd() else dirname(normalizePath(sub("^--file=", "", a[1])))
})

suppressPackageStartupMessages({
  library(data.table)
})
source(file.path(dir_script, "comun.R"))

cfg <- leer_config(archivo_config)
config <- cfg$config; EXP <- cfg$EXP; experimentos <- cfg$experimentos
ventana <- ventana_cli %||% EXP$ventana
stopifnot(!is.na(ventana), ventana >= 1)

exp_dir  <- normalizePath(config$directorios$exp, mustWork = TRUE)
data_dir <- normalizePath(config$directorios$datasets, mustWork = TRUE)
dir_raiz <- file.path(exp_dir, EXP$nombre)
if (!dir.exists(dir_raiz)) stop("No existe ", dir_raiz, ": todavia no se corrio experimentos.R con este config")
n_evals <- config$bayesian$init + config$bayesian$iteraciones

# ---- clase del future, en el mismo orden que las predicciones guardadas ----
# (filas del future ordenadas por numero_de_cliente, como el dataset base)
archivo_base <- file.path(dir_raiz, "dataset_base.fst")
if (file.exists(archivo_base)) {
  meta <- fst::read_fst(archivo_base, columns = c("numero_de_cliente", "foto_mes", "clase_ternaria"), as.data.table = TRUE)
  future <- meta[foto_mes %in% config$training$future]
  rm(meta)
} else {
  archivo_ternaria <- file.path(data_dir, "competencia_02.csv")
  if (!file.exists(archivo_ternaria)) stop("No encuentro ni ", archivo_base, " ni ", archivo_ternaria)
  future <- fread(archivo_ternaria, select = c("numero_de_cliente", "foto_mes", "clase_ternaria"))
  future <- future[foto_mes %in% config$training$future]
  setorder(future, numero_de_cliente, foto_mes)
}
future[, clase_ternaria := as.character(clase_ternaria)]
future[, clase01 := ifelse(clase_ternaria %in% c("BAJA+2", "BAJA+1"), 1L, 0L)]
gan_cliente <- ifelse(future$clase_ternaria == "BAJA+2", GANANCIA_ACIERTO, GANANCIA_ERROR)

# ---- corridas terminadas ----
corridas <- list(); faltan <- character(0)
for (prim in EXP$primigenias) for (e in experimentos) {
  dir_c <- file.path(dir_raiz, "corridas", sprintf("%s__p%s", e$nombre, prim))
  a_res <- file.path(dir_c, "resultado.rds"); a_prob <- file.path(dir_c, "prob_future_por_semilla.rds")
  if (!file.exists(a_res) || !file.exists(a_prob)) { faltan <- c(faltan, basename(dir_c)); next }
  res <- readRDS(a_res)
  ok <- identical(sort(res$firma$meses), sort(e$meses)) && identical(res$firma$primigenia, prim) &&
        identical(res$firma$n_evals, n_evals) && identical(res$firma$fijos, config$lgbm$fijos)
  if (!ok) { faltan <- c(faltan, paste(basename(dir_c), "(con otros parametros)")); next }
  prob <- readRDS(a_prob)

  # control: la ganancia cruda de cada semilla tiene que dar lo mismo que en experimentos.R
  # (asegura que las predicciones y la clase estan alineadas)
  if (nrow(prob) != nrow(future)) stop(basename(dir_c), ": las predicciones no tienen la cantidad de filas del future")
  g <- apply(prob, 2, function(p) max(cumsum(gan_cliente[order(-p)])))
  if (!isTRUE(all.equal(g, res$por_semilla$ganancia_max)))
    stop(basename(dir_c), ": la ganancia recalculada no coincide con la de experimentos.R")

  corridas[[length(corridas) + 1]] <- list(
    info = res$corrida[, list(experimento, meses_quitados, n_meses, mes_desde, mes_hasta, primigenia,
                              auc_validacion_BO, num_iterations, num_leaves, min_sum_hessian_in_leaf,
                              minutos_BO, minutos_produccion, minutos_total)],
    semillas = res$por_semilla$semilla, minutos_semilla = res$por_semilla$minutos,
    prob = prob, bo = res$bo)
}

cat("Config:", archivo_config, "| corridas terminadas:", length(corridas), "de",
    length(EXP$primigenias) * length(experimentos), "\n")
if (length(faltan) > 0) cat("Sin terminar:", paste(faltan, collapse = ", "), "\n")
if (length(corridas) == 0) stop("Todavia no hay ninguna corrida terminada")

dir_out <- file.path(dir_raiz, paste0("resultados_", cfg$nombre_config, "_ensamble_suave_", ventana))
consolidar_corridas(corridas, orden = cfg$nombres_exp, referencia = EXP$referencia, future = future,
                    ventana = ventana, cortes = config$training$cortes, dir_out = dir_out,
                    titulo = paste("Ensamble con ganancia suavizada |", cfg$nombre_config))
