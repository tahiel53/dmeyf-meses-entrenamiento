# =============================================================================
# BASELINE FINAL — versión script .R para correr con Rscript desde la terminal
# Uso (desde la carpeta donde está config.yaml):
#   nohup Rscript BASELINE_FINAL.R > output.log 2>&1 &
# Progreso en tiempo real: tail -f output.log
#                          tail -f <exp_dir>/<exp_name>/BO_log.txt
# =============================================================================
#
# Produce EXACTAMENTE los mismos resultados que BASELINE_FINAL.ipynb, pero con
# mucha menos memoria:
#
#  * El dataset con lags y deltas (~790 columnas x 4,4M filas, ~20 GB) NUNCA se
#    arma completo. Se guarda en disco (fst) solo el dataset base ya ordenado y con
#    data quality, y las matrices para LightGBM se llenan columna por columna,
#    calculando lag1, lag2, delta1 y delta2 al vuelo. El lag "por cliente" se
#    calcula como un shift global poniendo NA donde la fila anterior es de otro
#    cliente: es lo mismo que shift(..., by = numero_de_cliente) porque el
#    dataset está ordenado por numero_de_cliente, foto_mes.
#  * El orden de filas y de columnas, los tipos, las semillas y el estado del
#    generador de números aleatorios son los mismos que en el notebook.
#
# Puntos de control (en la carpeta del experimento), para poder relanzar el
# script después de un corte y que siga donde quedó:
#  * dataset_base.fst + dataset_base_info.rds : dataset leído, ordenado y con DQ.
#  * BO_cache.rds   : cada evaluación terminada de la BO (con precisión completa).
#                     Al relanzar, las evaluaciones ya hechas no se reentrenan.
#  * prod_semilla_<semilla>.rds : predicción e importancia de cada semilla final.
#  Todos se invalidan solos si cambia config.yaml.
# =============================================================================

# # Baseline de la cátedra (diapositiva) con el código de la plantilla z495
# Mismo código y mismo orden de celdas que la plantilla de la cátedra.

# =============================================================================
# 1. Seteo del ambiente local
# =============================================================================

# instala solo lo que falta (la primera vez puede tardar)
paquetes <- c("data.table", "R.utils", "rlist", "bbotk", "mlr3", "mlr3mbo", "mlr3learners", "DiceKriging", "lightgbm", "fst", "yaml")
faltan <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(faltan) > 0) install.packages(faltan)

# limpio la memoria
rm(list = ls(all.names = TRUE))
gc(full = TRUE, verbose = FALSE)

library(data.table)
library(R.utils)
library(rlist)
library(bbotk)
library(mlr3)
library(mlr3mbo)
library(mlr3learners)
library(DiceKriging)
library(lightgbm)

RNGkind("L'Ecuyer-CMRG")
options(scipen = 999)

t_inicio_total <- Sys.time()
tiempos <- list()
marcar_tiempo <- function(etapa, t_desde) {
  dt <- as.numeric(difftime(Sys.time(), t_desde, units = "mins"))
  tiempos[[etapa]] <<- dt
  cat(sprintf("[tiempo] %s: %.1f min\n", etapa, dt))
  invisible(Sys.time())
}

memoria <- function(etapa) {
  m <- gc(verbose = FALSE)
  cat(sprintf("[memoria] %s: %.2f GB en uso por R\n", etapa, sum(m[, 2]) / 1024))
}

# guarda un .rds de forma atómica (si se corta a la mitad no queda un archivo roto)
guardar_rds <- function(obj, archivo) {
  tmp <- paste0(archivo, ".tmp")
  saveRDS(obj, tmp)
  file.rename(tmp, archivo)
}

# =============================================================================
# 2. Definicion de Parametros
# =============================================================================

# 2.1 Leemos .yaml
config <- yaml::read_yaml("config.yaml", eval.expr = TRUE)
firma_config <- readLines("config.yaml", warn = FALSE)   # para invalidar los checkpoints si cambia la config

PARAM <- list()
PARAM$data_dir <- normalizePath(config$directorios$datasets, mustWork = TRUE)
PARAM$exp_dir  <- normalizePath(config$directorios$exp, mustWork = TRUE)

PARAM$semillas               <- config$training$semillas
PARAM$semilla_primigenia     <- config$training$semilla_primigenia
PARAM$training_pct           <- config$training$training_pct
PARAM$train                  <- config$training$train
PARAM$train_final            <- config$training$train_final
PARAM$future                 <- config$training$future
PARAM$cortes                 <- config$training$cortes
PARAM$trainingstrategy$undersampling <- config$training$undersampling

PARAM$hyperparametertuning$ksemillerio  <- config$bayesian$ksemillerio
PARAM$hyperparametertuning$repe         <- config$bayesian$repe
PARAM$hyperparametertuning$iteraciones  <- config$bayesian$iteraciones
PARAM$hyperparametertuning$init         <- config$bayesian$init

if (!dir.exists(PARAM$data_dir)) stop("No existe el directorio de datasets: ", PARAM$data_dir)
if (!dir.exists(PARAM$exp_dir))  stop("No existe el directorio de experimentos: ", PARAM$exp_dir)

# 2.2 Parametros manuales
PARAM$experimento      <- config$bayesian$exp_name
PARAM$semillas_finales_n <- config$training$semillas_finales
PARAM$lgbm$param_fijos <- config$lgbm$fijos

PARAM$hypeparametertuning$hs <- do.call(paradox::ps, config$lgbm$hs)

# =============================================================================
# Funciones auxiliares
# =============================================================================

particionar <- function(data, division, agrupa = "", campo = "fold", start = 1, seed = NA) {
  if (!is.na(seed)) set.seed(seed, "L'Ecuyer-CMRG")
  bloque <- unlist(mapply(function(x, y) rep(y, x), division, seq(from = start, length.out = length(division))))
  data[, (campo) := sample(rep(bloque, ceiling(.N / length(bloque))))[1:.N], by = agrupa]
}

loguear <- function(preg, arch = NA, verbose = TRUE) {
  t0  <- Sys.time()
  reg <- copy(preg)
  if ("feature_contri" %in% names(reg)) reg$feature_contri <- reg$feature_contri[1]
  archivo <- arch
  if (is.na(arch)) archivo <- paste0(folder, substitute(reg), ext)
  if (!file.exists(archivo)) {
    linea <- paste0("fecha\t", paste(list.names(reg), collapse = "\t"), "\n")
    cat(linea, file = archivo)
  }
  linea <- paste0(format(t0, "%Y%m%d.%H%M%S"), "\t", gsub(", ", "\t", toString(reg)), "\n")
  cat(linea, file = archivo, append = TRUE)
  if (verbose) cat(linea)
}

# =============================================================================
# 3. Generacion de la clase_ternaria (solo si no existe competencia_02.csv)
# =============================================================================

archivo_crudo    <- file.path(PARAM$data_dir, "competencia_02_crudo.csv")
archivo_ternaria <- file.path(PARAM$data_dir, "competencia_02.csv")

if (!file.exists(archivo_ternaria)) {
  if (!file.exists(archivo_crudo)) stop("No encuentro ni competencia_02.csv ni competencia_02_crudo.csv en ", PARAM$data_dir)

  dataset <- fread(archivo_crudo)

  dsimple <- dataset[, list("pos" = .I, numero_de_cliente,
    periodo0 = as.integer(foto_mes / 100) * 12 + foto_mes %% 100)]
  setorder(dsimple, numero_de_cliente, periodo0)

  periodo_ultimo     <- dsimple[, max(periodo0)]
  periodo_anteultimo <- periodo_ultimo - 1

  dsimple[, c("periodo1", "periodo2") :=
    shift(periodo0, n = 1:2, fill = NA, type = "lead"), numero_de_cliente]

  dsimple[periodo0 < periodo_anteultimo, clase_ternaria := "CONTINUA"]
  dsimple[periodo0 < periodo_ultimo &
    (is.na(periodo1) | periodo0 + 1 < periodo1), clase_ternaria := "BAJA+1"]
  dsimple[periodo0 < periodo_anteultimo & (periodo0 + 1 == periodo1)
    & (is.na(periodo2) | periodo0 + 2 < periodo2), clase_ternaria := "BAJA+2"]

  setorder(dsimple, pos)
  dataset[, clase_ternaria := dsimple$clase_ternaria]
  fwrite(dataset, file = archivo_ternaria, sep = ",")
  rm(dataset, dsimple); gc()
}
cat("Uso:", archivo_ternaria, "\n")

# =============================================================================
# 4. Preprocesamiento
# =============================================================================

dir.create(file.path(PARAM$exp_dir, PARAM$experimento), showWarnings = FALSE, recursive = TRUE)
setwd(file.path(PARAM$exp_dir, PARAM$experimento))

# redirigir todo el texto a resultados.txt (y también a pantalla)
archivo_resultados <- paste0("resultados_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt")
sink(archivo_resultados, split = TRUE)

campos_excluidos <- config$training$campos_excluidos

archivo_base      <- "dataset_base.fst"        # dataset <= max(future), ordenado, con data quality
archivo_base_info <- "dataset_base_info.rds"

base_ok <- file.exists(archivo_base) && file.exists(archivo_base_info) &&
  identical(readRDS(archivo_base_info)$firma, firma_config)

if (!base_ok) {
  dataset <- fread(archivo_ternaria, stringsAsFactors = TRUE)
  dataset <- dataset[foto_mes <= max(PARAM$future)]
  gc(full = TRUE, verbose = FALSE)
  stopifnot("clase_ternaria" %in% colnames(dataset))
  setorder(dataset, numero_de_cliente, foto_mes)
  linea_meses <- paste("Meses:", paste(sort(unique(dataset$foto_mes)), collapse = ", "), "|",
                       nrow(dataset), "filas x", ncol(dataset), "columnas\n")
  cat(linea_meses)

  # 4.1 Data quality (idéntico al notebook)
  campos_dq <- setdiff(colnames(dataset), campos_excluidos)
  campos_dq <- campos_dq[sapply(dataset[, ..campos_dq], is.numeric)]

  correcciones <- list()
  for (mes in sort(unique(dataset$foto_mes))) {
    filas <- which(dataset$foto_mes == mes)
    for (campo in campos_dq) {
      x <- dataset[[campo]][filas]
      if (!anyNA(x) && all(x == 0)) {
        set(dataset, i = filas, j = campo, value = NA)
        correcciones[[length(correcciones) + 1]] <- data.table(foto_mes = mes, variable = campo, filas = length(filas))
      }
    }
  }
  correcciones <- rbindlist(correcciones)
  rm(x, filas)

  # campos sobre los que el notebook calcula lags y deltas (después de la DQ)
  campos_lag <- setdiff(colnames(dataset), campos_excluidos)
  campos_lag <- campos_lag[sapply(dataset[, ..campos_lag], is.numeric)]

  fst::write_fst(dataset, archivo_base)
  guardar_rds(list(firma = firma_config, columnas = colnames(dataset), campos_lag = campos_lag,
                   correcciones = correcciones, linea_meses = linea_meses, n = nrow(dataset)),
              archivo_base_info)
  rm(dataset); gc(full = TRUE, verbose = FALSE)
  cat("Dataset base (ordenado y con DQ) guardado en", archivo_base, "\n")
} else {
  cat(">>> Usando el checkpoint", archivo_base, "(no se relee el csv)\n")
}

info <- readRDS(archivo_base_info)
cat(info$linea_meses)
correcciones <- info$correcciones
campos_lag   <- info$campos_lag
cat("Variables pasadas a NA por mes:", nrow(correcciones), "\n")
if (nrow(correcciones) > 0) {
  print(correcciones)
  fwrite(correcciones, "data_quality_correcciones.csv")
}

# 4.2 FE historico: lags y delta lags de orden 1 y 2
# Mismo orden de columnas que el notebook: originales, todos los lag1, todos los lag2,
# y despues delta1, delta2 intercalados por campo. Al final clase01.
cat("Lags y deltas para", length(campos_lag), "variables\n")
nombres_lag1   <- paste0(campos_lag, "_lag1")
nombres_lag2   <- paste0(campos_lag, "_lag2")
nombres_delta1 <- paste0(campos_lag, "_delta1")
nombres_delta2 <- paste0(campos_lag, "_delta2")
columnas_dataset <- c(info$columnas, nombres_lag1, nombres_lag2,
                      as.vector(rbind(nombres_delta1, nombres_delta2)))
stopifnot(!anyDuplicated(columnas_dataset))
cat("Se calculan al vuelo |", length(columnas_dataset), "columnas\n")

# columnas livianas que se necesitan en memoria
meta <- fst::read_fst(archivo_base, columns = c("numero_de_cliente", "foto_mes", "clase_ternaria"),
                      as.data.table = TRUE)
stopifnot(nrow(meta) == info$n)

# filas donde el lag de orden 1 / 2 cae en otro cliente (=> NA, igual que shift by cliente)
cli <- meta$numero_de_cliente
sin_lag1 <- which(cli != shift(cli, 1L))
sin_lag2 <- which(cli != shift(cli, 2L))
rm(cli)

# 4.3 Meses de training y del future
meta[, clase01 := ifelse(clase_ternaria %in% c("BAJA+2", "BAJA+1"), 1L, 0L)]
columnas_dataset <- c(columnas_dataset, "clase01")

stopifnot(identical(sort(PARAM$train), sort(PARAM$train_final)))
filas_train  <- which(meta$foto_mes %in% PARAM$train)    # filas del dataset base (en orden)
filas_future <- which(meta$foto_mes %in% PARAM$future)
dataset_train <- meta[filas_train]     # solo numero_de_cliente, foto_mes, clase_ternaria, clase01
dfuture_meta  <- meta[filas_future]
rm(meta); gc(full = TRUE, verbose = FALSE)

print(dataset_train[, .N, list(foto_mes, clase_ternaria)])

particionar(dataset_train,
  division = c(PARAM$training_pct, 100L - PARAM$training_pct),
  agrupa   = "clase_ternaria",
  seed     = PARAM$semilla_primigenia)

set.seed(PARAM$semilla_primigenia, kind = "L'Ecuyer-CMRG")
dataset_train[, azar    := runif(nrow(dataset_train))]
dataset_train[, training := 0L]
dataset_train[
  foto_mes %in% PARAM$train & fold == 1 &
    (azar <= PARAM$trainingstrategy$undersampling | clase_ternaria %in% c("BAJA+1", "BAJA+2")),
  training := 1L]

campos_buenos <- setdiff(c(columnas_dataset, "fold", "azar", "training"),
  c("clase_ternaria", "clase01", "fold", "azar", "training"))
cat("Columnas para entrenar:", length(campos_buenos), "(la diapositiva dice 762)\n")

# mapa feature -> (columna base, operacion)
mapa <- rbind(
  data.table(feature = info$columnas, base = info$columnas, op = "x"),
  data.table(feature = nombres_lag1,   base = campos_lag, op = "lag1"),
  data.table(feature = nombres_lag2,   base = campos_lag, op = "lag2"),
  data.table(feature = nombres_delta1, base = campos_lag, op = "delta1"),
  data.table(feature = nombres_delta2, base = campos_lag, op = "delta2"))
mapa <- mapa[feature %in% campos_buenos]
mapa[, pos := match(feature, campos_buenos)]
stopifnot(nrow(mapa) == length(campos_buenos), !anyNA(mapa$pos), !anyDuplicated(mapa$pos))

# Equivalente a data.matrix(dataset[filas, campos_buenos, with = FALSE]) del notebook,
# pero llenando una matriz double columna por columna (sin armar el data.table enorme).
construir_matriz <- function(filas) {
  M <- matrix(NA_real_, nrow = length(filas), ncol = length(campos_buenos),
              dimnames = list(NULL, campos_buenos))
  for (b in unique(mapa$base)) {
    x  <- fst::read_fst(archivo_base, columns = b)[[1]]
    ops <- mapa[base == b]
    L1 <- NULL; L2 <- NULL
    if (any(ops$op %in% c("lag1", "delta1"))) { L1 <- shift(x, 1L); L1[sin_lag1] <- NA }
    if (any(ops$op %in% c("lag2", "delta2"))) { L2 <- shift(x, 2L); L2[sin_lag2] <- NA }
    for (r in seq_len(nrow(ops))) {
      v <- switch(ops$op[r],
        x      = x,
        lag1   = L1,
        lag2   = L2,
        delta1 = x - L1,
        delta2 = x - L2)
      M[, ops$pos[r]] <- as.numeric(v[filas])
    }
  }
  rm(x, L1, L2, v)
  M
}

memoria("fin preprocesamiento")

# =============================================================================
# 5. Bayesian Optimization
# =============================================================================

n_evals_esperadas <- PARAM$hyperparametertuning$init + PARAM$hyperparametertuning$iteraciones

archivo_cache_bo <- "BO_cache.rds"
firma_bo <- list(config = firma_config, campos = campos_buenos, n_train = nrow(dataset_train))

cache_bo <- NULL
if (file.exists(archivo_cache_bo)) {
  cache_bo <- readRDS(archivo_cache_bo)
  if (!identical(cache_bo$firma, firma_bo)) {
    cat(">>> BO_cache.rds es de otra configuracion: se ignora.\n")
    cache_bo <- NULL
  }
}

n_log <- if (file.exists("BO_log.txt")) nrow(fread("BO_log.txt")) else 0L
bo_ya_completa <- (n_log == n_evals_esperadas) &&
  (is.null(cache_bo) || length(cache_bo$evals) == n_evals_esperadas)

if (bo_ya_completa) {
  cat(">>> BO_log.txt ya tiene", n_evals_esperadas, "evaluaciones completas. Salteando la BO.\n")
  tiempos[["bayesiana"]] <- NA
} else {

  giter <- 0

  if (!is.null(cache_bo) && length(cache_bo$evals) > 0 && file.exists("BO_log.txt") &&
      n_log >= length(cache_bo$evals)) {
    # retomar: el log queda con las evaluaciones que estan en el cache
    k <- length(cache_bo$evals)
    lineas <- readLines("BO_log.txt")
    writeLines(lineas[seq_len(k + 1L)], "BO_log.txt")
    cat(">>> Retomando la BO: ", k, " de ", n_evals_esperadas,
        " evaluaciones ya hechas (no se reentrenan).\n", sep = "")
  } else {
    if (file.exists("BO_log.txt")) {
      archivo_viejo <- paste0("BO_log_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt")
      file.rename("BO_log.txt", archivo_viejo)
      cat("BO_log.txt anterior archivado como", archivo_viejo, "\n")
    }
    cache_bo <- list(firma = firma_bo, evals = list())
    guardar_rds(cache_bo, archivo_cache_bo)
  }

  Estimar_lightgbm <- function(xs) {
    flush.console()
    giter <<- giter + 1

    # evaluacion ya hecha en una corrida anterior: se devuelve la misma metrica
    if (giter <= length(cache_bo$evals)) {
      ev <- cache_bo$evals[[giter]]
      if (!identical(ev$xs, xs))
        stop("La BO retomada no coincide con la corrida anterior en la iteracion ", giter,
             ". Borra BO_cache.rds y BO_log.txt para empezar de cero.")
      cat("[BO] iter", giter, "recuperada del checkpoint | metrica =", ev$metrica, "\n")
      set.seed(PARAM$semilla_primigenia, kind = "L'Ecuyer-CMRG")
      return(list(metrica = ev$metrica))
    }

    param_completo <- modifyList(PARAM$lgbm$param_fijos, xs)
    xx <- copy(param_completo)
    modelo <- lgb.train(data = dtrain, valids = list("val" = dvalidate), param = param_completo)
    xx$iter    <- giter
    xx$metrica <- modelo$best_score
    loguear(xx, "BO_log.txt")

    cache_bo$evals[[giter]] <<- list(xs = xs, metrica = xx$metrica)
    guardar_rds(cache_bo, archivo_cache_bo)

    set.seed(PARAM$semilla_primigenia, kind = "L'Ecuyer-CMRG")
    return(list(metrica = xx$metrica))
  }

  dtrain <- lgb.Dataset(
    data = construir_matriz(filas_train[dataset_train$training == 1L]),
    label = dataset_train[training == 1L, clase01],
    free_raw_data = FALSE)
  cat("dtrain:", nrow(dtrain), "filas x", ncol(dtrain), "columnas\n")

  dvalidate <- lgb.Dataset(
    data = construir_matriz(filas_train[dataset_train$fold == 2L]),
    label = dataset_train[fold == 2L, clase01],
    free_raw_data = FALSE)
  cat("dvalidate:", nrow(dvalidate), "filas x", ncol(dvalidate), "columnas\n")
  memoria("matrices de la BO armadas")

  t0_bo <- Sys.time()

  objective <- ObjectiveRFun$new(
    fun      = Estimar_lightgbm,
    domain   = PARAM$hypeparametertuning$hs,
    codomain = ps(metrica = p_dbl(tags = "maximize")),
    id       = "BO_lightgbm")

  instance <- OptimInstanceBatchSingleCrit$new(
    objective  = objective,
    terminator = trm("evals", n_evals = n_evals_esperadas))

  surrogate     <- srlrn(lrn("regr.km", optim.method = "BFGS", nugget.estim = TRUE, control = list(trace = FALSE)))
  acq_function  <- acqf("ei")
  acq_optimizer <- acqo(optimizer = opt("random_search", batch_size = 1000), terminator = trm("evals", n_evals = 1000))
  optimizer     <- opt("mbo", loop_function = bayesopt_ego, surrogate = surrogate,
                       acq_function = acq_function, acq_optimizer = acq_optimizer)

  bayesiana_salida <- optimizer$optimize(instance)

  cat("Evaluaciones de la BO:", nrow(instance$archive$data),
      "| esperadas:", n_evals_esperadas, "\n")
  marcar_tiempo("bayesiana", t0_bo)

  rm(dtrain, dvalidate); gc(full = TRUE, verbose = FALSE)
}

# =============================================================================
# 6. Produccion
# =============================================================================

tb_bayesiana <- fread("BO_log.txt")
stopifnot(nrow(tb_bayesiana) == PARAM$hyperparametertuning$init + PARAM$hyperparametertuning$iteraciones)
setorder(tb_bayesiana, -metrica)
PARAM$out$lgbm$mejores_hiperparametros <- as.list(tb_bayesiana[1])

param_final <- modifyList(PARAM$lgbm$param_fijos, PARAM$out$lgbm$mejores_hiperparametros)
gc(full = TRUE, verbose = FALSE)

print(tb_bayesiana[1, list(num_iterations, num_leaves, min_sum_hessian_in_leaf, auc_validacion = metrica)])

# 6.2 Semillas del modelo final
es_primo <- function(n) {
  if (n %% 2 == 0) return(FALSE)
  all(n %% seq(3, floor(sqrt(n)), by = 2) != 0)
}

set.seed(PARAM$semilla_primigenia)
semillas_finales <- integer(0)
while (length(semillas_finales) < PARAM$semillas_finales_n) {
  cand <- sample(100000:999999, 1)
  if (es_primo(cand) && !(cand %in% semillas_finales)) semillas_finales <- c(semillas_finales, cand)
}
cat("Semillas finales:", paste(semillas_finales, collapse = ", "), "\n")

# 6.3 Entrenamiento final y prediccion
X_future      <- construir_matriz(filas_future)
prob_semillas <- matrix(NA_real_, nrow = nrow(X_future), ncol = length(semillas_finales))
cat("dfuture:", nrow(X_future), "filas x", ncol(X_future), "columnas\n")

firma_prod <- list(config = firma_config, campos = campos_buenos, param_final = param_final)

# Igual a lgb.importance(modelo) (mismo resultado, verificado con identical()), pero por bloques
# de arboles. lgb.importance vuelca TODO el modelo a un unico string JSON y lo parsea en R:
# con num_leaves ~2048 son ~0.84 MB por arbol, y con miles de arboles supera el limite de
# 2^31-1 bytes de un string de R (y el parseo usa decenas de GB). Ahi se cortaba produccion.
importancia_lgbm <- function(modelo, bloque = 50L) {
  n_iter <- modelo$current_iter()
  partes <- list()
  for (ini in seq(1L, n_iter, by = bloque)) {
    dt <- lgb.model.dt.tree(modelo, num_iteration = min(bloque, n_iter - ini + 1L), start_iteration = ini)
    partes[[length(partes) + 1L]] <- dt[!is.na(split_index), list(split_feature, split_gain, internal_count)]
    rm(dt)
  }
  tree_dt <- rbindlist(partes)
  tree_imp_dt <- tree_dt[, list(Gain = sum(split_gain), Cover = sum(internal_count), Frequency = .N), by = "split_feature"]
  setnames(tree_imp_dt, "split_feature", "Feature")
  setorderv(tree_imp_dt, "Gain", order = -1L)
  tree_imp_dt[, `:=`(Gain = Gain / sum(Gain), Cover = Cover / sum(Cover), Frequency = Frequency / sum(Frequency))]
  tree_imp_dt[]
}

t0_prod          <- Sys.time()
lista_importancia <- list()
tiempos_semillas  <- list()

for (j in seq_along(semillas_finales)) {
  sem <- semillas_finales[j]
  t1  <- Sys.time()
  archivo_sem <- sprintf("prod_semilla_%d.rds", sem)

  if (file.exists(archivo_sem)) {
    ck <- readRDS(archivo_sem)
    if (identical(ck$firma, firma_prod)) {
      prob_semillas[, j]       <- ck$prob
      lista_importancia[[j]]   <- ck$imp
      tiempos_semillas[[j]]    <- data.table(semilla = sem, minutos = ck$minutos)
      cat(sprintf("[produccion] Semilla %d (%d/%d) recuperada del checkpoint\n", sem, j, length(semillas_finales)))
      next
    }
  }

  cat(sprintf("[produccion] Semilla %d (%d/%d)...\n", sem, j, length(semillas_finales)))

  set.seed(sem, kind = "L'Ecuyer-CMRG")
  dataset_train[, azar := runif(.N)]
  sel <- dataset_train[, which(azar <= PARAM$trainingstrategy$undersampling | clase_ternaria %in% c("BAJA+1", "BAJA+2"))]

  dtrain_final <- lgb.Dataset(
    data  = construir_matriz(filas_train[sel]),
    label = dataset_train$clase01[sel])

  param_semilla       <- param_final
  param_semilla$seed  <- sem

  modelo_final <- lgb.train(data = dtrain_final, param = param_semilla)
  rm(dtrain_final); gc(verbose = FALSE)

  imp <- importancia_lgbm(modelo_final)
  imp[, semilla := sem]
  lista_importancia[[j]] <- imp

  prob_semillas[, j] <- predict(modelo_final, X_future)
  rm(modelo_final); gc(verbose = FALSE)

  dt_semilla <- round(as.numeric(Sys.time() - t1, units = "mins"), 2)
  tiempos_semillas[[j]] <- data.table(semilla = sem, minutos = dt_semilla)
  guardar_rds(list(firma = firma_prod, prob = prob_semillas[, j], imp = imp, minutos = dt_semilla), archivo_sem)
  cat("Semilla", sem, "lista en", dt_semilla, "min\n")
}
rm(X_future); gc(full = TRUE, verbose = FALSE)

prob_final <- rowMeans(prob_semillas)
saveRDS(prob_semillas, "prob_202106_por_semilla.rds")

tb_importancia      <- rbindlist(lista_importancia)
tb_importancia_prom <- tb_importancia[, list(
  Gain_prom = mean(Gain), Gain_sd = sd(Gain),
  Cover_prom = mean(Cover), Frequency_prom = mean(Frequency)), by = Feature]
setorder(tb_importancia_prom, -Gain_prom)
fwrite(tb_importancia,      "feature_importance_por_semilla.csv")
fwrite(tb_importancia_prom, "feature_importance_promedio.csv")
fwrite(rbindlist(tiempos_semillas), "tiempos_por_semilla.csv")
marcar_tiempo("produccion_semillerio", t0_prod)

# =============================================================================
# 7. Resultados a reportar
# =============================================================================

auc_rank <- function(y, p) {
  r  <- frank(p, ties.method = "average")
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

gan_cliente     <- ifelse(dfuture_meta$clase_ternaria == "BAJA+2", 1072500, -27500)
gan_max_semilla <- sapply(seq_along(semillas_finales),
  function(j) max(cumsum(gan_cliente[order(-prob_semillas[, j])])))

tb_prediccion <- dfuture_meta[, list(numero_de_cliente, foto_mes, clase_ternaria)]
tb_prediccion[, prob := prob_final]
tb_prediccion[, gan  := ifelse(clase_ternaria == "BAJA+2", 1072500, -27500)]
auc_test <- auc_rank(dfuture_meta$clase01, prob_final)

setorder(tb_prediccion, -prob)
tb_prediccion[, ganancia_acumulada := cumsum(gan)]
tb_prediccion[, pos := sequence(.N)]

ganancia_max <- tb_prediccion[, max(ganancia_acumulada)]
envios_max   <- tb_prediccion[which.max(ganancia_acumulada), pos]

cat("\n================ RESULTADOS ================\n")
cat("Columnas para entrenar:        ", length(campos_buenos), "\n")
cat("AUC en validacion (BO):        ", round(tb_bayesiana[1, metrica], 5), "\n")
cat("AUC en future (ensamble):      ", round(auc_test, 5), "(target BAJA+1 y BAJA+2)\n")
cat("Mejores hiperparametros:        num_iterations =", tb_bayesiana[1, num_iterations],
    "| num_leaves =", tb_bayesiana[1, num_leaves],
    "| min_sum_hessian_in_leaf =", signif(tb_bayesiana[1, min_sum_hessian_in_leaf], 4), "\n")
cat("GANANCIA MAXIMA (ensamble):    ", format(ganancia_max, big.mark = ".", scientific = FALSE), "\n")
cat("CANTIDAD DE ENVIOS (maximo):   ", envios_max, "\n")
cat("Ganancia maxima por semilla:    media", format(round(mean(gan_max_semilla)), big.mark = ".", scientific = FALSE),
    "| desvio", format(round(sd(gan_max_semilla)), big.mark = ".", scientific = FALSE), "\n")

envios    <- sort(unique(c(PARAM$cortes, envios_max)))
tabla_gan <- data.table(
  envios   = envios,
  ganancia = sapply(envios, function(e) tb_prediccion[1:e, sum(gan)]))
tabla_gan[, ganancia_M   := ganancia / 1e6]
tabla_gan[, es_el_maximo := envios == envios_max]
print(tabla_gan)

fwrite(tabla_gan, "ganancia_por_envios.csv")
fwrite(tb_prediccion[, list(pos, prob, gan, ganancia_acumulada)], "curva_ganancia.csv")
fwrite(data.table(
  columnas = length(campos_buenos), auc_validacion_BO = tb_bayesiana[1, metrica], auc_future = auc_test,
  num_iterations = tb_bayesiana[1, num_iterations], num_leaves = tb_bayesiana[1, num_leaves],
  min_sum_hessian_in_leaf = tb_bayesiana[1, min_sum_hessian_in_leaf],
  ganancia_maxima = ganancia_max, envios_en_el_maximo = envios_max), "resumen.csv")
cat("\nArchivos guardados en", getwd(), "\n")

marcar_tiempo("TOTAL", t_inicio_total)
tiempos_tb <- data.table(etapa = names(tiempos), minutos = round(unlist(tiempos), 2))
fwrite(tiempos_tb, "tiempos_ejecucion.csv")
print(tiempos_tb)

cortes_ref <- sort(unique(c(PARAM$cortes, 10600, 12000)))
gan_acum_semilla <- sapply(seq_along(semillas_finales), function(j) {
  cumsum(gan_cliente[order(-prob_semillas[, j])])
})
tabla_ref <- data.table(
  envios          = cortes_ref,
  ensamble_M      = tb_prediccion$ganancia_acumulada[cortes_ref] / 1e6,
  semilla_media_M = sapply(cortes_ref, function(e) mean(gan_acum_semilla[e, ])) / 1e6,
  semilla_sd_M    = sapply(cortes_ref, function(e) sd(gan_acum_semilla[e, ])) / 1e6,
  semilla_min_M   = sapply(cortes_ref, function(e) min(gan_acum_semilla[e, ])) / 1e6,
  semilla_max_M   = sapply(cortes_ref, function(e) max(gan_acum_semilla[e, ])) / 1e6)

sd_ref  <- mean(tabla_ref$semilla_sd_M)
max_ens <- max(tb_prediccion$ganancia_acumulada) / 1e6
cat("Maximo del ensamble:", round(max_ens, 2), "M | desvio medio por semilla:", round(sd_ref, 2), "M\n")
cat("Cortes a menos de 1 desvio del maximo:",
    paste(tabla_ref[ensamble_M >= max_ens - sd_ref, envios], collapse = ", "), "\n\n")
print(tabla_ref[, lapply(.SD, round, 2), .SDcols = names(tabla_ref)])
fwrite(tabla_ref, "tabla_referencia_cortes_fijos.csv")

# guardar grafico
png(paste0("curva_ganancia_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".png"), width = 1000, height = 600)
plot(tb_prediccion$pos, tb_prediccion$ganancia_acumulada / 1e6, type = "l", lwd = 2, col = "#0F7B6C",
     xlab = "Cantidad de envios", ylab = "Ganancia (millones)", main = "Baseline: curva de ganancia en 202106")
abline(v = envios_max, lty = 2, col = "#D9822B")
legend("bottomright", legend = paste0("maximo: ", round(ganancia_max / 1e6, 1), " M con ", envios_max, " envios"), bty = "n")
dev.off()

# el dataset base ya no hace falta (los checkpoints chicos .rds se conservan)
file.remove(archivo_base)
cat("Archivo temporal", archivo_base, "eliminado\n")

# cerrar el sink de texto
sink()
