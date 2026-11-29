# =============================================================================
# EXPERIMENTOS DE MESES DE ENTRENAMIENTO sobre el baseline
#
# Uso (desde esta carpeta):
#   nohup Rscript experimentos.R config_alt1.yaml > output_alt1.log 2>&1 &
#
# Cada experimento se define en el config (experimentos$lista) como
#   meses_train menos los meses de "quitar"   (o la lista exacta "meses").
# Cada "corrida" = (experimento, semilla primigenia) y repite EXACTAMENTE el
# procedimiento de BASELINE_FINAL.R: misma data quality, mismos lags/deltas,
# misma particion 70/30 y undersampling, misma BO, mismo semillerio final.
# Solo cambian los meses de entrenamiento (de la BO y del training final).
# Los lags/deltas se calculan con todos los meses del dataset (como en el
# baseline), asi que un mes de entrenamiento tiene sus lags aunque el mes
# anterior no se use para entrenar.
#
# Con meses_train = 201901..202104, quitar = [] y primigenia 230047 se
# obtiene exactamente el resultado del baseline.
#
# Todo es retomable: si se corta, se relanza el mismo comando y sigue.
# Las corridas ya terminadas se reutilizan entre configs que comparten
# experimentos$nombre, si el experimento tiene los mismos meses y parametros.
#
# Salida: <exp>/<experimentos$nombre>/resultados_<nombre del config>/
#   resumen_por_experimento.csv  promedios por experimento
#   resumen_por_corrida.csv      una fila por (experimento, primigenia)
#   hiperparametros.csv          mejores hiperparametros de cada BO
#   bo_evaluaciones.csv          las evaluaciones de todas las BO
#   por_semilla.csv              ganancia, envios y AUC de cada modelo final
#   ganancia_por_corte_semilla.csv
#   wilcoxon_vs_referencia.csv   Wilcoxon apareado de cada experimento contra la referencia (baseline)
#   friedman.csv, friedman_puestos.csv   test de Friedman global y puesto medio de cada experimento
#   boxplot_ganancia.png, boxplot_auc.png
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("Uso: Rscript experimentos.R <config.yaml>")
archivo_config <- args[1]

paquetes <- c("data.table", "R.utils", "rlist", "bbotk", "mlr3", "mlr3mbo", "mlr3learners", "DiceKriging", "lightgbm", "fst", "yaml", "jsonlite")
faltan <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(faltan) > 0) install.packages(faltan)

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

guardar_rds <- function(obj, archivo) {
  tmp <- paste0(archivo, ".tmp")
  saveRDS(obj, tmp)
  file.rename(tmp, archivo)
}
memoria <- function(etapa) {
  m <- gc(verbose = FALSE)
  cat(sprintf("[memoria] %s: %.2f GB en uso por R\n", etapa, sum(m[, 2]) / 1024))
}
minutos_desde <- function(t0) as.numeric(difftime(Sys.time(), t0, units = "mins"))

# =============================================================================
# Parametros (mismos nombres que el baseline)
# =============================================================================

config <- yaml::read_yaml(archivo_config, eval.expr = TRUE)
nombre_config <- tools::file_path_sans_ext(basename(archivo_config))

PARAM <- list()
PARAM$data_dir <- normalizePath(config$directorios$datasets, mustWork = TRUE)
PARAM$exp_dir  <- normalizePath(config$directorios$exp, mustWork = TRUE)
PARAM$training_pct  <- config$training$training_pct
PARAM$future        <- config$training$future
PARAM$cortes        <- config$training$cortes
PARAM$trainingstrategy$undersampling <- config$training$undersampling
PARAM$hyperparametertuning$iteraciones <- config$bayesian$iteraciones
PARAM$hyperparametertuning$init        <- config$bayesian$init
PARAM$semillas_finales_n <- config$training$semillas_finales
PARAM$lgbm$param_fijos   <- config$lgbm$fijos
PARAM$hypeparametertuning$hs <- do.call(paradox::ps, config$lgbm$hs)
campos_excluidos <- config$training$campos_excluidos

EXP <- list()
EXP$nombre       <- config$experimentos$nombre
EXP$primigenias  <- config$experimentos$semillas_primigenias
EXP$importancia  <- isTRUE(config$experimentos$importancia)
EXP$referencia   <- config$experimentos$referencia
EXP$meses_train  <- sort(config$experimentos$meses_train)

stopifnot(length(EXP$primigenias) >= 1, !anyDuplicated(EXP$primigenias))
stopifnot(length(config$experimentos$lista) >= 1)

n_evals_esperadas <- PARAM$hyperparametertuning$init + PARAM$hyperparametertuning$iteraciones

# cada experimento: meses_train menos "quitar", o la lista exacta "meses"
experimentos <- lapply(config$experimentos$lista, function(x) {
  if (is.null(x$nombre)) stop("Hay un experimento sin 'nombre' en ", archivo_config)
  if (!is.null(x$meses)) {
    m <- sort(unlist(x$meses))
  } else {
    q <- unlist(x$quitar)
    if (length(setdiff(q, EXP$meses_train)) > 0)
      stop("Experimento ", x$nombre, ": quiere quitar meses que no estan en meses_train: ",
           paste(setdiff(q, EXP$meses_train), collapse = ", "))
    m <- setdiff(EXP$meses_train, q)
  }
  if (length(m) == 0) stop("Experimento ", x$nombre, ": se quedo sin meses de entrenamiento")
  if (any(m >= min(PARAM$future))) stop("Experimento ", x$nombre, ": hay meses de entrenamiento >= future")
  list(nombre = x$nombre, meses = m,
       quitados = paste(setdiff(EXP$meses_train, m), collapse = " "))
})
nombres_exp <- sapply(experimentos, `[[`, "nombre")
if (anyDuplicated(nombres_exp)) stop("Hay nombres de experimento repetidos: ", paste(nombres_exp[duplicated(nombres_exp)], collapse = ", "))
if (is.null(EXP$referencia)) EXP$referencia <- nombres_exp[1]
if (!(EXP$referencia %in% nombres_exp)) stop("La referencia '", EXP$referencia, "' no es ninguno de los experimentos de la lista")

# =============================================================================
# Funciones del baseline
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

es_primo <- function(n) {
  if (n %% 2 == 0) return(FALSE)
  all(n %% seq(3, floor(sqrt(n)), by = 2) != 0)
}

auc_rank <- function(y, p) {
  r  <- frank(p, ties.method = "average")
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Igual a lgb.importance() (verificado identico) pero rapido y sin el limite de
# 2^31-1 bytes de los strings de R. Solo se usa si experimentos$importancia = TRUE.
importancia_lgbm <- function(modelo, bloque = 200L) {
  n_iter <- modelo$current_iter()
  extraer <- function(js, clave) {
    m <- regmatches(js, gregexpr(paste0('"', clave, '":[^,}]+'), js, perl = TRUE))[[1L]]
    substring(m, nchar(clave) + 4L)
  }
  partes <- list(); nombres <- NULL
  for (ini in seq(1L, n_iter, by = bloque)) {
    js <- lgb.dump(modelo, num_iteration = min(bloque, n_iter - ini + 1L), start_iteration = ini)
    if (is.null(nombres)) nombres <- jsonlite::fromJSON(regmatches(js, regexpr('\\[[^]]*\\]', js, perl = TRUE))[1L])
    f <- extraer(js, "split_feature"); g <- extraer(js, "split_gain"); n <- extraer(js, "internal_count")
    stopifnot(length(f) == length(g), length(g) == length(n))
    partes[[length(partes) + 1L]] <- data.table(
      split_feature  = nombres[as.integer(f) + 1L],
      split_gain     = as.numeric(jsonlite::fromJSON(paste0("[", paste(g, collapse = ","), "]"))),
      internal_count = as.integer(n))
    rm(js, f, g, n)
  }
  tree_dt <- rbindlist(partes)
  imp <- tree_dt[, list(Gain = sum(split_gain), Cover = sum(internal_count), Frequency = .N), by = "split_feature"]
  setnames(imp, "split_feature", "Feature")
  setorderv(imp, "Gain", order = -1L)
  imp[, `:=`(Gain = Gain / sum(Gain), Cover = Cover / sum(Cover), Frequency = Frequency / sum(Frequency))]
  imp[]
}

# =============================================================================
# Clase ternaria (igual que el baseline, solo si no existe competencia_02.csv)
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

# =============================================================================
# Carpeta de trabajo y log
# =============================================================================

dir_raiz <- file.path(PARAM$exp_dir, EXP$nombre)
dir.create(file.path(dir_raiz, "corridas"), showWarnings = FALSE, recursive = TRUE)
setwd(dir_raiz)
sink(paste0("log_", nombre_config, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"), split = TRUE)

cat("Config:", archivo_config, "\n")
cat("Experimentos:\n")
for (e in experimentos) cat(sprintf("  %-28s %2d meses | quitados: %s\n", e$nombre, length(e$meses), if (e$quitados == "") "-" else e$quitados))
cat("Semillas primigenias:", paste(EXP$primigenias, collapse = ", "), "\n")
cat("Referencia para los tests:", EXP$referencia, "\n")
cat("Corridas totales:", length(experimentos) * length(EXP$primigenias), "\n\n")

# =============================================================================
# Dataset base compartido por todas las corridas (igual que el baseline):
# meses <= max(future), ordenado por cliente y mes, con data quality.
# No depende de los meses de entrenamiento.
# =============================================================================

archivo_base      <- file.path(dir_raiz, "dataset_base.fst")
archivo_base_info <- file.path(dir_raiz, "dataset_base_info.rds")
firma_base <- list(archivo = archivo_ternaria, tam = file.size(archivo_ternaria),
                   future = PARAM$future, excluidos = campos_excluidos)

base_ok <- file.exists(archivo_base) && file.exists(archivo_base_info) &&
  identical(readRDS(archivo_base_info)$firma, firma_base)

if (!base_ok) {
  t0 <- Sys.time()
  dataset <- fread(archivo_ternaria, stringsAsFactors = TRUE)
  dataset <- dataset[foto_mes <= max(PARAM$future)]
  gc(full = TRUE, verbose = FALSE)
  stopifnot("clase_ternaria" %in% colnames(dataset))
  setorder(dataset, numero_de_cliente, foto_mes)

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

  campos_lag <- setdiff(colnames(dataset), campos_excluidos)
  campos_lag <- campos_lag[sapply(dataset[, ..campos_lag], is.numeric)]

  fst::write_fst(dataset, archivo_base)
  guardar_rds(list(firma = firma_base, columnas = colnames(dataset), campos_lag = campos_lag,
                   correcciones = correcciones, n = nrow(dataset)), archivo_base_info)
  rm(dataset); gc(full = TRUE, verbose = FALSE)
  cat(sprintf("Dataset base armado en %.1f min\n", minutos_desde(t0)))
} else {
  cat(">>> Usando el dataset base ya armado\n")
}

info <- readRDS(archivo_base_info)
campos_lag <- info$campos_lag
cat("Variables pasadas a NA por la data quality:", nrow(info$correcciones), "\n")
if (nrow(info$correcciones) > 0) fwrite(info$correcciones, "data_quality_correcciones.csv")

nombres_lag1   <- paste0(campos_lag, "_lag1")
nombres_lag2   <- paste0(campos_lag, "_lag2")
nombres_delta1 <- paste0(campos_lag, "_delta1")
nombres_delta2 <- paste0(campos_lag, "_delta2")
columnas_dataset <- c(info$columnas, nombres_lag1, nombres_lag2,
                      as.vector(rbind(nombres_delta1, nombres_delta2)), "clase01")
stopifnot(!anyDuplicated(columnas_dataset))

meta <- fst::read_fst(archivo_base, columns = c("numero_de_cliente", "foto_mes", "clase_ternaria"),
                      as.data.table = TRUE)
stopifnot(nrow(meta) == info$n)
cli <- meta$numero_de_cliente
sin_lag1 <- which(cli != shift(cli, 1L))
sin_lag2 <- which(cli != shift(cli, 2L))
rm(cli)
meta[, clase01 := ifelse(clase_ternaria %in% c("BAJA+2", "BAJA+1"), 1L, 0L)]
faltan_meses <- setdiff(unlist(lapply(experimentos, `[[`, "meses")), unique(meta$foto_mes))
if (length(faltan_meses) > 0) stop("Estos meses de entrenamiento no estan en el dataset: ", paste(faltan_meses, collapse = ", "))

campos_buenos <- setdiff(c(columnas_dataset, "fold", "azar", "training"),
  c("clase_ternaria", "clase01", "fold", "azar", "training"))
cat("Columnas para entrenar:", length(campos_buenos), "(la diapositiva dice 762)\n")

mapa <- rbind(
  data.table(feature = info$columnas, base = info$columnas, op = "x"),
  data.table(feature = nombres_lag1,   base = campos_lag, op = "lag1"),
  data.table(feature = nombres_lag2,   base = campos_lag, op = "lag2"),
  data.table(feature = nombres_delta1, base = campos_lag, op = "delta1"),
  data.table(feature = nombres_delta2, base = campos_lag, op = "delta2"))
mapa <- mapa[feature %in% campos_buenos]
mapa[, pos := match(feature, campos_buenos)]
stopifnot(nrow(mapa) == length(campos_buenos), !anyNA(mapa$pos), !anyDuplicated(mapa$pos))

# equivalente a data.matrix(dataset[filas, campos_buenos, with = FALSE]) del notebook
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
      v <- switch(ops$op[r], x = x, lag1 = L1, lag2 = L2, delta1 = x - L1, delta2 = x - L2)
      M[, ops$pos[r]] <- as.numeric(v[filas])
    }
  }
  rm(x, L1, L2, v)
  M
}

# el future es el mismo para todas las corridas: se arma una sola vez
filas_future <- which(meta$foto_mes %in% PARAM$future)
dfuture_meta <- meta[filas_future]
X_future     <- construir_matriz(filas_future)
gan_cliente  <- ifelse(dfuture_meta$clase_ternaria == "BAJA+2", 1072500, -27500)
cat("future:", nrow(X_future), "filas x", ncol(X_future), "columnas\n")
memoria("datos comunes listos")

# identifica la configuracion de una corrida (si cambia algo, se rehace)
firma_hs <- list(ids = PARAM$hypeparametertuning$hs$ids(), lower = PARAM$hypeparametertuning$hs$lower,
                 upper = PARAM$hypeparametertuning$hs$upper, class = PARAM$hypeparametertuning$hs$class)
firma_corrida <- function(e, prim) {
  list(meses = sort(e$meses), primigenia = prim, future = PARAM$future,
       undersampling = PARAM$trainingstrategy$undersampling, training_pct = PARAM$training_pct,
       n_evals = n_evals_esperadas, init = PARAM$hyperparametertuning$init,
       fijos = PARAM$lgbm$param_fijos, hs = firma_hs,
       semillas_finales_n = PARAM$semillas_finales_n, campos = campos_buenos, base = firma_base)
}

# =============================================================================
# Una corrida = baseline completo con los meses de e y la semilla primigenia prim
# =============================================================================

correr_corrida <- function(e, prim) {
  dir_c <- file.path(dir_raiz, "corridas", sprintf("%s__p%s", e$nombre, prim))
  dir.create(dir_c, showWarnings = FALSE, recursive = TRUE)
  archivo_res <- file.path(dir_c, "resultado.rds")
  firma <- firma_corrida(e, prim)

  if (file.exists(archivo_res)) {
    res <- readRDS(archivo_res)
    if (identical(res$firma, firma)) {
      cat(sprintf(">>> %s | primigenia %s: ya estaba terminada\n", e$nombre, prim))
      return(invisible(res))
    }
  }

  cat(sprintf("\n================ %s (%d meses: %s a %s) | primigenia %s ================\n",
              e$nombre, length(e$meses), min(e$meses), max(e$meses), prim))
  t_corrida <- Sys.time()
  owd <- setwd(dir_c); on.exit(setwd(owd), add = TRUE)

  # ---- training / validacion (igual que el baseline) ----
  filas_train   <- which(meta$foto_mes %in% e$meses)
  dataset_train <- meta[filas_train]
  print(dataset_train[, .N, list(foto_mes, clase_ternaria)][order(foto_mes, clase_ternaria)])

  particionar(dataset_train,
    division = c(PARAM$training_pct, 100L - PARAM$training_pct),
    agrupa   = "clase_ternaria",
    seed     = prim)

  set.seed(prim, kind = "L'Ecuyer-CMRG")
  dataset_train[, azar    := runif(nrow(dataset_train))]
  dataset_train[, training := 0L]
  dataset_train[
    foto_mes %in% e$meses & fold == 1 &
      (azar <= PARAM$trainingstrategy$undersampling | clase_ternaria %in% c("BAJA+1", "BAJA+2")),
    training := 1L]

  # ---- BO (con checkpoint por evaluacion) ----
  archivo_cache <- "BO_cache.rds"
  cache_bo <- if (file.exists(archivo_cache)) readRDS(archivo_cache) else NULL
  if (!is.null(cache_bo) && !identical(cache_bo$firma, firma)) cache_bo <- NULL
  n_log <- if (file.exists("BO_log.txt")) nrow(fread("BO_log.txt")) else 0L

  bo_completa <- !is.null(cache_bo) && length(cache_bo$evals) == n_evals_esperadas && n_log == n_evals_esperadas

  if (bo_completa) {
    cat(">>> BO ya completa\n")
  } else {
    giter <- 0
    if (!is.null(cache_bo) && length(cache_bo$evals) > 0 && n_log >= length(cache_bo$evals)) {
      k <- length(cache_bo$evals)
      writeLines(readLines("BO_log.txt")[seq_len(k + 1L)], "BO_log.txt")
      cat(">>> Retomando la BO:", k, "de", n_evals_esperadas, "evaluaciones ya hechas\n")
    } else {
      if (file.exists("BO_log.txt"))
        file.rename("BO_log.txt", paste0("BO_log_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))
      cache_bo <- list(firma = firma, evals = list())
      guardar_rds(cache_bo, archivo_cache)
    }

    dtrain <- lgb.Dataset(
      data = construir_matriz(filas_train[dataset_train$training == 1L]),
      label = dataset_train[training == 1L, clase01],
      free_raw_data = FALSE)
    dvalidate <- lgb.Dataset(
      data = construir_matriz(filas_train[dataset_train$fold == 2L]),
      label = dataset_train[fold == 2L, clase01],
      free_raw_data = FALSE)
    cat("dtrain:", nrow(dtrain), "filas | dvalidate:", nrow(dvalidate), "filas |", ncol(dtrain), "columnas\n")
    memoria("matrices de la BO")

    Estimar_lightgbm <- function(xs) {
      flush.console()
      giter <<- giter + 1
      if (giter <= length(cache_bo$evals)) {
        ev <- cache_bo$evals[[giter]]
        if (!identical(ev$xs, xs))
          stop("La BO retomada no coincide con la anterior en la iteracion ", giter,
               ". Borra BO_cache.rds y BO_log.txt de ", dir_c)
        cat("[BO] iter", giter, "recuperada | metrica =", ev$metrica, "\n")
        set.seed(prim, kind = "L'Ecuyer-CMRG")
        return(list(metrica = ev$metrica))
      }
      t0 <- Sys.time()
      param_completo <- modifyList(PARAM$lgbm$param_fijos, xs)
      xx <- copy(param_completo)
      modelo <- lgb.train(data = dtrain, valids = list("val" = dvalidate), param = param_completo)
      xx$iter    <- giter
      xx$metrica <- modelo$best_score
      loguear(xx, "BO_log.txt")
      cache_bo$evals[[giter]] <<- list(xs = xs, metrica = xx$metrica, minutos = minutos_desde(t0))
      guardar_rds(cache_bo, archivo_cache)
      set.seed(prim, kind = "L'Ecuyer-CMRG")
      return(list(metrica = xx$metrica))
    }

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
    optimizer$optimize(instance)
    cat("Evaluaciones de la BO:", nrow(instance$archive$data), "| esperadas:", n_evals_esperadas, "\n")

    rm(dtrain, dvalidate, instance, objective, optimizer); gc(full = TRUE, verbose = FALSE)
  }
  minutos_bo <- sum(sapply(cache_bo$evals, function(ev) ev$minutos))

  # ---- produccion (igual que el baseline) ----
  tb_bayesiana <- fread("BO_log.txt")
  stopifnot(nrow(tb_bayesiana) == n_evals_esperadas)
  setorder(tb_bayesiana, -metrica)
  param_final <- modifyList(PARAM$lgbm$param_fijos, as.list(tb_bayesiana[1]))
  print(tb_bayesiana[1, list(num_iterations, num_leaves, min_sum_hessian_in_leaf, auc_validacion = metrica)])

  set.seed(prim)
  semillas_finales <- integer(0)
  while (length(semillas_finales) < PARAM$semillas_finales_n) {
    cand <- sample(100000:999999, 1)
    if (es_primo(cand) && !(cand %in% semillas_finales)) semillas_finales <- c(semillas_finales, cand)
  }
  cat("Semillas finales:", paste(semillas_finales, collapse = ", "), "\n")

  firma_prod <- list(firma = firma, param_final = param_final)
  prob_semillas <- matrix(NA_real_, nrow = nrow(X_future), ncol = length(semillas_finales))
  filas_sem <- list(); lista_imp <- list()

  for (j in seq_along(semillas_finales)) {
    sem <- semillas_finales[j]
    archivo_sem <- sprintf("semilla_%d.rds", sem)
    if (file.exists(archivo_sem)) {
      ck <- readRDS(archivo_sem)
      if (identical(ck$firma, firma_prod)) {
        prob_semillas[, j] <- ck$prob
        filas_sem[[j]] <- ck$fila
        lista_imp[[j]] <- ck$imp
        cat(sprintf("[produccion] semilla %d (%d/%d) recuperada\n", sem, j, length(semillas_finales)))
        next
      }
    }
    t1 <- Sys.time()
    cat(sprintf("[produccion] semilla %d (%d/%d)...\n", sem, j, length(semillas_finales)))

    set.seed(sem, kind = "L'Ecuyer-CMRG")
    dataset_train[, azar := runif(.N)]
    sel <- dataset_train[, which(azar <= PARAM$trainingstrategy$undersampling | clase_ternaria %in% c("BAJA+1", "BAJA+2"))]
    dtrain_final <- lgb.Dataset(data = construir_matriz(filas_train[sel]), label = dataset_train$clase01[sel])

    param_semilla <- param_final
    param_semilla$seed <- sem
    modelo_final <- lgb.train(data = dtrain_final, param = param_semilla)
    rm(dtrain_final); gc(verbose = FALSE)

    prob <- predict(modelo_final, X_future)
    imp <- NULL
    if (EXP$importancia) { imp <- importancia_lgbm(modelo_final); imp[, semilla := sem] }
    rm(modelo_final); gc(verbose = FALSE)

    gan_acum <- cumsum(gan_cliente[order(-prob)])
    fila <- data.table(semilla = sem,
                       ganancia_max = max(gan_acum), envios_max = which.max(gan_acum),
                       auc = auc_rank(dfuture_meta$clase01, prob),
                       minutos = minutos_desde(t1))
    fila[, (paste0("gan_", PARAM$cortes)) := as.list(gan_acum[pmin(PARAM$cortes, length(gan_acum))])]

    prob_semillas[, j] <- prob
    filas_sem[[j]] <- fila
    lista_imp[[j]] <- imp
    guardar_rds(list(firma = firma_prod, prob = prob, fila = fila, imp = imp), archivo_sem)
    cat(sprintf("  ganancia max %s con %d envios | AUC %.5f | %.1f min\n",
                format(fila$ganancia_max, big.mark = ".", decimal.mark = ","), fila$envios_max, fila$auc, fila$minutos))
  }

  # ---- resultados de la corrida ----
  por_semilla <- rbindlist(filas_sem)
  prob_final  <- rowMeans(prob_semillas)
  gan_ens     <- cumsum(gan_cliente[order(-prob_final)])
  saveRDS(prob_semillas, "prob_future_por_semilla.rds")
  if (EXP$importancia) fwrite(rbindlist(lista_imp), "feature_importance_por_semilla.csv")

  tb_bo <- fread("BO_log.txt")
  res <- list(
    firma = firma,
    corrida = data.table(
      experimento = e$nombre, meses_quitados = e$quitados, n_meses = length(e$meses),
      mes_desde = min(e$meses), mes_hasta = max(e$meses), primigenia = prim,
      auc_validacion_BO = tb_bayesiana[1, metrica],
      num_iterations = tb_bayesiana[1, num_iterations], num_leaves = tb_bayesiana[1, num_leaves],
      min_sum_hessian_in_leaf = tb_bayesiana[1, min_sum_hessian_in_leaf],
      ganancia_media_semillas = mean(por_semilla$ganancia_max), ganancia_sd_semillas = sd(por_semilla$ganancia_max),
      envios_medio_semillas = mean(por_semilla$envios_max),
      auc_media_semillas = mean(por_semilla$auc), auc_sd_semillas = sd(por_semilla$auc),
      ganancia_max_ensamble = max(gan_ens), envios_ensamble = which.max(gan_ens),
      auc_ensamble = auc_rank(dfuture_meta$clase01, prob_final),
      minutos_BO = minutos_bo, minutos_produccion = sum(por_semilla$minutos),
      minutos_total = minutos_bo + sum(por_semilla$minutos)),
    por_semilla = cbind(data.table(experimento = e$nombre, n_meses = length(e$meses), primigenia = prim), por_semilla),
    bo = cbind(data.table(experimento = e$nombre, n_meses = length(e$meses), primigenia = prim),
               tb_bo[, list(iter, num_iterations, num_leaves, min_sum_hessian_in_leaf, metrica)],
               minutos = sapply(cache_bo$evals, function(ev) ev$minutos)))
  guardar_rds(res, archivo_res)
  cat(sprintf(">>> %s | primigenia %s lista en %.1f min (BO %.1f + produccion %.1f)\n",
              e$nombre, prim, minutos_desde(t_corrida), minutos_bo, sum(por_semilla$minutos)))
  invisible(res)
}

# =============================================================================
# Consolidacion de resultados y tests de Wilcoxon
# =============================================================================

consolidar <- function() {
  resultados <- list()
  for (prim in EXP$primigenias) for (e in experimentos) {
    a <- file.path(dir_raiz, "corridas", sprintf("%s__p%s", e$nombre, prim), "resultado.rds")
    if (file.exists(a)) {
      r <- readRDS(a)
      if (identical(r$firma, firma_corrida(e, prim))) resultados[[length(resultados) + 1]] <- r
    }
  }
  if (length(resultados) == 0) return(invisible(NULL))

  dir_out <- file.path(dir_raiz, paste0("resultados_", nombre_config))
  dir.create(dir_out, showWarnings = FALSE)
  orden <- sapply(experimentos, `[[`, "nombre")

  corridas    <- rbindlist(lapply(resultados, `[[`, "corrida"))
  por_semilla <- rbindlist(lapply(resultados, `[[`, "por_semilla"))
  bo          <- rbindlist(lapply(resultados, `[[`, "bo"))
  corridas[, experimento := factor(experimento, levels = orden)]
  por_semilla[, experimento := factor(experimento, levels = orden)]
  bo[, experimento := factor(experimento, levels = orden)]
  setorder(corridas, experimento, primigenia); setorder(por_semilla, experimento, primigenia)

  cols_corte <- grep("^gan_", names(por_semilla), value = TRUE)
  fwrite(corridas, file.path(dir_out, "resumen_por_corrida.csv"))
  fwrite(corridas[, list(experimento, n_meses, mes_desde, mes_hasta, primigenia,
                         num_iterations, num_leaves, min_sum_hessian_in_leaf, auc_validacion_BO)],
         file.path(dir_out, "hiperparametros.csv"))
  fwrite(bo, file.path(dir_out, "bo_evaluaciones.csv"))
  fwrite(por_semilla[, !cols_corte, with = FALSE], file.path(dir_out, "por_semilla.csv"))
  fwrite(por_semilla[, c("experimento", "n_meses", "primigenia", "semilla", cols_corte), with = FALSE],
         file.path(dir_out, "ganancia_por_corte_semilla.csv"))

  # promedios por experimento (sobre todas las semillas de todas las primigenias)
  por_exp <- por_semilla[, list(
    n_corridas = uniqueN(primigenia), n_semillas = .N,
    ganancia_media = mean(ganancia_max), ganancia_sd = sd(ganancia_max), ganancia_mediana = median(ganancia_max),
    envios_medio = mean(envios_max),
    auc_media = mean(auc), auc_sd = sd(auc)), by = list(experimento, n_meses)]
  por_exp <- merge(por_exp, corridas[, list(
    auc_validacion_BO_media = mean(auc_validacion_BO),
    ganancia_ensamble_media = mean(ganancia_max_ensamble), auc_ensamble_media = mean(auc_ensamble),
    minutos_BO_medio = mean(minutos_BO), minutos_produccion_medio = mean(minutos_produccion),
    minutos_total_medio = mean(minutos_total)), by = experimento], by = "experimento")
  setorder(por_exp, experimento)
  fwrite(por_exp, file.path(dir_out, "resumen_por_experimento.csv"))

  # ---------------------------------------------------------------------------
  # Tests estadisticos. Unidad de comparacion ("bloque"):
  #  nivel "semilla":    cada modelo final (primigenia, semilla final): mismos bloques en todos los experimentos
  #  nivel "primigenia": promedio de los modelos de cada primigenia
  # ---------------------------------------------------------------------------
  datos_nivel <- function(metrica, nivel) {
    if (nivel == "semilla") {
      por_semilla[, list(experimento = as.character(experimento),
                         bloque = paste(primigenia, semilla), valor = get(metrica))]
    } else {
      por_semilla[, list(valor = mean(get(metrica))), by = list(experimento, primigenia)][
        , list(experimento = as.character(experimento), bloque = as.character(primigenia), valor)]
    }
  }
  exps <- intersect(orden, as.character(unique(por_semilla$experimento)))

  # Wilcoxon apareado de cada experimento contra la referencia (baseline)
  #  p_bilateral: hay diferencia?   p_mejora: el experimento es MEJOR que la referencia? (unilateral)
  #  Holm corrige por la cantidad de experimentos comparados contra la referencia.
  tests <- list()
  if (EXP$referencia %in% exps && length(exps) >= 2) {
    for (metrica in c("ganancia_max", "auc")) for (nivel in c("semilla", "primigenia")) {
      d <- datos_nivel(metrica, nivel)
      ref <- d[experimento == EXP$referencia, list(bloque, ref = valor)]
      for (ex in setdiff(exps, EXP$referencia)) {
        ab <- merge(d[experimento == ex, list(bloque, x = valor)], ref, by = "bloque")
        x <- ab$x; y <- ab$ref; n <- nrow(ab)
        hay <- n >= 2 && any(x != y)
        tests[[length(tests) + 1]] <- data.table(
          metrica = metrica, nivel = nivel, experimento = ex, referencia = EXP$referencia, n_pares = n,
          media_experimento = mean(x), media_referencia = mean(y),
          diferencia_media = mean(x - y), diferencia_mediana = median(x - y),
          experimento_gana_en = sum(x > y), referencia_gana_en = sum(y > x), empates = sum(x == y),
          p_bilateral = if (hay) suppressWarnings(wilcox.test(x, y, paired = TRUE, exact = FALSE)$p.value) else NA_real_,
          p_mejora    = if (hay) suppressWarnings(wilcox.test(x, y, paired = TRUE, exact = FALSE, alternative = "greater")$p.value) else NA_real_)
      }
    }
    tests <- rbindlist(tests)
    tests[, p_bilateral_holm := p.adjust(p_bilateral, method = "holm"), by = list(metrica, nivel)]
    tests[, p_mejora_holm    := p.adjust(p_mejora,    method = "holm"), by = list(metrica, nivel)]
    tests[, mejora_significativa_05 := !is.na(p_mejora_holm) & p_mejora_holm < 0.05]
    tests[, diferencia_significativa_05 := !is.na(p_bilateral_holm) & p_bilateral_holm < 0.05]
    fwrite(tests, file.path(dir_out, "wilcoxon_vs_referencia.csv"))
  }

  # Friedman global: hay alguna diferencia entre los experimentos?
  # Usa solo los bloques que estan en todos los experimentos ya corridos.
  fried <- list(); puestos <- list()
  if (length(exps) >= 2) {
    for (metrica in c("ganancia_max", "auc")) for (nivel in c("semilla", "primigenia")) {
      d <- datos_nivel(metrica, nivel)[experimento %in% exps]
      M <- as.matrix(dcast(d, bloque ~ experimento, value.var = "valor")[, exps, with = FALSE])
      M <- M[complete.cases(M), , drop = FALSE]
      ft <- if (nrow(M) >= 2) friedman.test(M) else NULL
      fried[[length(fried) + 1]] <- data.table(
        metrica = metrica, nivel = nivel, n_experimentos = ncol(M), n_bloques = nrow(M),
        chi_cuadrado = if (is.null(ft)) NA_real_ else unname(ft$statistic),
        gl = if (is.null(ft)) NA_real_ else unname(ft$parameter),
        p_valor = if (is.null(ft)) NA_real_ else ft$p.value)
      if (nrow(M) >= 1) {
        # puesto de cada experimento dentro de cada bloque (1 = el mejor), promediado
        pu <- t(apply(-M, 1, rank, ties.method = "average"))
        if (ncol(M) == 1) pu <- t(pu)
        puestos[[length(puestos) + 1]] <- data.table(metrica = metrica, nivel = nivel, experimento = exps,
                                                     puesto_medio = colMeans(matrix(pu, ncol = ncol(M))), n_bloques = nrow(M))
      }
    }
    fried <- rbindlist(fried); fried[, significativo_05 := !is.na(p_valor) & p_valor < 0.05]
    fwrite(fried, file.path(dir_out, "friedman.csv"))
    fwrite(rbindlist(puestos), file.path(dir_out, "friedman_puestos.csv"))
  }

  # graficos
  for (m in c("ganancia_max", "auc")) {
    png(file.path(dir_out, paste0("boxplot_", sub("_max", "", m), ".png")), width = 1200, height = 650)
    par(mar = c(9, 7, 3, 1))
    datos_plot <- data.table(experimento = por_semilla$experimento,
                             valor = if (m == "auc") por_semilla$auc else por_semilla$ganancia_max / 1e6)
    boxplot(valor ~ experimento, data = datos_plot, las = 2, xlab = "",
            ylab = if (m == "auc") "AUC en future (por semilla)" else "Ganancia maxima por semilla (millones)",
            col = "#43A07A", main = paste(if (m == "auc") "AUC" else "Ganancia maxima", "por semilla final, por experimento"))
    dev.off()
  }

  cat("\n---------------- resumen por experimento (hasta ahora) ----------------\n")
  print(por_exp[, list(experimento, n_meses, n_corridas, n_semillas,
                       ganancia_media = round(ganancia_media / 1e6, 2), ganancia_sd = round(ganancia_sd / 1e6, 2),
                       auc_media = round(auc_media, 5), ganancia_ensamble = round(ganancia_ensamble_media / 1e6, 2),
                       min_total = round(minutos_total_medio, 1))])
  if (is.data.table(tests) && nrow(tests) > 0) {
    cat("\n---- Wilcoxon vs", EXP$referencia, "(ganancia, nivel semilla) ----\n")
    print(tests[metrica == "ganancia_max" & nivel == "semilla",
                list(experimento, n_pares, diferencia_media_M = round(diferencia_media / 1e6, 2),
                     gana_en = experimento_gana_en, pierde_en = referencia_gana_en,
                     p_mejora_holm = signif(p_mejora_holm, 3), mejora_significativa_05)])
  }
  if (is.data.table(fried) && nrow(fried) > 0) {
    cat("\n---- Friedman global ----\n")
    print(fried[, list(metrica, nivel, n_experimentos, n_bloques, p_valor = signif(p_valor, 3), significativo_05)])
  }
  cat("Resultados en", dir_out, "\n\n")
  invisible(NULL)
}

# =============================================================================
# Loop principal: primero todas los experimentos con la 1ra primigenia, despues
# con la 2da, etc. (asi los resultados parciales ya sirven para comparar)
# =============================================================================

t_total <- Sys.time()
for (prim in EXP$primigenias) {
  for (e in experimentos) {
    correr_corrida(e, prim)
    consolidar()
  }
}
cat(sprintf("\nTODO TERMINADO en %.1f min\n", minutos_desde(t_total)))
sink()
