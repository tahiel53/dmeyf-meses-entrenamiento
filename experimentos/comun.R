# =============================================================================
# Funciones comunes: lectura del config de experimentos, metricas de ganancia
# (cruda y suavizada, por semilla y del ensamble), tests estadisticos y
# consolidacion de resultados.
#
# Lo usan:
#   experimentos_meses/experimentos/post_ensamble.R        (salida del baseline viejo)
#   experimentos_meses_nuevo/experimentos/experimentos_nuevo.R y consolidar.R
# Las dos copias de este archivo son identicas.
# =============================================================================

GANANCIA_ACIERTO <- 1072500    # BAJA+2 contactado
GANANCIA_ERROR   <- -27500     # cualquier otro contactado

`%||%` <- function(a, b) if (is.null(a)) b else a

guardar_rds <- function(obj, archivo) {
  tmp <- paste0(archivo, ".tmp_", Sys.info()[["nodename"]], "_", Sys.getpid())
  saveRDS(obj, tmp)
  file.rename(tmp, archivo)
}
minutos_desde <- function(t0) as.numeric(difftime(Sys.time(), t0, units = "mins"))

abrir_png <- function(archivo, width, height) {
  tipo <- if (Sys.info()[["sysname"]] == "Darwin") "quartz" else if (capabilities("cairo")) "cairo" else NULL
  if (is.null(tipo)) png(archivo, width = width, height = height) else png(archivo, width = width, height = height, type = tipo)
}

# -----------------------------------------------------------------------------
# Config de experimentos
# -----------------------------------------------------------------------------
leer_config <- function(archivo_config) {
  config <- yaml::read_yaml(archivo_config, eval.expr = TRUE)
  EXP <- list()
  EXP$nombre      <- config$experimentos$nombre
  EXP$primigenias <- config$experimentos$semillas_primigenias
  EXP$importancia <- isTRUE(config$experimentos$importancia)
  EXP$referencia  <- config$experimentos$referencia
  EXP$meses_train <- sort(config$experimentos$meses_train)
  EXP$ventana     <- as.integer(config$experimentos$ventana_suavizado %||% 1001L)
  if (is.null(EXP$nombre)) stop("Falta experimentos$nombre en ", archivo_config)
  stopifnot(length(EXP$primigenias) >= 1, !anyDuplicated(EXP$primigenias))
  stopifnot(length(config$experimentos$lista) >= 1)
  future <- config$training$future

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
    if (any(m >= min(future))) stop("Experimento ", x$nombre, ": hay meses de entrenamiento >= future")
    list(nombre = x$nombre, meses = m,
         quitados = paste(setdiff(EXP$meses_train, m), collapse = " "))
  })
  nombres_exp <- sapply(experimentos, `[[`, "nombre")
  if (anyDuplicated(nombres_exp)) stop("Hay nombres de experimento repetidos: ", paste(nombres_exp[duplicated(nombres_exp)], collapse = ", "))
  if (is.null(EXP$referencia)) EXP$referencia <- nombres_exp[1]
  if (!(EXP$referencia %in% nombres_exp)) stop("La referencia '", EXP$referencia, "' no es ninguno de los experimentos de la lista")

  list(config = config, EXP = EXP, experimentos = experimentos, nombres_exp = nombres_exp,
       nombre_config = tools::file_path_sans_ext(basename(archivo_config)))
}

# -----------------------------------------------------------------------------
# Metricas
# -----------------------------------------------------------------------------
auc_rank <- function(y, p) {
  r  <- data.table::frank(p, ties.method = "average")
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Curva de ganancia ordenando por probabilidad descendente (orden estable, igual a
# setorder(tb, -prob) del baseline nuevo) y su version suavizada: media movil
# centrada de 'ventana' envios, exactamente como el baseline nuevo:
#   frollmean(ganancia_acumulada, n = 1001, align = "center", na.rm = TRUE)
curva_ganancia <- function(prob, gan_cliente, ventana) {
  ga <- cumsum(gan_cliente[order(-prob)])
  suave <- data.table::frollmean(ga, n = ventana, align = "center", na.rm = TRUE)
  list(ga = ga, suave = suave)
}

metricas_prob <- function(prob, gan_cliente, clase01, ventana, cortes) {
  cg <- curva_ganancia(prob, gan_cliente, ventana)
  n <- length(cg$ga)
  list(curva = cg,
       fila = data.table::data.table(
         ganancia_suave = max(cg$suave, na.rm = TRUE), envios_suave = which.max(cg$suave),
         ganancia_max = max(cg$ga), envios_max = which.max(cg$ga),
         auc = auc_rank(clase01, prob)),
       cortes = data.table::data.table(envios = cortes, ganancia = cg$ga[pmin(cortes, n)],
                                       ganancia_suave = cg$suave[pmin(cortes, n)]))
}

# -----------------------------------------------------------------------------
# Tests estadisticos
# valores: data.table(metrica, nivel, experimento, bloque, valor)
# -----------------------------------------------------------------------------
tests_estadisticos <- function(valores, exps, referencia) {
  wil <- list(); fried <- list(); puestos <- list()
  combos <- unique(valores[, list(metrica, nivel)])
  for (k in seq_len(nrow(combos))) {
    met <- combos$metrica[k]; niv <- combos$nivel[k]
    d <- valores[metrica == met & nivel == niv & experimento %in% exps]

    # Wilcoxon apareado de cada experimento contra la referencia
    if (referencia %in% d$experimento) {
      ref <- d[experimento == referencia, list(bloque, ref = valor)]
      for (ex in setdiff(exps, referencia)) {
        ab <- merge(d[experimento == ex, list(bloque, x = valor)], ref, by = "bloque")
        if (nrow(ab) == 0) next
        x <- ab$x; y <- ab$ref; n <- nrow(ab)
        hay <- n >= 2 && any(x != y)
        wil[[length(wil) + 1]] <- data.table(
          metrica = met, nivel = niv, experimento = ex, referencia = referencia, n_pares = n,
          media_experimento = mean(x), media_referencia = mean(y),
          diferencia_media = mean(x - y), diferencia_mediana = median(x - y),
          experimento_gana_en = sum(x > y), referencia_gana_en = sum(y > x), empates = sum(x == y),
          # wilcox.test por defecto: exacto si no hay empates (n < 50), si no aproximacion normal
          p_bilateral = if (hay) suppressWarnings(wilcox.test(x, y, paired = TRUE)$p.value) else NA_real_,
          p_mejora    = if (hay) suppressWarnings(wilcox.test(x, y, paired = TRUE, alternative = "greater")$p.value) else NA_real_)
      }
    }

    # Friedman global, con los bloques que estan en todos los experimentos
    ex_ok <- intersect(exps, unique(d$experimento))
    if (length(ex_ok) >= 2) {
      M <- as.matrix(dcast(d, bloque ~ experimento, value.var = "valor")[, ex_ok, with = FALSE])
      M <- M[complete.cases(M), , drop = FALSE]
      ft <- if (nrow(M) >= 2) friedman.test(M) else NULL
      fried[[length(fried) + 1]] <- data.table(
        metrica = met, nivel = niv, n_experimentos = ncol(M), n_bloques = nrow(M),
        chi_cuadrado = if (is.null(ft)) NA_real_ else unname(ft$statistic),
        gl = if (is.null(ft)) NA_real_ else unname(ft$parameter),
        p_valor = if (is.null(ft)) NA_real_ else ft$p.value)
      if (nrow(M) >= 1) {
        pu <- matrix(t(apply(-M, 1, rank, ties.method = "average")), ncol = ncol(M))
        puestos[[length(puestos) + 1]] <- data.table(metrica = met, nivel = niv, experimento = ex_ok,
                                                     puesto_medio = colMeans(pu), n_bloques = nrow(M))
      }
    }
  }
  wil <- rbindlist(wil); fried <- rbindlist(fried); puestos <- rbindlist(puestos)
  if (nrow(wil) > 0) {
    wil[, p_bilateral_holm := p.adjust(p_bilateral, method = "holm"), by = list(metrica, nivel)]
    wil[, p_mejora_holm    := p.adjust(p_mejora,    method = "holm"), by = list(metrica, nivel)]
    wil[, mejora_significativa_05_sin_ajuste := !is.na(p_mejora) & p_mejora < 0.05]
    wil[, mejora_significativa_05_holm := !is.na(p_mejora_holm) & p_mejora_holm < 0.05]
    wil[, diferencia_significativa_05_sin_ajuste := !is.na(p_bilateral) & p_bilateral < 0.05]
    wil[, diferencia_significativa_05_holm := !is.na(p_bilateral_holm) & p_bilateral_holm < 0.05]
    setcolorder(wil, c("metrica", "nivel", "experimento", "referencia", "n_pares", "media_experimento", "media_referencia",
                       "diferencia_media", "diferencia_mediana", "experimento_gana_en", "referencia_gana_en", "empates",
                       "p_mejora", "p_mejora_holm", "mejora_significativa_05_sin_ajuste", "mejora_significativa_05_holm",
                       "p_bilateral", "p_bilateral_holm", "diferencia_significativa_05_sin_ajuste", "diferencia_significativa_05_holm"))
  }
  if (nrow(fried) > 0) fried[, significativo_05 := !is.na(p_valor) & p_valor < 0.05]
  list(wilcoxon = wil, friedman = fried, puestos = puestos)
}

# -----------------------------------------------------------------------------
# Consolidacion
#
# corridas: lista con una entrada por (experimento, primigenia) terminada:
#   info      data.table de 1 fila: experimento, meses_quitados, n_meses, mes_desde, mes_hasta,
#             primigenia, auc_validacion_BO, num_iterations, num_leaves, min_sum_hessian_in_leaf,
#             minutos_BO, minutos_produccion, minutos_total (y opcionalmente host, cpus)
#   semillas  semillas finales (en el orden de las columnas de prob)
#   minutos_semilla
#   prob      matriz (clientes del future x semillas)
#   bo        data.table con las evaluaciones de la BO
# future: data.table con clase_ternaria y clase01 en el orden de las filas de prob
# -----------------------------------------------------------------------------
consolidar_corridas <- function(corridas, orden, referencia, future, ventana, cortes, dir_out,
                                titulo = "") {
  dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)
  gan_cliente <- ifelse(future$clase_ternaria == "BAJA+2", GANANCIA_ACIERTO, GANANCIA_ERROR)
  clase01 <- future$clase01

  filas_corrida <- list(); filas_sem <- list(); filas_cortes <- list(); bo <- list(); curvas <- list()
  for (cr in corridas) {
    stopifnot(nrow(cr$prob) == length(gan_cliente), ncol(cr$prob) == length(cr$semillas))
    ex <- cr$info$experimento; prim <- cr$info$primigenia

    ps <- lapply(seq_along(cr$semillas), function(j) {
      m <- metricas_prob(cr$prob[, j], gan_cliente, clase01, ventana, cortes)
      cbind(data.table(experimento = ex, n_meses = cr$info$n_meses, primigenia = prim,
                       semilla = cr$semillas[j]), m$fila, minutos = cr$minutos_semilla[j])
    })
    ps <- rbindlist(ps)
    ens <- metricas_prob(rowMeans(cr$prob), gan_cliente, clase01, ventana, cortes)

    fila <- cbind(cr$info[, list(experimento, meses_quitados, n_meses, mes_desde, mes_hasta, primigenia,
                                 auc_validacion_BO, num_iterations, num_leaves, min_sum_hessian_in_leaf)],
      data.table(
        ganancia_suave_ensamble = ens$fila$ganancia_suave, envios_suave_ensamble = ens$fila$envios_suave,
        ganancia_max_ensamble = ens$fila$ganancia_max, envios_max_ensamble = ens$fila$envios_max,
        auc_ensamble = ens$fila$auc,
        ganancia_suave_media_semillas = mean(ps$ganancia_suave), ganancia_suave_sd_semillas = sd(ps$ganancia_suave),
        ganancia_max_media_semillas = mean(ps$ganancia_max), ganancia_max_sd_semillas = sd(ps$ganancia_max),
        auc_media_semillas = mean(ps$auc), auc_sd_semillas = sd(ps$auc)),
      cr$info[, intersect(c("minutos_BO", "minutos_produccion", "minutos_total", "host", "cpus"), names(cr$info)), with = FALSE])

    filas_corrida[[length(filas_corrida) + 1]] <- fila
    filas_sem[[length(filas_sem) + 1]] <- ps
    filas_cortes[[length(filas_cortes) + 1]] <- cbind(data.table(experimento = ex, primigenia = prim), ens$cortes)
    bo[[length(bo) + 1]] <- cr$bo
    curvas[[length(curvas) + 1]] <- data.table(experimento = ex, primigenia = prim,
                                               envios = seq_along(ens$curva$suave), suave = ens$curva$suave)
  }

  fac <- function(dt) { dt[, experimento := factor(experimento, levels = orden)]; dt }
  por_corrida <- fac(rbindlist(filas_corrida, fill = TRUE)); setorder(por_corrida, experimento, primigenia)
  por_semilla <- fac(rbindlist(filas_sem));                  setorder(por_semilla, experimento, primigenia)
  por_cortes  <- fac(rbindlist(filas_cortes));               setorder(por_cortes, experimento, primigenia, envios)
  bo          <- rbindlist(bo, fill = TRUE)
  curvas      <- fac(rbindlist(curvas))

  fwrite(por_corrida, file.path(dir_out, "resumen_por_corrida.csv"))
  fwrite(por_semilla, file.path(dir_out, "por_semilla.csv"))
  fwrite(por_cortes,  file.path(dir_out, "ganancia_por_corte_ensamble.csv"))
  fwrite(por_corrida[, list(experimento, n_meses, mes_desde, mes_hasta, primigenia,
                            num_iterations, num_leaves, min_sum_hessian_in_leaf, auc_validacion_BO)],
         file.path(dir_out, "hiperparametros.csv"))
  if (nrow(bo) > 0) fwrite(bo, file.path(dir_out, "bo_evaluaciones.csv"))

  # promedios por experimento
  por_exp <- por_corrida[, list(
    n_corridas = .N,
    ganancia_suave_ensamble_media = mean(ganancia_suave_ensamble), ganancia_suave_ensamble_sd = sd(ganancia_suave_ensamble),
    envios_suave_ensamble_medio = mean(envios_suave_ensamble),
    ganancia_max_ensamble_media = mean(ganancia_max_ensamble),
    auc_ensamble_media = mean(auc_ensamble), auc_ensamble_sd = sd(auc_ensamble),
    auc_validacion_BO_media = mean(auc_validacion_BO),
    minutos_BO_medio = mean(minutos_BO), minutos_produccion_medio = mean(minutos_produccion),
    minutos_total_medio = mean(minutos_total)), by = list(experimento, n_meses)]
  por_exp <- merge(por_exp, por_semilla[, list(
    n_semillas = .N,
    ganancia_suave_semilla_media = mean(ganancia_suave), ganancia_suave_semilla_sd = sd(ganancia_suave),
    ganancia_max_semilla_media = mean(ganancia_max), ganancia_max_semilla_sd = sd(ganancia_max),
    auc_semilla_media = mean(auc), auc_semilla_sd = sd(auc)), by = experimento], by = "experimento")
  setorder(por_exp, experimento)
  fwrite(por_exp, file.path(dir_out, "resumen_por_experimento.csv"))

  # tests: nivel ensamble (bloque = primigenia), semilla (bloque = modelo final) y
  # primigenia (promedio de los modelos de cada primigenia)
  valores <- rbind(
    melt(por_corrida[, list(experimento = as.character(experimento), bloque = as.character(primigenia),
                            ganancia_suave = ganancia_suave_ensamble, ganancia_max = ganancia_max_ensamble, auc = auc_ensamble)],
         id.vars = c("experimento", "bloque"), variable.name = "metrica", value.name = "valor")[, nivel := "ensamble"],
    melt(por_semilla[, list(experimento = as.character(experimento), bloque = paste(primigenia, semilla),
                            ganancia_suave, ganancia_max, auc)],
         id.vars = c("experimento", "bloque"), variable.name = "metrica", value.name = "valor")[, nivel := "semilla"],
    melt(por_semilla[, list(ganancia_suave = mean(ganancia_suave), ganancia_max = mean(ganancia_max), auc = mean(auc)),
                     by = list(experimento = as.character(experimento), bloque = as.character(primigenia))],
         id.vars = c("experimento", "bloque"), variable.name = "metrica", value.name = "valor")[, nivel := "primigenia"])
  valores[, metrica := as.character(metrica)]
  exps <- intersect(orden, unique(valores$experimento))
  tt <- tests_estadisticos(valores, exps, referencia)
  if (nrow(tt$wilcoxon) > 0) fwrite(tt$wilcoxon, file.path(dir_out, "wilcoxon_vs_referencia.csv"))
  if (nrow(tt$friedman) > 0) fwrite(tt$friedman, file.path(dir_out, "friedman.csv"))
  if (nrow(tt$puestos) > 0)  fwrite(tt$puestos,  file.path(dir_out, "friedman_puestos.csv"))

  # graficos
  graficar_puntos <- function(archivo, dt, ylab, main) {
    abrir_png(archivo, 1200, 650)
    par(mar = c(9, 7, 3, 1))
    boxplot(valor ~ experimento, data = dt, las = 2, xlab = "", ylab = ylab, col = "#43A07A33",
            border = "#2E6B52", main = main, outline = FALSE)
    stripchart(valor ~ experimento, data = dt, vertical = TRUE, add = TRUE, pch = 19,
               col = "#2E6B52", method = "jitter", jitter = 0.08)
    dev.off()
  }
  graficar_puntos(file.path(dir_out, "boxplot_ganancia_suave_ensamble.png"),
                  por_corrida[, list(experimento, valor = ganancia_suave_ensamble / 1e6)],
                  "Ganancia suavizada del ensamble (millones)",
                  paste0("Ganancia maxima suavizada (ventana ", ventana, ") del ensamble, un punto por primigenia"))
  graficar_puntos(file.path(dir_out, "boxplot_ganancia_suave_semilla.png"),
                  por_semilla[, list(experimento, valor = ganancia_suave / 1e6)],
                  "Ganancia suavizada por modelo (millones)",
                  paste0("Ganancia maxima suavizada (ventana ", ventana, ") de cada modelo final"))
  graficar_puntos(file.path(dir_out, "boxplot_auc_ensamble.png"),
                  por_corrida[, list(experimento, valor = auc_ensamble)],
                  "AUC del ensamble en future", "AUC del ensamble, un punto por primigenia")

  # curva de ganancia suavizada del ensamble (promedio de las primigenias)
  cm <- curvas[, list(suave = mean(suave)), by = list(experimento, envios)][!is.na(suave)]
  cm <- cm[envios <= 30000]
  if (nrow(cm) > 0) {
    abrir_png(file.path(dir_out, "curva_ganancia_suave_ensamble.png"), 1200, 700)
    par(mar = c(5, 6, 3, 1))
    exs <- levels(droplevels(cm$experimento))
    cols <- grDevices::hcl.colors(length(exs), "Dark 3")
    plot(NA, xlim = range(cm$envios), ylim = range(cm$suave / 1e6), xlab = "Cantidad de envios",
         ylab = "Ganancia suavizada (millones)",
         main = paste0("Curva de ganancia suavizada del ensamble (promedio de las primigenias)"))
    for (i in seq_along(exs)) {
      d <- cm[experimento == exs[i]]
      lines(d$envios, d$suave / 1e6, col = cols[i], lwd = if (exs[i] == referencia) 3.5 else 1.8)
    }
    legend("bottomright", legend = exs, col = cols, lwd = ifelse(exs == referencia, 3.5, 1.8), bty = "n", cex = 0.9)
    dev.off()
  }

  # resumen por pantalla, que tambien queda guardado en resumen_tests.txt
  archivo_resumen <- file.path(dir_out, "resumen_tests.txt")
  sink(archivo_resumen, split = TRUE)
  on.exit(if (sink.number() > 0) sink(), add = TRUE)
  old_width <- options(width = 250); on.exit(options(old_width), add = TRUE)
  cat("\n================", titulo, "================\n")
  cat("Generado:", format(Sys.time(), "%Y-%m-%d %H:%M"), "| corridas:", nrow(por_corrida), "\n")
  cat("Ventana de suavizado:", ventana, "envios | referencia:", referencia, "\n")
  print(por_exp[, list(experimento, n_meses, n_corridas,
                       gan_suave_ens_M = round(ganancia_suave_ensamble_media / 1e6, 2),
                       sd_M = round(ganancia_suave_ensamble_sd / 1e6, 2),
                       envios = round(envios_suave_ensamble_medio),
                       auc_ens = round(auc_ensamble_media, 5),
                       gan_suave_semilla_M = round(ganancia_suave_semilla_media / 1e6, 2),
                       min_total = round(minutos_total_medio, 1))])
  if (nrow(tt$wilcoxon) > 0) {
    for (met in c("ganancia_suave", "ganancia_max", "auc")) for (niv in c("ensamble", "semilla", "primigenia")) {
      w <- tt$wilcoxon[metrica == met & nivel == niv]
      if (nrow(w) == 0) next
      es_gan <- met != "auc"
      cat("\n---- Wilcoxon vs", referencia, "|", met, "| nivel", niv, "----\n")
      print(w[, list(experimento, n_pares,
                     diferencia_media = if (es_gan) round(diferencia_media / 1e6, 2) else signif(diferencia_media, 3),
                     gana_en = experimento_gana_en, pierde_en = referencia_gana_en,
                     p_mejora = signif(p_mejora, 3), p_mejora_holm = signif(p_mejora_holm, 3),
                     p_bilateral = signif(p_bilateral, 3), p_bilateral_holm = signif(p_bilateral_holm, 3))])
      if (es_gan) cat("(diferencia_media en millones)\n")
    }
    if (max(tt$wilcoxon[nivel == "ensamble", n_pares]) < 6)
      cat("(nivel ensamble: con menos de 6 primigenias el Wilcoxon no puede dar p < 0.05)\n")
  }
  if (nrow(tt$friedman) > 0) {
    cat("\n---- Friedman global ----\n")
    print(tt$friedman[, list(metrica, nivel, n_experimentos, n_bloques, p_valor = signif(p_valor, 3), significativo_05)])
  }
  cat("Resultados en", dir_out, "\n\n")
  sink()
  invisible(list(por_corrida = por_corrida, por_semilla = por_semilla, por_experimento = por_exp, tests = tt))
}
