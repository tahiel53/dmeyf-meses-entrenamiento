# =============================================================================
# Graficos y tablas de la presentacion (experimentos de meses de entrenamiento)
#
# Lee las corridas terminadas de exp/drop_ultimos_meses/corridas/ (no entrena nada)
# y genera en esta carpeta:
#   figuras/  esquemas de meses, boxplots (ensamble y semillas), diferencias pareadas,
#             curvas de ganancia suavizada, tiempo de computo relativo
#   tablas/   resumen por experimento, por corrida, Wilcoxon, envios, tiempos
#
# Uso (desde cualquier carpeta):
#   Rscript analisis_presentacion.R                       # usa ../exp/drop_ultimos_meses
#   Rscript analisis_presentacion.R /ruta/a/drop_ultimos_meses
#
# Usa solo las corridas terminadas: se puede volver a correr cuando haya mas.
# Metrica principal: ganancia maxima de la curva SUAVIZADA (media movil centrada de
# 1001 envios) del ENSAMBLE de los 10 modelos de cada corrida, como el baseline nuevo.
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

dir_script <- local({
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(a) == 0) getwd() else dirname(normalizePath(sub("^--file=", "", a[1])))
})
args <- commandArgs(trailingOnly = TRUE)
dir_exp <- if (length(args) >= 1) args[1] else file.path(dir_script, "..", "exp", "drop_ultimos_meses")
dir_exp <- normalizePath(dir_exp, mustWork = TRUE)
dir_fig <- file.path(dir_script, "figuras"); dir_tab <- file.path(dir_script, "tablas")
dir.create(dir_fig, showWarnings = FALSE); dir.create(dir_tab, showWarnings = FALSE)

GANANCIA_ACIERTO <- 1072500; GANANCIA_ERROR <- -27500
VENTANA <- 1001L
UNDERSAMPLING <- 0.1
REF <- "hasta_202104"

# ---- experimentos y familias -------------------------------------------------
EXPS <- data.table(
  experimento = c("hasta_202104", "hasta_202103", "hasta_202102", "hasta_202101", "hasta_202012",
                  "hasta_202011", "hasta_202010", "sin_covid_aspo", "sin_baja_prop_bajas"),
  etiqueta = c("Baseline", "hasta 202103", "hasta 202102", "hasta 202101", "hasta 202012",
               "hasta 202011", "hasta 202010", "Sin ASPO", "Sin baja prop. bajas"),
  n_meses = c(28L, 27L, 26L, 25L, 24L, 23L, 22L, 18L, 15L))
EXPS[, etiqueta_n := paste0(etiqueta, "\n(", n_meses, " meses)")]
FAM_ULTIMOS <- EXPS$experimento[1:7]
FAM_DROPS   <- c("hasta_202104", "sin_covid_aspo", "sin_baja_prop_bajas")
# experimentos con ganancia similar o mejor que el baseline (para curvas y tiempos)
SIMILARES   <- c("hasta_202104", "hasta_202103", "hasta_202102", "hasta_202101", "sin_covid_aspo", "sin_baja_prop_bajas")

meses_todos <- c(sprintf("2019%02d", 1:12), sprintf("2020%02d", 1:12), sprintf("2021%02d", 1:8))
train_todo  <- as.integer(meses_todos[meses_todos <= "202104"])
quitar_de <- list(
  hasta_202104 = integer(0), hasta_202103 = 202104L, hasta_202102 = c(202103L, 202104L),
  hasta_202101 = c(202102L, 202103L, 202104L), hasta_202012 = c(202101L, 202102L, 202103L, 202104L),
  hasta_202011 = c(202012L, 202101L, 202102L, 202103L, 202104L),
  hasta_202010 = c(202011L, 202012L, 202101L, 202102L, 202103L, 202104L),
  sin_covid_aspo = 202003:202012,
  sin_baja_prop_bajas = c(202002:202012, 202101L, 202102L))
meses_de <- lapply(quitar_de, function(q) setdiff(train_todo, q))

# ---- colores (paleta de la presentacion) ---------------------------------------
COL_TXT <- "#2A2E37"; COL_GRIS <- "#9AA0AB"; COL_ACENTO <- "#D63C1E"; COL_GRILLA <- "#E6E8EC"
COL_PRIM <- c("370003" = "#1F6F8B", "370009" = "#E69F00", "370021" = "#43A07A",
              "370033" = "#B5487A", "370057" = "#56B4E9", "370061" = "#7A5C2E")
tema <- theme_minimal(base_size = 15, base_family = "Helvetica") +
  theme(text = element_text(color = COL_TXT), axis.text = element_text(color = COL_TXT),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(color = COL_GRILLA),
        plot.title = element_text(face = "bold", size = 17), plot.subtitle = element_text(color = "#5A606B", size = 13),
        plot.caption = element_text(color = "#5A606B", size = 10.5, hjust = 0),
        legend.position = "bottom", plot.background = element_rect(fill = "white", color = NA))
guardar <- function(p, nombre, w = 12, h = 6.6) {
  ggsave(file.path(dir_fig, nombre), p, width = w, height = h, dpi = 200, bg = "white")
}

# =============================================================================
# 1. ESQUEMAS DE MESES (mismo estilo que las diapositivas)
# =============================================================================
esquema <- function(archivo, secciones) {
  c_train <- "#43A07A"; c_no <- "#ECEAE6"; c_gap <- "#E0A33A"; c_test <- "#D6524A"; c_fut <- "#8E8E93"
  color_mes <- function(mes, m) {
    if (mes == "202105") return(c_gap)
    if (mes == "202106") return(c_test)
    if (mes >= "202107") return(c_fut)
    if (as.integer(mes) %in% m) c_train else c_no
  }
  items <- list()
  for (s in secciones) {
    items[[length(items) + 1]] <- list(tipo = "titulo", s = s)
    for (f in s$filas) items[[length(items) + 1]] <- list(tipo = "fila", f = f, alto = if (is.null(f$sub)) 1 else 1.45)
  }
  alturas <- sapply(items, function(it) if (it$tipo == "titulo") 1.25 else it$alto)
  total <- sum(alturas) + 3.2
  nm <- length(meses_todos)
  png(file.path(dir_fig, archivo), width = 1806, height = round(52 * total), res = 150,
      type = if (capabilities("aqua")) "quartz" else "cairo")
  par(mar = c(0, 0, 0, 0), family = "sans")
  plot.new(); plot.window(xlim = c(-12.5, nm + 0.3), ylim = c(-2.6, sum(alturas) + 1.3), xaxs = "i", yaxs = "i")
  yt <- sum(alturas) + 0.55
  text(c(6, 18, 28), yt, c("2019", "2020", "2021"), font = 2, cex = 1.25, col = "#444444")
  segments(c(12, 24), yt - 0.35, c(12, 24), yt + 0.35, lwd = 3, col = "#444444")
  y <- sum(alturas)
  for (i in seq_along(items)) {
    it <- items[[i]]; h <- alturas[i]
    if (it$tipo == "titulo") {
      text(-12.3, y - 0.55, it$s$titulo, adj = c(0, 0.5), font = 2, cex = 1.15, col = it$s$col)
      segments(-12.3, y - 1.05, nm, y - 1.05, col = it$s$col, lwd = 1.2)
    } else {
      f <- it$f; yc <- y - h / 2
      etiqueta <- sprintf("%s  (%d)", f$nombre, length(f$m))
      if (is.null(f$sub)) {
        text(-0.4, yc, etiqueta, adj = c(1, 0.5), font = 2, cex = 1.0, col = "#222222")
      } else {
        text(-0.4, yc + 0.2, etiqueta, adj = c(1, 0.5), font = 2, cex = 1.0, col = "#222222")
        text(-0.4, yc - 0.38, f$sub, adj = c(1, 0.5), cex = 0.78, col = "#555555")
      }
      pad <- 0.08; hb <- min(h, 1) - 0.16
      for (j in seq_len(nm)) rect(j - 1 + pad, yc - hb / 2, j - pad, yc + hb / 2, col = color_mes(meses_todos[j], f$m), border = NA)
    }
    y <- y - h
  }
  text(seq_len(nm) - 0.5, -0.45, substr(meses_todos, 5, 6), cex = 0.85, col = "#444444")
  ley <- list(c(c_train, "entrena"), c(c_no, "no entra"), c(c_gap, "gap (202105)"), c(c_test, "test (202106)"), c(c_fut, "futuro"))
  xl <- -12.3
  for (l in ley) {
    rect(xl, -1.95, xl + 0.8, -1.35, col = l[1], border = NA)
    text(xl + 1.1, -1.65, l[2], adj = c(0, 0.5), cex = 0.9, col = "#444444")
    xl <- xl + 1.1 + strwidth(l[2], cex = 0.9) + 1.6
  }
  invisible(dev.off())
}
fila <- function(ex, nombre, sub = NULL) list(nombre = nombre, sub = sub, m = meses_de[[ex]])
ref_sec <- list(titulo = "Referencia", col = "#333333",
                filas = list(list(nombre = "baseline", sub = "todo hasta 202104", m = train_todo)))

esquema("esquema_1_sacar_ultimos_meses.png", list(ref_sec,
  list(titulo = "Sacando los últimos meses de a uno (hasta 202010)", col = "#1F6F8B", filas = list(
    fila("hasta_202103", "hasta_202103"), fila("hasta_202102", "hasta_202102"), fila("hasta_202101", "hasta_202101"),
    fila("hasta_202012", "hasta_202012"), fila("hasta_202011", "hasta_202011"), fila("hasta_202010", "hasta_202010")))))
esquema("esquema_2_aspo_prop_bajas.png", list(ref_sec,
  list(titulo = "Drops de meses con contexto especial", col = "#A0522D", filas = list(
    fila("sin_covid_aspo", "sin_covid_aspo", "sin 202003 a 202012"),
    fila("sin_baja_prop_bajas", "sin_baja_prop_bajas", "sin 202002 a 202102")))))
ultimos <- function(k) tail(train_todo, k)
esquema("esquema_3_ventanas_companera.png", list(ref_sec,
  list(titulo = "Ventanas de meses (últimos k meses hasta 202104)", col = "#1F6F8B", filas = lapply(
    c(6, 9, 12, 15, 18, 21, 24), function(k) list(nombre = paste0("ultimos_", k), m = ultimos(k))))))
esquema("esquema_0_todos_los_experimentos.png", list(ref_sec,
  list(titulo = "Sacando los últimos meses de a uno", col = "#1F6F8B", filas = list(
    fila("hasta_202103", "hasta_202103"), fila("hasta_202102", "hasta_202102"), fila("hasta_202101", "hasta_202101"),
    fila("hasta_202012", "hasta_202012"), fila("hasta_202011", "hasta_202011"), fila("hasta_202010", "hasta_202010"))),
  list(titulo = "Drops de meses con contexto especial", col = "#A0522D", filas = list(
    fila("sin_covid_aspo", "sin_covid_aspo", "sin 202003 a 202012"),
    fila("sin_baja_prop_bajas", "sin_baja_prop_bajas", "sin 202002 a 202102")))))
cat("Esquemas listos\n")

# =============================================================================
# 2. METRICAS: ensamble y semillas, con ganancia suavizada
# =============================================================================
# clase de cada cliente, en el mismo orden que las predicciones (dataset base, o si no esta el csv)
if (file.exists(file.path(dir_exp, "dataset_base.fst"))) {
  base <- fst::read_fst(file.path(dir_exp, "dataset_base.fst"),
                        columns = c("numero_de_cliente", "foto_mes", "clase_ternaria"), as.data.table = TRUE)
} else {
  a_csv <- file.path(dir_exp, "..", "..", "datasets", "competencia_02.csv")
  if (!file.exists(a_csv)) stop("No encuentro ", file.path(dir_exp, "dataset_base.fst"), " ni ", a_csv)
  base <- fread(a_csv, select = c("numero_de_cliente", "foto_mes", "clase_ternaria"))
  setorder(base, numero_de_cliente, foto_mes)
}
future <- base[foto_mes == 202106]
gan_cliente <- ifelse(as.character(future$clase_ternaria) == "BAJA+2", GANANCIA_ACIERTO, GANANCIA_ERROR)
clase01 <- as.integer(as.character(future$clase_ternaria) %in% c("BAJA+1", "BAJA+2"))
# filas de entrenamiento de cada experimento (despues del undersampling): costo independiente de la VM
filas_mes <- base[foto_mes %in% train_todo, list(bajas = sum(clase_ternaria != "CONTINUA"),
                                                 continua = sum(clase_ternaria == "CONTINUA")), by = foto_mes]
rm(base); invisible(gc())
filas_exp <- rbindlist(lapply(names(meses_de), function(ex)
  filas_mes[foto_mes %in% meses_de[[ex]], list(experimento = ex, filas_train = sum(bajas) + UNDERSAMPLING * sum(continua))]))
filas_exp[, filas_relativas := filas_train / filas_exp[experimento == REF, filas_train]]

auc_rank <- function(y, p) {
  r <- frank(p, ties.method = "average"); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
curva <- function(prob) {
  ga <- cumsum(gan_cliente[order(-prob)])
  list(ga = ga, suave = frollmean(ga, n = VENTANA, align = "center", na.rm = TRUE))
}

corridas <- list(); sem <- list(); curvas <- list(); bo <- list(); faltan <- character(0)
for (ex in EXPS$experimento) for (prim in names(COL_PRIM)) {
  d <- file.path(dir_exp, "corridas", sprintf("%s__p%s", ex, prim))
  a_res <- file.path(d, "resultado.rds"); a_prob <- file.path(d, "prob_future_por_semilla.rds")
  if (!file.exists(a_res) || !file.exists(a_prob)) {
    if (dir.exists(d)) faltan <- c(faltan, basename(d))
    next
  }
  res <- readRDS(a_res); prob <- readRDS(a_prob)
  stopifnot(nrow(prob) == length(gan_cliente))
  # control: la ganancia cruda recalculada coincide con la de experimentos.R
  g <- apply(prob, 2, function(p) max(cumsum(gan_cliente[order(-p)])))
  if (!isTRUE(all.equal(g, res$por_semilla$ganancia_max))) stop(basename(d), ": la ganancia no coincide")
  ce <- curva(rowMeans(prob))
  corridas[[length(corridas) + 1]] <- data.table(
    experimento = ex, primigenia = prim,
    ganancia_suave = max(ce$suave, na.rm = TRUE), envios_suave = which.max(ce$suave),
    ganancia_cruda = max(ce$ga), envios_cruda = which.max(ce$ga), auc = auc_rank(clase01, rowMeans(prob)),
    num_iterations = res$corrida$num_iterations, num_leaves = res$corrida$num_leaves,
    minutos_BO = res$corrida$minutos_BO, minutos_produccion = res$corrida$minutos_produccion,
    minutos_total = res$corrida$minutos_total)
  sem[[length(sem) + 1]] <- rbindlist(lapply(seq_len(ncol(prob)), function(j) {
    cj <- curva(prob[, j])
    data.table(experimento = ex, primigenia = prim, semilla = res$por_semilla$semilla[j],
               ganancia_suave = max(cj$suave, na.rm = TRUE), envios_suave = which.max(cj$suave),
               ganancia_cruda = max(cj$ga), auc = auc_rank(clase01, prob[, j]), minutos = res$por_semilla$minutos[j])
  }))
  idx <- seq(1000L, 30000L, by = 25L)
  curvas[[length(curvas) + 1]] <- data.table(experimento = ex, primigenia = prim, envios = idx, suave = ce$suave[idx])
  # corridas cerradas a mano (res$nota) no corrieron enteras en la misma maquina: fuera del modelo de tiempos
  if (is.null(res$nota))
    bo[[length(bo) + 1]] <- res$bo[, list(experimento = ex, primigenia = prim, iter, num_iterations, num_leaves, minutos)]
}
corridas <- rbindlist(corridas); sem <- rbindlist(sem); curvas <- rbindlist(curvas); bo <- rbindlist(bo)
cat("Corridas terminadas:", nrow(corridas), "\n")
if (length(faltan)) cat("En curso (no se usan):", paste(faltan, collapse = ", "), "\n")

ordenar <- function(dt) {
  dt <- merge(dt, EXPS[, list(experimento, etiqueta, etiqueta_n, n_meses)], by = "experimento", sort = FALSE)
  dt[, etiqueta := factor(etiqueta, levels = EXPS$etiqueta)]
  dt[, etiqueta_n := factor(etiqueta_n, levels = EXPS$etiqueta_n)]
  if ("primigenia" %in% names(dt)) dt[, primigenia := factor(primigenia, levels = names(COL_PRIM))]
  dt
}
corridas <- ordenar(corridas); sem <- ordenar(sem)
setorder(corridas, etiqueta, primigenia); setorder(sem, etiqueta, primigenia, semilla)

# diferencia pareada contra el baseline (misma primigenia)
ref_c <- corridas[experimento == REF, list(primigenia, ref_suave = ganancia_suave, ref_envios = envios_suave)]
corridas <- merge(corridas, ref_c, by = "primigenia", all.x = TRUE, sort = FALSE)
corridas[, dif_vs_baseline := ganancia_suave - ref_suave]
ref_s <- sem[experimento == REF, list(primigenia, semilla, ref_suave = ganancia_suave)]
sem <- merge(sem, ref_s, by = c("primigenia", "semilla"), all.x = TRUE, sort = FALSE)
sem[, dif_vs_baseline := ganancia_suave - ref_suave]
setorder(corridas, etiqueta, primigenia); setorder(sem, etiqueta, primigenia, semilla)

# ---- tablas de resumen ------------------------------------------------------
resumen <- corridas[, list(
  primigenias = .N,
  ganancia_suave_ens_M = round(mean(ganancia_suave) / 1e6, 2), sd_M = round(sd(ganancia_suave) / 1e6, 2),
  envios_optimos = round(mean(envios_suave)),
  pares_con_baseline = sum(!is.na(dif_vs_baseline) & experimento != REF),
  dif_media_vs_baseline_M = round(mean(dif_vs_baseline, na.rm = TRUE) / 1e6, 2),
  gana_en = sum(dif_vs_baseline > 0, na.rm = TRUE), pierde_en = sum(dif_vs_baseline < 0, na.rm = TRUE),
  auc_ens = round(mean(auc), 5)), by = list(experimento, etiqueta, n_meses)]
resumen <- merge(resumen, sem[, list(ganancia_suave_semillas_M = round(mean(ganancia_suave) / 1e6, 2),
                                     sd_semillas_M = round(sd(ganancia_suave) / 1e6, 2)), by = experimento], by = "experimento")
resumen <- merge(resumen, filas_exp[, list(experimento, filas_train_relativas = round(filas_relativas, 3))], by = "experimento")
setorder(resumen, etiqueta)
resumen[experimento == REF, c("pares_con_baseline", "dif_media_vs_baseline_M", "gana_en", "pierde_en") := list(NA, NA, NA, NA)]
fwrite(resumen, file.path(dir_tab, "resumen_por_experimento.csv"))
fwrite(corridas[, list(experimento, n_meses, primigenia, ganancia_suave_M = ganancia_suave / 1e6, envios_suave,
                       ganancia_cruda_M = ganancia_cruda / 1e6, envios_cruda, auc,
                       dif_vs_baseline_M = dif_vs_baseline / 1e6, num_iterations, num_leaves,
                       minutos_BO, minutos_produccion, minutos_total)],
       file.path(dir_tab, "resumen_por_corrida.csv"))
fwrite(sem[, list(experimento, n_meses, primigenia, semilla, ganancia_suave_M = ganancia_suave / 1e6, envios_suave,
                  ganancia_cruda_M = ganancia_cruda / 1e6, auc, dif_vs_baseline_M = dif_vs_baseline / 1e6, minutos)],
       file.path(dir_tab, "por_semilla.csv"))

# =============================================================================
# 3. WILCOXON: Sin ASPO y Sin baja prop. bajas vs baseline (apareado por primigenia)
# =============================================================================
wil <- rbindlist(lapply(c("sin_covid_aspo", "sin_baja_prop_bajas"), function(ex) {
  rbindlist(list(
    { d <- corridas[experimento == ex & !is.na(dif_vs_baseline)]
      data.table(nivel = "ensamble (1 par por primigenia)", dif = list(d$dif_vs_baseline)) },
    { d <- sem[experimento == ex & !is.na(dif_vs_baseline)]
      data.table(nivel = "semilla (10 pares por primigenia)", dif = list(d$dif_vs_baseline)) }))[, {
    x <- dif[[1]]; n <- length(x)
    list(experimento = ex, n_pares = n, dif_media_M = round(mean(x) / 1e6, 2), dif_mediana_M = round(median(x) / 1e6, 2),
         gana_en = sum(x > 0), pierde_en = sum(x < 0),
         p_mejora = if (n >= 2) wilcox.test(x, alternative = "greater")$p.value else NA_real_,
         p_bilateral = if (n >= 2) wilcox.test(x)$p.value else NA_real_,
         p_minimo_posible = if (n >= 1) 0.5^n else NA_real_)
  }, by = nivel]
}))
wil[, p_mejora_holm := p.adjust(p_mejora, method = "holm"), by = nivel]
wil[, p_bilateral_holm := p.adjust(p_bilateral, method = "holm"), by = nivel]
setcolorder(wil, c("experimento", "nivel"))
fwrite(wil, file.path(dir_tab, "wilcoxon_aspo_prop_bajas_vs_baseline.csv"))

# =============================================================================
# 4. GRAFICOS DE GANANCIA
# =============================================================================
fmt_M <- function(x) sprintf("%.0f", x)
cap_n <- function(dt) paste(strwrap(paste0("Primigenias por experimento: ",
  paste(dt[, .N, by = etiqueta][order(etiqueta), paste0(etiqueta, " ", N)], collapse = " · ")), 150), collapse = "\n")

box_ensamble <- function(exps, titulo, archivo, h = 6.6) {
  d <- corridas[experimento %in% exps]
  p <- ggplot(d, aes(etiqueta_n, ganancia_suave / 1e6)) +
    geom_hline(yintercept = mean(corridas[experimento == REF, ganancia_suave]) / 1e6, color = COL_GRIS, linetype = "dashed") +
    geom_line(aes(group = primigenia, color = primigenia), alpha = 0.35, linewidth = 0.6) +
    geom_boxplot(aes(fill = experimento == REF), width = 0.5, outlier.shape = NA, color = COL_TXT, alpha = 0.55, linewidth = 0.5) +
    geom_point(aes(color = primigenia), size = 3.2) +
    scale_fill_manual(values = c(`TRUE` = "#C9CDD4", `FALSE` = "#F3D3CB"), guide = "none") +
    scale_color_manual(values = COL_PRIM, name = "Semilla primigenia") +
    labs(x = NULL, y = "Ganancia máxima suavizada (M$)", title = titulo,
         subtitle = "Ensamble de 10 modelos, un punto por semilla primigenia · línea punteada: media del baseline",
         caption = cap_n(d)) +
    tema + theme(legend.title = element_text(size = 13)) + guides(color = guide_legend(nrow = 1))
  guardar(p, archivo, h = h)
}
box_semillas <- function(exps, titulo, archivo, h = 6.6) {
  d <- sem[experimento %in% exps]
  set.seed(1)
  p <- ggplot(d, aes(etiqueta_n, ganancia_suave / 1e6)) +
    geom_hline(yintercept = mean(sem[experimento == REF, ganancia_suave]) / 1e6, color = COL_GRIS, linetype = "dashed") +
    geom_boxplot(aes(fill = experimento == REF), width = 0.6, outlier.shape = NA, color = COL_TXT, alpha = 0.55, linewidth = 0.5) +
    geom_jitter(aes(color = primigenia), width = 0.17, height = 0, size = 1.9, alpha = 0.85) +
    scale_fill_manual(values = c(`TRUE` = "#C9CDD4", `FALSE` = "#F3D3CB"), guide = "none") +
    scale_color_manual(values = COL_PRIM, name = "Semilla primigenia") +
    labs(x = NULL, y = "Ganancia máxima suavizada (M$)", title = titulo,
         subtitle = "Cada punto es un modelo final (10 por primigenia), coloreado según su semilla primigenia",
         caption = cap_n(corridas[experimento %in% exps])) +
    tema + guides(color = guide_legend(nrow = 1, override.aes = list(size = 3.2)))
  guardar(p, archivo, h = h)
}
box_ensamble(FAM_ULTIMOS, "Sacando los últimos meses: ganancia del ensamble", "ganancia_ensamble_sacar_ultimos_meses.png")
box_semillas(FAM_ULTIMOS, "Sacando los últimos meses: ganancia de cada modelo", "ganancia_semillas_sacar_ultimos_meses.png")
box_ensamble(FAM_DROPS, "Sin ASPO y sin meses de baja proporción de bajas: ganancia del ensamble", "ganancia_ensamble_aspo_prop_bajas.png")
box_semillas(FAM_DROPS, "Sin ASPO y sin meses de baja proporción de bajas: ganancia de cada modelo", "ganancia_semillas_aspo_prop_bajas.png")
box_ensamble(EXPS$experimento, "Todos los experimentos: ganancia del ensamble", "ganancia_ensamble_todos.png", h = 7)
box_semillas(EXPS$experimento, "Todos los experimentos: ganancia de cada modelo", "ganancia_semillas_todos.png", h = 7)

# diferencia pareada contra el baseline (por primigenia), con el resultado del Wilcoxon
dif_plot <- function(exps, titulo, archivo, con_test) {
  d <- corridas[experimento %in% exps & experimento != REF & !is.na(dif_vs_baseline)]
  med <- d[, list(m = mean(dif_vs_baseline) / 1e6, gana = sum(dif_vs_baseline > 0), n = .N), by = list(experimento, etiqueta_n)]
  if (con_test) {
    w <- wil[nivel %like% "ensamble", list(experimento, p_mejora, p_mejora_holm)]
    med <- merge(med, w, by = "experimento")
    med[, txt := sprintf("gana en %d de %d\np = %s (Holm %s)", gana, n,
                         sub(".", ",", sprintf("%.3f", p_mejora), fixed = TRUE), sub(".", ",", sprintf("%.3f", p_mejora_holm), fixed = TRUE))]
  } else med[, txt := sprintf("gana en %d de %d", gana, n)]
  ytop <- max(d$dif_vs_baseline / 1e6) + 0.12 * diff(range(c(0, d$dif_vs_baseline / 1e6)))
  p <- ggplot(d, aes(etiqueta_n, dif_vs_baseline / 1e6)) +
    geom_hline(yintercept = 0, color = COL_TXT, linewidth = 0.6) +
    geom_crossbar(data = med, aes(y = m, ymin = m, ymax = m), width = 0.45, color = COL_ACENTO, linewidth = 0.7) +
    geom_point(aes(color = primigenia), size = 3.6, position = position_jitter(width = 0.06, height = 0, seed = 2)) +
    geom_text(data = med, aes(y = ytop, label = txt), size = 4.1, color = COL_TXT, vjust = 0, lineheight = 0.95) +
    scale_color_manual(values = COL_PRIM, name = "Semilla primigenia") +
    scale_y_continuous(expand = expansion(mult = c(0.08, 0.22))) +
    labs(x = NULL, y = "Diferencia vs baseline (M$)", title = titulo,
         subtitle = "Ganancia suavizada del ensamble menos la del baseline con la misma semilla primigenia · raya roja: media") +
    tema + guides(color = guide_legend(nrow = 1))
  guardar(p, archivo)
}
dif_plot(c("sin_covid_aspo", "sin_baja_prop_bajas"), "Sin ASPO y sin baja prop. bajas vs baseline (pareado)",
         "diferencia_vs_baseline_aspo_prop_bajas.png", TRUE)
dif_plot(FAM_ULTIMOS, "Sacando los últimos meses vs baseline (pareado)", "diferencia_vs_baseline_sacar_ultimos_meses.png", FALSE)

# =============================================================================
# 5. CURVAS DE GANANCIA SUAVIZADA (experimentos con ganancia similar o mejor)
# =============================================================================
curvas_plot <- function(exps, titulo, archivo) {
  prims <- Reduce(intersect, lapply(exps, function(e) unique(as.character(corridas[experimento == e, primigenia]))))
  d <- curvas[experimento %in% exps & primigenia %in% prims, list(suave = mean(suave)), by = list(experimento, envios)]
  d <- ordenar(d)
  mx <- d[, .SD[which.max(suave)], by = list(experimento, etiqueta)]
  mx[, leyenda := sprintf("%s: máx %.1f M en %s envíos", etiqueta, suave / 1e6, format(envios, big.mark = ".", decimal.mark = ","))]
  d <- merge(d, mx[, list(experimento, leyenda)], by = "experimento")
  orden_ley <- mx[order(match(experimento, EXPS$experimento)), leyenda]
  d[, leyenda := factor(leyenda, levels = orden_ley)]; mx[, leyenda := factor(leyenda, levels = orden_ley)]
  col_exp <- c(hasta_202104 = COL_TXT, hasta_202103 = "#56B4E9", hasta_202102 = "#1F6F8B", hasta_202101 = "#43A07A",
               sin_covid_aspo = COL_ACENTO, sin_baja_prop_bajas = "#E69F00")
  cols <- setNames(col_exp[mx[order(match(experimento, EXPS$experimento)), experimento]], orden_ley)
  dz <- d[envios >= 6000 & envios <= 20000]
  p <- ggplot(dz, aes(envios, suave / 1e6, color = leyenda)) +
    geom_vline(data = mx, aes(xintercept = envios, color = leyenda), linetype = "dashed", linewidth = 0.6, show.legend = FALSE) +
    geom_line(aes(linewidth = experimento == REF)) +
    geom_point(data = mx, size = 3.6) +
    scale_linewidth_manual(values = c(`TRUE` = 1.7, `FALSE` = 1.0), guide = "none") +
    scale_color_manual(values = cols, name = NULL) +
    scale_x_continuous(labels = function(x) format(x, big.mark = ".", decimal.mark = ","), breaks = seq(6000, 20000, 2000)) +
    coord_cartesian(ylim = c(max(min(dz$suave) / 1e6, max(dz$suave) / 1e6 - 60), max(dz$suave) / 1e6 + 1)) +
    labs(x = "Cantidad de envíos", y = "Ganancia suavizada (M$)", title = titulo,
         subtitle = sprintf("Curva suavizada (1001 envíos) del ensamble, promedio de las %d primigenias comunes · punto y línea punteada: máximo",
                            length(prims))) +
    tema + theme(panel.grid.major.x = element_line(color = COL_GRILLA)) +
    guides(color = guide_legend(ncol = 2, override.aes = list(linewidth = 1.4)))
  guardar(p, archivo)
  d[, list(primigenias = length(prims), envios_optimos = envios[which.max(suave)],
           ganancia_max_curva_media_M = round(max(suave) / 1e6, 2)), by = list(experimento, etiqueta)]
}
env1 <- curvas_plot(c("hasta_202104", "hasta_202103", "hasta_202102", "hasta_202101"),
                    "Curvas de ganancia: sacando 1 a 3 meses recientes", "curvas_ganancia_sacar_ultimos_meses.png")
env2 <- curvas_plot(FAM_DROPS, "Curvas de ganancia: sin ASPO y sin baja prop. bajas", "curvas_ganancia_aspo_prop_bajas.png")

# curvas por primigenia (Sin ASPO y Sin baja prop. bajas vs baseline)
dpp <- ordenar(curvas[experimento %in% FAM_DROPS & envios >= 4000 & envios <= 24000])
dpp <- dpp[primigenia %in% dpp[experimento == REF, unique(primigenia)]]
mxp <- dpp[, .SD[which.max(suave)], by = list(etiqueta, primigenia)]
p <- ggplot(dpp, aes(envios, suave / 1e6, color = etiqueta)) +
  geom_line(linewidth = 0.8) + geom_point(data = mxp, size = 2.2) +
  facet_wrap(~ primigenia, nrow = 2) +
  scale_color_manual(values = c("Baseline" = COL_TXT, "Sin ASPO" = COL_ACENTO, "Sin baja prop. bajas" = "#E69F00"), name = NULL) +
  scale_x_continuous(labels = function(x) paste0(x / 1000, "k")) +
  labs(x = "Cantidad de envíos", y = "Ganancia suavizada (M$)",
       title = "Curvas de ganancia por semilla primigenia", subtitle = "Ensamble de 10 modelos · punto: máximo de cada curva") +
  tema + theme(panel.grid.major.x = element_line(color = COL_GRILLA), strip.text = element_text(face = "bold"))
guardar(p, "curvas_ganancia_por_primigenia_aspo_prop_bajas.png", h = 7)

envios <- merge(rbind(env1, env2[experimento != REF]),
                corridas[, list(envios_optimos_por_primigenia_media = round(mean(envios_suave)),
                                envios_min = min(envios_suave), envios_max = max(envios_suave)), by = experimento], by = "experimento")
setorder(envios, etiqueta)
fwrite(envios, file.path(dir_tab, "envios_optimos.csv"))

# =============================================================================
# 6. TIEMPO DE COMPUTO RELATIVO AL BASELINE
#  Las corridas se hicieron en VMs distintas (12 y 4 CPUs) y los hiperparametros de la BO
#  cambian entre corridas, asi que no se comparan minutos absolutos. Se estima el costo
#  relativo con las 12 evaluaciones de la BO de cada corrida:
#    log(minutos) ~ log(arboles) + log(hojas) + experimento + primigenia
#  (la primigenia absorbe la VM: todas las corridas de una primigenia corrieron en la misma)
# =============================================================================
bo_m <- bo[minutos > 0 & experimento %in% EXPS$experimento]
bo_m[, experimento := relevel(factor(experimento), ref = REF)]
fit <- lm(log(minutos) ~ log(num_iterations) + log(num_leaves) + experimento + factor(primigenia), data = bo_m)
cf <- summary(fit)$coefficients; ci <- confint(fit)
filas_t <- grep("^experimento", rownames(cf))
tiempo <- data.table(experimento = sub("^experimento", "", rownames(cf)[filas_t]),
                     tiempo_relativo = exp(cf[filas_t, 1]),
                     ic95_inf = exp(ci[filas_t, 1]), ic95_sup = exp(ci[filas_t, 2]))
tiempo <- rbind(data.table(experimento = REF, tiempo_relativo = 1, ic95_inf = NA_real_, ic95_sup = NA_real_), tiempo)
tiempo <- merge(tiempo, filas_exp[, list(experimento, filas_relativas)], by = "experimento")
tiempo <- merge(tiempo, resumen[, list(experimento, dif_media_vs_baseline_M)], by = "experimento")
tiempo <- ordenar(tiempo)
setorder(tiempo, etiqueta)
fwrite(tiempo[, list(experimento, n_meses, tiempo_relativo = round(tiempo_relativo, 3), ic95_inf = round(ic95_inf, 3),
                     ic95_sup = round(ic95_sup, 3), filas_train_relativas = round(filas_relativas, 3), dif_media_vs_baseline_M)],
       file.path(dir_tab, "tiempo_relativo.csv"))

dt <- tiempo[experimento %in% SIMILARES]
dt[, lab := sprintf("%.0f%%", 100 * tiempo_relativo)]
p <- ggplot(dt, aes(etiqueta_n, tiempo_relativo)) +
  geom_col(aes(fill = experimento == REF), width = 0.6) +
  geom_errorbar(aes(ymin = ic95_inf, ymax = ic95_sup), width = 0.15, color = COL_TXT, na.rm = TRUE) +
  geom_point(aes(y = filas_relativas, shape = "Filas de entrenamiento (relativo)"), size = 3.6, color = COL_ACENTO) +
  geom_text(aes(y = 0.05, label = lab), color = "white", fontface = "bold", size = 5, vjust = 0) +
  scale_fill_manual(values = c(`TRUE` = COL_TXT, `FALSE` = COL_GRIS), guide = "none") +
  scale_shape_manual(values = c("Filas de entrenamiento (relativo)" = 18), name = NULL) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1.15), breaks = seq(0, 1, 0.25)) +
  labs(x = NULL, y = "Tiempo relativo al baseline", title = "Costo de cómputo relativo al baseline",
       subtitle = "Barras: tiempo por evaluación de la BO, ajustado por árboles, hojas y VM (IC 95 %) · rombo: filas de entrenamiento") +
  tema
guardar(p, "tiempo_relativo_vs_baseline.png")

# ganancia vs costo (todos los experimentos)
p <- ggplot(tiempo, aes(tiempo_relativo, dif_media_vs_baseline_M)) +
  geom_hline(yintercept = 0, color = COL_GRIS) + geom_vline(xintercept = 1, color = COL_GRIS) +
  geom_point(aes(color = experimento %in% c("sin_covid_aspo", "sin_baja_prop_bajas")), size = 4) +
  ggrepel::geom_text_repel(aes(label = etiqueta), size = 4.2, color = COL_TXT, box.padding = 0.5) +
  scale_color_manual(values = c(`TRUE` = COL_ACENTO, `FALSE` = COL_TXT), guide = "none") +
  scale_x_continuous(labels = scales::percent) +
  labs(x = "Tiempo relativo al baseline", y = "Diferencia de ganancia vs baseline (M$)",
       title = "Ganancia vs costo de cómputo",
       subtitle = "Diferencia media pareada de la ganancia suavizada del ensamble · arriba a la izquierda: gana más y cuesta menos") +
  tema + theme(panel.grid.major.x = element_line(color = COL_GRILLA))
guardar(p, "ganancia_vs_tiempo.png")

# =============================================================================
# 7. RESUMEN EN PANTALLA (y en tablas/resumen.txt)
# =============================================================================
sink(file.path(dir_tab, "resumen.txt"), split = TRUE)
options(width = 200)
cat("\n==== Corridas usadas:", nrow(corridas), "| generado", format(Sys.time(), "%Y-%m-%d %H:%M"), "====\n")
if (length(faltan)) cat("En curso (no se usan):", paste(faltan, collapse = ", "), "\n")
cat("\n---- Resumen por experimento (ganancia suavizada del ensamble, M$) ----\n")
print(resumen[, !"etiqueta"])
cat("\n---- Wilcoxon vs baseline (apareado; p exacto) ----\n")
print(wil[, list(experimento, nivel, n_pares, dif_media_M, gana_en, pierde_en,
                 p_mejora = signif(p_mejora, 3), p_mejora_holm = signif(p_mejora_holm, 3),
                 p_bilateral = signif(p_bilateral, 3), p_minimo_posible = signif(p_minimo_posible, 3))])
cat("\n---- Envios optimos (curva promedio) ----\n"); print(envios[, !"etiqueta"])
cat("\n---- Tiempo relativo al baseline ----\n")
print(tiempo[, list(experimento, n_meses, tiempo_relativo = round(tiempo_relativo, 3), ic95_inf = round(ic95_inf, 3),
                    ic95_sup = round(ic95_sup, 3), filas_relativas = round(filas_relativas, 3))])
sink()
cat("\nFiguras en", dir_fig, "\nTablas en", dir_tab, "\n")
