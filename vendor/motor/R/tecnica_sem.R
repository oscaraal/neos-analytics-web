# Ecuaciones estructurales basadas en covarianzas (CB-SEM).
#
# Mismo modelo que el PLS-SEM (constructos reflectivos y trayectorias), pero
# estimado como modelo de factores comunes con lavaan::sem: máxima
# verosimilitud, cada factor escalado con su primera carga fija en 1 y
# covarianzas libres entre los constructos exógenos (lo que hace lavaan por
# defecto). Con faltantes "fiml" usa máxima verosimilitud con información
# completa en lugar de excluir casos.
#
# Ajuste con los cortes de Hu y Bentler (1999): CFI y TLI de .95 o más,
# RMSEA de .06 o menos y SRMR de .08 o menos. Fiabilidad compuesta y AVE con
# las cargas estandarizadas (Fornell y Larcker, 1981); HTMT como en el PLS.

ESTIMADORES_SEM <- c(maxima_verosimilitud = "ML", maxima_verosimilitud_robusta = "MLR")

tecnica_sem <- function(p) {
  if (!requireNamespace("lavaan", quietly = TRUE)) detener("motor.paquete_falta", paquete = "lavaan")
  op <- combinar_opciones("sem", p$opciones)
  modelo <- modelo_sem(op)
  estimador <- elegir(ESTIMADORES_SEM, op$estimador, "estimador")
  indicadores <- unlist(modelo$constructos, use.names = FALSE)
  faltantes <- p$faltantes %||% "lista"
  fiml <- identical(faltantes, "fiml")
  prep <- preparar_casos(p$datos, indicadores, if (fiml) "ninguno" else faltantes, numericas = TRUE)
  datos <- prep$datos[indicadores]
  nombres <- names(modelo$constructos)

  sintaxis <- c(
    vapply(nombres, function(j) paste(j, "=~", paste(modelo$constructos[[j]], collapse = " + ")), character(1)),
    vapply(nombres[colSums(modelo$matriz) > 0], function(j) {
      paste(j, "~", paste(nombres[modelo$matriz[, j]], collapse = " + "))
    }, character(1))
  )
  ajuste <- tryCatch(
    suppressWarnings(lavaan::sem(paste(sintaxis, collapse = "\n"), data = datos, estimator = estimador,
                                 missing = if (fiml) "fiml" else "listwise")),
    error = function(e) detener("sem.no_estimable"))
  if (!lavaan::lavInspect(ajuste, "converged")) detener("sem.no_convergio")

  im <- lavaan::fitMeasures(ajuste)
  robusto <- estimador == "MLR"
  m <- function(base) unname(im[if (robusto && paste0(base, ".robust") %in% names(im)) paste0(base, ".robust") else base])
  chi <- if (robusto) "chisq.scaled" else "chisq"
  tabla_ajuste <- data.frame(
    medida = c("ji_cuadrada", "gl", "p", "cfi", "tli", "rmsea", "rmsea_inferior", "rmsea_superior", "srmr"),
    valor = c(unname(im[chi]), unname(im["df"]), unname(im[if (robusto) "pvalue.scaled" else "pvalue"]),
              m("cfi"), m("tli"), m("rmsea"), m("rmsea.ci.lower"), m("rmsea.ci.upper"), unname(im["srmr"])))

  pe <- lavaan::parameterEstimates(ajuste, standardized = TRUE, level = op$confianza)
  cargas <- pe[pe$op == "=~", ]
  tabla_cargas <- data.frame(constructo = cargas$lhs, indicador = cargas$rhs, estimacion = cargas$est,
                             error_estandar = cargas$se, z = cargas$z, p = cargas$pvalue, estandarizada = cargas$std.all)
  tray <- pe[pe$op == "~", ]
  tabla_tray <- data.frame(desde = tray$rhs, hacia = tray$lhs, estimacion = tray$est, error_estandar = tray$se,
                           z = tray$z, p = tray$pvalue, ic_inferior = tray$ci.lower, ic_superior = tray$ci.upper,
                           estandarizada = tray$std.all)
  r2 <- lavaan::lavInspect(ajuste, "rsquare")
  endogenos <- nombres[colSums(modelo$matriz) > 0]
  tabla_r2 <- data.frame(constructo = endogenos, r2 = unname(r2[endogenos]))

  fiab <- do.call(rbind, lapply(nombres, function(j) {
    l <- tabla_cargas$estandarizada[tabla_cargas$constructo == j]
    data.frame(constructo = j, indicadores = length(l), fiabilidad_compuesta = sum(l)^2 / (sum(l)^2 + sum(1 - l^2)),
               ave = mean(l^2))
  }))
  phi <- lavaan::lavInspect(ajuste, "cor.lv")[nombres, nombres]
  fornell <- data.frame(constructo = nombres, phi, check.names = FALSE, row.names = NULL)
  for (i in seq_along(nombres)) fornell[i, i + 1] <- sqrt(fiab$ave[i])
  rx <- stats::cor(datos, use = "pairwise.complete.obs")
  htmt <- htmt_tabla(rx, modelo$constructos)

  tablas <- list(tabla("ajuste", tabla_ajuste), tabla("cargas", tabla_cargas), tabla("fiabilidad", fiab),
                 tabla("fornell_larcker", fornell, de_datos = seq_along(fornell)[-1]), tabla("htmt", htmt, de_datos = seq_along(htmt)[-1]), tabla("trayectorias", tabla_tray),
                 tabla("r2", tabla_r2))
  mi <- tryCatch(lavaan::modindices(ajuste, sort. = TRUE, minimum.value = op$umbral_im), error = function(e) NULL)
  if (!is.null(mi) && nrow(mi) > 0) {
    mi <- utils::head(mi, op$indices_modificacion)
    tablas <- c(tablas, list(tabla("indices_modificacion", data.frame(
      izquierda = mi$lhs, operador = mi$op, derecha = mi$rhs, indice = mi$mi, cambio_estandarizado = mi$sepc.all))))
  }

  avisos <- list()
  if (!fiml && prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                        excluidos = prep$casos$excluidos, total = prep$casos$total)))
  varianzas <- pe[pe$op == "~~" & pe$lhs == pe$rhs, ]
  if (any(varianzas$est < 0)) avisos <- c(avisos, list(aviso("sem.varianza_negativa",
                                                             variables = varianzas$lhs[varianzas$est < 0])))
  bajas <- tabla_cargas$indicador[tabla_cargas$estandarizada < op$umbral_carga]
  if (length(bajas) > 0) avisos <- c(avisos, list(aviso("sem.carga_baja", variables = bajas, umbral = op$umbral_carga)))
  ave_baja <- fiab$constructo[fiab$ave < 0.5]
  if (length(ave_baja) > 0) avisos <- c(avisos, list(aviso("sem.ave_baja", constructos = ave_baja)))
  htmt_alto <- htmt[!is.na(htmt$htmt) & htmt$htmt > op$umbral_htmt, ]
  if (nrow(htmt_alto) > 0) avisos <- c(avisos, list(aviso("sem.htmt_alto", umbral = op$umbral_htmt,
                                                          pares = paste(htmt_alto$constructo_1, htmt_alto$constructo_2, sep = "-"))))

  v <- stats::setNames(tabla_ajuste$valor, tabla_ajuste$medida)
  bueno <- c(cfi = v[["cfi"]] >= .95, tli = v[["tli"]] >= .95, rmsea = v[["rmsea"]] <= .06, srmr = v[["srmr"]] <= .08)
  interpretacion <- list(aviso(if (all(bueno)) "sem.ajuste_bueno" else "sem.ajuste_insuficiente",
                               ji = v[["ji_cuadrada"]], gl = v[["gl"]], p = v[["p"]], cfi = v[["cfi"]], tli = v[["tli"]],
                               rmsea = v[["rmsea"]], srmr = v[["srmr"]], fallan = names(bueno)[!bueno]))
  interpretacion <- c(interpretacion, lapply(seq_len(nrow(tabla_tray)), function(i) {
    tr <- tabla_tray[i, ]
    aviso(if (tr$p < op$alfa) "sem.trayectoria_significativa" else "sem.trayectoria_no_significativa",
          desde = tr$desde, hacia = tr$hacia, beta = tr$estandarizada, p = tr$p)
  }))
  casos <- prep$casos
  if (fiml) casos$tratamiento <- "fiml"
  list(casos = casos, opciones = op, tablas = tablas,
       graficos = list(grafico("modelo", "diagrama_trayectorias", "trayectorias", x = "desde", y = "hacia",
                               valor = "estandarizada")),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}
