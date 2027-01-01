# Regresión lineal simple y múltiple (Hair et al., 2019, cap. 5).
#
# Mínimos cuadrados con todas las predictoras a la vez ("introducir", el
# método de SPSS por defecto). Una predictora de texto entra como variables
# ficticias, con la primera categoría en orden alfabético como referencia
# (opción referencia). Devuelve el resumen del modelo, la tabla de ANOVA,
# los coeficientes (B, error estándar, beta estandarizada, t, p, intervalo,
# tolerancia y VIF), los índices de condición, los diagnósticos de los
# residuos (normalidad, Breusch-Pagan, White, Durbin-Watson y
# Breusch-Godfrey), los casos atípicos e influyentes, y los pronósticos con
# su intervalo de confianza y de predicción si se piden. Admite un segundo
# bloque de predictoras, interacciones y cuadrados, con el cambio en R² de
# cada bloque, y errores estándar robustos HC3 (Long y Ervin, 2000).

tecnica_regresion <- function(p) {
  op <- combinar_opciones("regresion", p$opciones)
  if (is.null(op$dependiente)) detener("contrato.falta_opcion", opcion = "dependiente")
  predictoras <- unlist(p$variables)
  if (length(predictoras) == 0) detener("datos.sin_variables")
  bloque_2 <- setdiff(unlist(op$bloque_2), predictoras)
  predictoras <- c(predictoras, bloque_2)
  if (!op$errores %in% c("clasicos", "hc3")) detener("contrato.valor_invalido", opcion = "errores", valor = op$errores)
  if (op$dependiente %in% predictoras) detener("regresion.dependiente_es_predictora", variable = op$dependiente)
  prep <- preparar_casos(p$datos, c(op$dependiente, predictoras), p$faltantes %||% "lista", numericas = FALSE)
  d <- prep$datos
  if (!is.numeric(d[[op$dependiente]])) detener("datos.variable_no_numerica", variables = op$dependiente)
  # Una predictora sin variación en los casos usados no puede estimarse:
  # sale del modelo con aviso, y las demás siguen.
  constantes <- predictoras[vapply(predictoras, function(v) length(unique(d[[v]])) < 2, logical(1))]
  if (length(constantes) > 0) {
    predictoras <- setdiff(predictoras, constantes)
    if (length(predictoras) == 0) detener("regresion.sin_variacion", variables = constantes)
  }
  if (stats::sd(d[[op$dependiente]]) == 0) detener("regresion.dependiente_constante", variable = op$dependiente)
  categoricas <- predictoras[!vapply(d[predictoras], is.numeric, logical(1))]
  for (v in categoricas) {
    niveles <- niveles_variable(d[[v]], v)  # orden fijado por el usuario, meses en calendario
    ref <- op$referencia[[v]] %||% niveles[1]
    if (!ref %in% niveles) detener("contrato.valor_invalido", opcion = "referencia", valor = ref)
    d[[v]] <- stats::relevel(factor(d[[v]], levels = niveles), ref = ref)
  }
  # Periodos de prueba al final: los últimos casos (en el orden de la base)
  # no se usan para estimar; se pronostican y se miden sus errores, como en
  # Pronóstico (prueba honesta).
  prueba_n <- as.integer(op$prueba %||% 0L)
  d_prueba <- NULL
  if (prueba_n > 0) {
    if (prueba_n > nrow(d) - length(predictoras) - 3) detener("regresion.prueba_muy_larga", periodos = prueba_n, casos = nrow(d))
    cola <- seq(nrow(d) - prueba_n + 1L, nrow(d))
    d_prueba <- d[cola, , drop = FALSE]
    filas_prueba <- prep$filas[cola]
    d <- d[-cola, , drop = FALSE]
    prep$filas <- prep$filas[-cola]
  }
  y <- d[[op$dependiente]]
  # Selección de predictoras (pasos sucesivos, hacia adelante o hacia atrás),
  # con los criterios de probabilidad de F de SPSS. Una predictora de texto
  # entra o sale con todas sus ficticias.
  pasos_tab <- NULL
  if (!identical(op$metodo, "introducir")) {
    sel <- seleccionar_predictoras(d, op$dependiente, predictoras, op$metodo, op$p_entrada, op$p_salida)
    pasos_tab <- sel$pasos
    if (length(sel$elegidas) == 0) detener("regresion.ninguna_entra", p = op$p_entrada)
    excluidas_sel <- setdiff(predictoras, sel$elegidas)
    predictoras <- sel$elegidas
    categoricas <- intersect(categoricas, predictoras)
  }
  bloque_2 <- intersect(bloque_2, predictoras)
  bloque_1 <- setdiff(predictoras, bloque_2)
  # Interacciones: pares de predictoras que siguen en el modelo, en el orden
  # en que entraron. Cuadrados: los de las numéricas con más de dos valores.
  comillas <- function(v) if (length(v)) paste0("`", v, "`") else character(0)
  pares <- lapply(op$interacciones, function(x) { x <- unlist(x); x[order(match(x, predictoras))] })
  pares <- unique(Filter(function(x) length(x) == 2 && x[1] != x[2] && all(x %in% predictoras), pares))
  al_cuadrado <- if (isTRUE(op$cuadrados)) predictoras[vapply(predictoras, function(v) is.numeric(d[[v]]) && length(unique(d[[v]])) > 2, logical(1))] else character(0)
  terminos_bloque <- list(bloque_1 = comillas(bloque_1), bloque_2 = comillas(bloque_2),
                          interacciones = vapply(pares, function(x) paste(comillas(x), collapse = ":"), character(1)),
                          cuadrados = if (length(al_cuadrado)) paste0("I(", comillas(al_cuadrado), "^2)") else character(0))
  nombres_bloque <- list(bloque_1 = bloque_1, bloque_2 = bloque_2,
                         interacciones = vapply(pares, paste, character(1), collapse = " \u00d7 "),
                         cuadrados = if (length(al_cuadrado)) paste0(al_cuadrado, "\u00b2") else character(0))
  usados <- names(terminos_bloque)[lengths(terminos_bloque) > 0]
  f <- stats::reformulate(unlist(terminos_bloque[usados]), response = comillas(op$dependiente))
  m <- stats::lm(f, data = d)
  x <- stats::model.matrix(m)
  if (any(is.na(stats::coef(m)))) {
    detener("regresion.colinealidad_perfecta", variables = names(stats::coef(m))[is.na(stats::coef(m))])
  }
  n <- nrow(x); k <- ncol(x) - 1
  if (n <= k + 1) detener("datos.pocos_casos", casos = n)
  s <- summary(m)
  e <- stats::residuals(m)
  sc_res <- sum(e^2); sc_tot <- sum((y - mean(y))^2); sc_reg <- sc_tot - sc_res
  gl_reg <- k; gl_res <- n - k - 1
  f_val <- (sc_reg / gl_reg) / (sc_res / gl_res)
  dw <- sum(diff(e)^2) / sc_res
  # Autocorrelación de primer orden de los residuos (en el orden de la base).
  r1 <- sum(e[-1] * e[-n]) / sc_res
  resumen <- data.frame(
    medida = c("r", "r2", "r2_ajustada", "error_estandar", "f", "gl1", "gl2", "p", "durbin_watson", "r1_residuos", "casos"),
    valor = c(sqrt(s$r.squared), s$r.squared, s$adj.r.squared, s$sigma, f_val, gl_reg, gl_res,
              stats::pf(f_val, gl_reg, gl_res, lower.tail = FALSE), dw, r1, n)
  )
  anova <- data.frame(fuente = c("regresion", "residuo", "total"), suma_cuadrados = c(sc_reg, sc_res, sc_tot),
                      gl = c(gl_reg, gl_res, n - 1), cuadrado_medio = c(sc_reg / gl_reg, sc_res / gl_res, NA),
                      f = c(f_val, NA, NA), p = c(stats::pf(f_val, gl_reg, gl_res, lower.tail = FALSE), NA, NA))
  ct <- s$coefficients
  ic <- stats::confint(m, level = op$confianza)
  # Errores robustos HC3: con ellos se calculan EE, t, p, intervalos y las
  # pruebas de Wald; los coeficientes no cambian.
  robustos <- op$errores == "hc3"
  covarianza <- if (robustos) covarianza_hc3(x, e) else stats::vcov(m)
  if (robustos) {
    if (any(!is.finite(covarianza))) detener("regresion.robustos_no_calculables")
    ct[, 2] <- sqrt(diag(covarianza))
    ct[, 3] <- ct[, 1] / ct[, 2]
    ct[, 4] <- 2 * stats::pt(-abs(ct[, 3]), gl_res)
    ic <- ct[, 1] + outer(ct[, 2], c(-1, 1) * stats::qt(1 - (1 - op$confianza) / 2, gl_res))
  }
  de_x <- apply(x, 2, stats::sd)
  beta <- ct[, 1] * de_x / stats::sd(y)
  beta[1] <- NA
  vif <- rep(NA_real_, ncol(x))
  if (k >= 2) {
    for (j in 2:ncol(x)) {
      r2j <- summary(stats::lm(x[, j] ~ x[, -c(1, j)]))$r.squared
      vif[j] <- 1 / (1 - r2j)
    }
  } else vif[2] <- 1
  coeficientes <- data.frame(termino = c("constante", colnames(x)[-1]), b = ct[, 1], error_estandar = ct[, 2],
                             beta = beta, t = ct[, 3], p = ct[, 4], ic_inferior = ic[, 1], ic_superior = ic[, 2],
                             tolerancia = 1 / vif, vif = vif,
                             # Con la dependiente en logaritmos, el cambio en porcentaje.
                             efecto_porcentual = c(NA, (exp(ct[-1, 1]) - 1) * 100), row.names = NULL)
  coeficientes$termino <- gsub("`", "", coeficientes$termino)
  # Cada término dice de qué variable sale y, si es ficticia, qué categoría
  # compara contra la de referencia.
  asignacion <- attr(x, "assign")
  # Los términos después de las predictoras son interacciones y cuadrados.
  coeficientes$variable <- c(NA, predictoras[asignacion[-1]])
  parte <- function(v) if (v %in% categoricas) paste0(v, ": ", levels(droplevels(d[[v]]))[-1]) else v
  # lm() ordena los términos por grado: los cuadrados van antes que las interacciones.
  extras <- c(lapply(nombres_bloque$cuadrados, identity),
              lapply(pares, function(x) as.vector(outer(parte(x[1]), parte(x[2]), paste, sep = " \u00d7 "))))
  for (i in seq_along(extras)) coeficientes$termino[asignacion == length(predictoras) + i] <- extras[[i]]
  coeficientes$categoria <- NA_character_
  for (j in which(coeficientes$variable %in% categoricas)) {
    coeficientes$categoria[j] <- substring(coeficientes$termino[j], nchar(coeficientes$variable[j]) + 1)
  }
  coeficientes <- coeficientes[, c("termino", "variable", "categoria", setdiff(names(coeficientes),
                                                                              c("termino", "variable", "categoria")))]

  # Bloques: cada modelo contra el anterior, con la F del cambio en R².
  bloques_tab <- NULL
  if (length(usados) > 1) {
    anterior <- NULL
    bloques_tab <- do.call(rbind, lapply(seq_along(usados), function(i) {
      mi <- if (i == length(usados)) m else
        stats::lm(stats::reformulate(unlist(terminos_bloque[usados[seq_len(i)]]), response = comillas(op$dependiente)), data = d)
      si <- summary(mi)
      sc0 <- if (is.null(anterior)) sc_tot else sum(stats::residuals(anterior)^2)
      gl0 <- if (is.null(anterior)) n - 1 else anterior$df.residual
      sci <- sum(stats::residuals(mi)^2)
      g1 <- gl0 - mi$df.residual
      fc <- ((sc0 - sci) / g1) / (sci / mi$df.residual)
      fila <- data.frame(bloque = usados[i], variables = paste(nombres_bloque[[usados[i]]], collapse = ", "), r2 = si$r.squared,
                         r2_ajustada = si$adj.r.squared, cambio_r2 = (sc0 - sci) / sc_tot, f_cambio = fc, gl1 = g1,
                         gl2 = mi$df.residual, p_cambio = stats::pf(fc, g1, mi$df.residual, lower.tail = FALSE))
      anterior <<- mi
      fila
    }))
  }
  # Wald: todos los coeficientes de una interacción valen cero a la vez, con la
  # covarianza elegida (clásica o HC3), y todas las interacciones juntas.
  wald_tab <- NULL
  if (length(pares) > 0) {
    desde <- length(predictoras) + length(al_cuadrado)
    probar <- function(nombre, cols) {
      b <- stats::coef(m)[cols]
      w <- drop(t(b) %*% solve(covarianza[cols, cols, drop = FALSE], b))
      q <- length(cols)
      data.frame(interaccion = nombre, ji2 = w, f = w / q, gl1 = q, gl2 = gl_res, p = stats::pf(w / q, q, gl_res, lower.tail = FALSE))
    }
    wald_tab <- do.call(rbind, lapply(seq_along(pares), function(k) probar(nombres_bloque$interacciones[k], which(asignacion == desde + k))))
    if (length(pares) > 1) wald_tab <- rbind(wald_tab, probar("todas", which(asignacion > desde)))
  }

  # Índices de condición de Belsley con las columnas escaladas a longitud 1,
  # constante incluida (los de SPSS).
  xs <- sweep(x, 2, sqrt(colSums(x^2)), "/")
  ev <- eigen(crossprod(xs), symmetric = TRUE, only.values = TRUE)$values
  condicion <- data.frame(dimension = seq_along(ev), valor_propio = ev, indice_condicion = sqrt(max(ev) / ev))

  # Diagnósticos de los residuos.
  sw <- if (n >= 3 && n <= 5000) stats::shapiro.test(e) else NULL
  ks <- lilliefors(e)
  forma <- asimetria_curtosis(e)
  jb <- n / 6 * (forma_sesgo(e)^2 + forma_exceso(e)^2 / 4)
  xs1 <- x[, -1, drop = FALSE]
  bp_r2 <- summary(stats::lm(e^2 ~ xs1))$r.squared
  bp <- n * bp_r2
  white <- prueba_white(e, xs1)
  bg <- breusch_godfrey(e, x)
  rs <- prueba_reset(m, x, y)
  diagnosticos <- data.frame(
    prueba = c("shapiro_wilk", "lilliefors", "jarque_bera", "breusch_pagan", "white", "reset", "breusch_godfrey"),
    estadistico = c(if (is.null(sw)) NA else unname(sw$statistic), ks$d, jb, bp, white$ji2, rs$f, bg$ji2),
    gl = c(NA, NA, 2, k, white$gl, rs$gl1, 1),
    p = c(if (is.null(sw)) NA else sw$p.value, ks$p, stats::pchisq(jb, 2, lower.tail = FALSE),
          stats::pchisq(bp, k, lower.tail = FALSE), white$p, rs$p, bg$p)
  )

  # Casos atípicos (residuo tipificado) e influyentes (Cook).
  base <- obtener_datos(p$datos)
  ids <- if (!is.null(op$identificador)) as.character(base[[op$identificador]][prep$filas]) else as.character(prep$filas)
  rt <- e / s$sigma
  cook <- stats::cooks.distance(m)
  marcados <- which(abs(rt) > op$umbral_residuo | cook > 4 / n)
  marcados <- marcados[order(-cook[marcados])]
  # En una base grande la lista de casos marcados se vuelve inmanejable: se
  # muestran los 100 más influyentes y un aviso dice cuántos quedaron fuera.
  recortados <- max(0L, length(marcados) - 100L)
  marcados <- utils::head(marcados, 100L)
  casos_tab <- data.frame(caso = ids[marcados], fila = prep$filas[marcados], observado = y[marcados],
                          pronosticado = stats::fitted(m)[marcados], residuo_tipificado = rt[marcados],
                          cook = cook[marcados], row.names = NULL, stringsAsFactors = FALSE)

  # Todos los casos usados, para el gráfico de residuos contra pronósticos.
  residuos_tab <- data.frame(caso = ids, fila = prep$filas, pronosticado = unname(stats::fitted(m)),
                             residuo_tipificado = unname(rt), row.names = NULL, stringsAsFactors = FALSE)

  tablas <- list(tabla("resumen", resumen), tabla("anova", anova), tabla("coeficientes", coeficientes),
                 tabla("condicion", condicion), tabla("diagnosticos", diagnosticos), tabla("casos", casos_tab),
                 tabla("residuos", residuos_tab))

  if (!is.null(op$pronosticar)) {
    nuevos <- as.data.frame(lapply(op$pronosticar, function(v) unlist(v)), check.names = FALSE,
                            stringsAsFactors = FALSE)
    faltan <- setdiff(predictoras, names(nuevos))
    if (length(faltan) > 0) detener("regresion.pronostico_incompleto", variables = faltan)
    for (v in categoricas) nuevos[[v]] <- factor(nuevos[[v]], levels = levels(d[[v]]))
    pc <- stats::predict(m, nuevos, interval = "confidence", level = op$confianza)
    pp <- stats::predict(m, nuevos, interval = "prediction", level = op$confianza)
    tablas <- c(tablas, list(tabla("pronosticos", cbind(nuevos[predictoras], pronostico = pc[, 1],
                                                       ic_inferior = pc[, 2], ic_superior = pc[, 3],
                                                       ip_inferior = pp[, 2], ip_superior = pp[, 3]))))
  }

  # Casos de la base sin valor en la dependiente pero con todas las
  # predictoras: se pronostican (como agregar casos en SPSS y guardar el
  # pronóstico con sus intervalos).
  faltantes_y <- integer(0)
  pron_falt <- NULL
  if (isTRUE(op$pronosticar_faltantes)) {
    completos_x <- stats::complete.cases(base[predictoras])
    faltantes_y <- which(is.na(base[[op$dependiente]]) & completos_x)
    if (length(faltantes_y) == 0) {
      tablas <- c(tablas, list(tabla("pronosticos_casos", data.frame(caso = character(), pronostico = numeric()))))
    } else {
      nuevos <- base[faltantes_y, predictoras, drop = FALSE]
      for (v in categoricas) nuevos[[v]] <- factor(nuevos[[v]], levels = levels(d[[v]]))
      if (any(is.na(nuevos[categoricas]))) detener("regresion.categoria_nueva")
      pc <- stats::predict(m, nuevos, interval = "confidence", level = op$confianza)
      pp <- stats::predict(m, nuevos, interval = "prediction", level = op$confianza)
      id_f <- if (!is.null(op$identificador)) as.character(base[[op$identificador]][faltantes_y]) else as.character(faltantes_y)
      pron_falt <- pc[, 1]
      tablas <- c(tablas, list(tabla("pronosticos_casos", data.frame(
        caso = id_f, base[faltantes_y, predictoras, drop = FALSE], pronostico = pc[, 1],
        ic_inferior = pc[, 2], ic_superior = pc[, 3], ip_inferior = pp[, 2], ip_superior = pp[, 3],
        check.names = FALSE, row.names = NULL, stringsAsFactors = FALSE))))
    }
  }
  if (!is.null(d_prueba)) {
    nuevos <- d_prueba[predictoras]
    for (v in categoricas) if (any(!as.character(nuevos[[v]]) %in% levels(droplevels(d[[v]])))) detener("regresion.categoria_nueva")
    pp <- stats::predict(m, nuevos, interval = "prediction", level = op$confianza)
    y_p <- d_prueba[[op$dependiente]]
    e_p <- y_p - pp[, 1]
    med <- rbind(medidas_error(y, e), medidas_error(y_p, e_p))
    tablas <- c(tablas, list(
      tabla("errores_prueba", data.frame(medida = c("mape", "mad", "msd", "rmse", "mpe", "periodos"),
                                         estimacion = med[1, ], prueba = med[2, ], stringsAsFactors = FALSE)),
      tabla("pronosticos_prueba", data.frame(
        caso = if (!is.null(op$identificador)) as.character(base[[op$identificador]][filas_prueba]) else as.character(filas_prueba),
        observado = y_p, pronostico = pp[, 1], error = e_p, ip_inferior = pp[, 2], ip_superior = pp[, 3],
        row.names = NULL, stringsAsFactors = FALSE))))
  }
  if (!is.null(pasos_tab)) tablas <- c(list(tabla("pasos", pasos_tab)), tablas)
  if (!is.null(bloques_tab)) tablas <- c(tablas, list(tabla("bloques", bloques_tab)))
  if (!is.null(wald_tab)) tablas <- c(tablas, list(tabla("wald", wald_tab)))

  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  if (length(constantes) > 0) avisos <- c(avisos, list(aviso("regresion.sin_variacion", variables = constantes)))
  if (!is.null(pasos_tab) && length(excluidas_sel) > 0) {
    avisos <- c(avisos, list(aviso("regresion.no_entraron", variables = excluidas_sel)))
  }
  if (isTRUE(rs$p < op$alfa)) avisos <- c(avisos, list(aviso("regresion.no_lineal")))
  if (is.null(sw)) avisos <- c(avisos, list(aviso("regresion.shapiro_no_aplica", casos = n)))
  if (recortados > 0) avisos <- c(avisos, list(aviso("regresion.casos_recortados", mostrados = nrow(casos_tab),
                                                     total = nrow(casos_tab) + recortados)))
  if (n / k < op$casos_por_predictora) avisos <- c(avisos, list(aviso("regresion.pocos_casos_por_predictora",
                                                                        razon = round(n / k, 1), minimo = op$casos_por_predictora)))
  # Una predictora con interacción o cuadrado no tiene un solo efecto "con lo
  # demás constante", y su VIF es alto por construcción: ni la frase ni el
  # aviso de colinealidad le aplican.
  solas <- !is.na(coeficientes$variable) & !coeficientes$variable %in% c(unlist(pares), al_cuadrado)
  legible <- ifelse(is.na(coeficientes$categoria), coeficientes$termino, paste0(coeficientes$variable, ": ", coeficientes$categoria))
  altos <- legible[solas & !is.na(coeficientes$vif) & coeficientes$vif > op$umbral_vif]
  if (length(altos) > 0) avisos <- c(avisos, list(aviso("regresion.vif_alto", variables = altos, umbral = op$umbral_vif)))
  if (length(extras) == 0 && max(condicion$indice_condicion) > 30) avisos <- c(avisos, list(aviso("regresion.condicion_alta",
                                                                           indice = max(condicion$indice_condicion))))
  if (isTRUE(!is.null(sw) && sw$p.value < op$alfa) || isTRUE(ks$p < op$alfa)) avisos <- c(avisos, list(aviso("regresion.residuos_no_normales")))
  if (isTRUE(stats::pchisq(bp, k, lower.tail = FALSE) < op$alfa)) avisos <- c(avisos, list(aviso(
    if (robustos) "regresion.heterocedasticidad_robusta" else "regresion.heterocedasticidad")))
  if (isTRUE(bg$p < op$alfa)) avisos <- c(avisos, list(aviso("regresion.autocorrelacion_orden", dw = dw)))
  if (nrow(casos_tab) > 0) avisos <- c(avisos, list(aviso("regresion.casos_marcados", casos = nrow(casos_tab) + recortados,
                                                          umbral = op$umbral_residuo)))

  p_mod <- resumen$valor[resumen$medida == "p"]
  interpretacion <- list(aviso(if (p_mod < op$alfa) "regresion.modelo_significativo" else "regresion.modelo_no_significativo",
                               dependiente = op$dependiente, r2 = s$r.squared, f = f_val,
                               gl1 = gl_reg, gl2 = gl_res, p = p_mod))
  if (!is.null(bloques_tab)) interpretacion <- c(interpretacion, lapply(seq_len(nrow(bloques_tab))[-1], function(i) {
    aviso(if (bloques_tab$p_cambio[i] < op$alfa) "regresion.bloque_mejora" else "regresion.bloque_no_mejora",
          bloque = bloques_tab$bloque[i], cambio = bloques_tab$cambio_r2[i], f = bloques_tab$f_cambio[i],
          gl1 = bloques_tab$gl1[i], gl2 = bloques_tab$gl2[i], p = bloques_tab$p_cambio[i])
  }))
  for (i in seq_along(pares)) interpretacion <- c(interpretacion, list(
    aviso(if (wald_tab$p[i] < op$alfa) "regresion.interaccion" else "regresion.sin_interaccion", variable = pares[[i]][1],
          moderadora = pares[[i]][2], dependiente = op$dependiente, f = wald_tab$f[i], gl1 = wald_tab$gl1[i],
          gl2 = wald_tab$gl2[i], p = wald_tab$p[i])))
  sig <- coeficientes[solas & coeficientes$p < op$alfa, ]
  if (nrow(sig) > 0) {
    sig <- sig[order(-abs(sig$beta)), ]
    interpretacion <- c(interpretacion, lapply(seq_len(nrow(sig)), function(i) {
      # La frase dice "más" o "menos", así que B va sin signo. Una categoría se
      # compara con la de referencia y se dice cuál es.
      cat <- !is.na(sig$categoria[i])
      sube <- sig$b[i] > 0
      aviso(if (cat && sube) "regresion.categoria_positivo" else if (cat) "regresion.categoria_negativo" else
              if (sube) "regresion.efecto_positivo" else "regresion.efecto_negativo",
            termino = sig$termino[i], variable = sig$variable[i], categoria = sig$categoria[i],
            referencia = if (cat) levels(d[[sig$variable[i]]])[1],
            dependiente = op$dependiente, b = abs(sig$b[i]), beta = sig$beta[i])
    }))
  }

  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    variables_nuevas <- list(
      list(nombre = paste0(op$dependiente, "_pronostico"), filas = c(prep$filas, faltantes_y),
           valores = c(unname(stats::fitted(m)), unname(pron_falt))),
      list(nombre = paste0(op$dependiente, "_residuo"), filas = prep$filas, valores = unname(e)))
  }

  # Q-Q de los residuos tipificados.
  qq <- tabla_qq("residuo_tipificado", residuos_tab$residuo_tipificado)
  if (!is.null(qq$puntos)) tablas <- c(tablas, list(tabla("qq_residuos", qq$puntos), tabla("qq_residuos_rectas", qq$recta)))
  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("residuos_pronosticos", "dispersion", "residuos", x = "pronosticado",
                               y = "residuo_tipificado", umbral = op$umbral_residuo, etiqueta = "caso"),
                       grafico("qq_residuos", "dispersion", "qq_residuos", x = "teorico", y = "observado",
                               rectas = "qq_residuos_rectas")),
       variables_nuevas = variables_nuevas, avisos = avisos, interpretacion = interpretacion)
}

# Covarianza HC3 (MacKinnon y White, 1985): (X'X)^-1 X' diag(e² / (1 - h)²) X
# (X'X)^-1, la de sandwich::vcovHC(type = "HC3") y cov_type = "HC3" de statsmodels.
covarianza_hc3 <- function(x, e) {
  xxi <- solve(crossprod(x))
  h <- rowSums((x %*% xxi) * x)
  v <- xxi %*% crossprod(x * (e / (1 - h))) %*% xxi
  dimnames(v) <- list(colnames(x), colnames(x))
  v
}

# Prueba RESET de Ramsey: agrega el pronóstico al cuadrado y al cubo y
# compara con F (linear_reset de statsmodels con power = 3).
prueba_reset <- function(m, x, y) {
  ajuste <- stats::fitted(m)
  x2 <- cbind(x, ajuste^2, ajuste^3)
  m2 <- stats::lm.fit(x2, y)
  if (m2$rank < ncol(x2)) return(list(f = NA_real_, gl1 = NA_real_, p = NA_real_))
  sc1 <- sum(stats::residuals(m)^2); sc2 <- sum(m2$residuals^2)
  gl1 <- 2; gl2 <- length(y) - ncol(x2)
  f <- ((sc1 - sc2) / gl1) / (sc2 / gl2)
  list(f = f, gl1 = gl1, p = stats::pf(f, gl1, gl2, lower.tail = FALSE))
}

# Selección de predictoras como en SPSS. Pasos sucesivos: en cada paso entra
# la de menor p si es menor que p_entrada y luego sale la de mayor p si es
# mayor que p_salida. Hacia adelante: solo entran. Hacia atrás: parte de
# todas y sale una por paso mientras su p sea mayor que p_salida. La p de
# una predictora es la de F parcial de su bloque de términos (la t al
# cuadrado si es numérica).
seleccionar_predictoras <- function(d, dependiente, candidatas, metodo, p_entrada, p_salida) {
  if (!metodo %in% c("pasos_sucesivos", "hacia_adelante", "hacia_atras")) {
    detener("contrato.valor_invalido", opcion = "metodo", valor = metodo)
  }
  if (p_entrada >= p_salida && metodo == "pasos_sucesivos") detener("regresion.criterios_invalidos")
  ajustar <- function(vs) {
    f <- if (length(vs)) stats::reformulate(paste0("`", vs, "`"), response = paste0("`", dependiente, "`"))
         else stats::as.formula(paste0("`", dependiente, "` ~ 1"))
    stats::lm(f, data = d)
  }
  p_de <- function(con, sin) {
    a <- stats::anova(ajustar(sin), ajustar(con))
    c(f = a$F[2], gl1 = a$Df[2], gl2 = a$Res.Df[2], p = a$`Pr(>F)`[2])
  }
  r2 <- function(vs) { s <- summary(ajustar(vs)); c(s$r.squared, s$adj.r.squared) }
  sel <- if (metodo == "hacia_atras") candidatas else character(0)
  pasos <- list()
  anotar <- function(accion, variable, prueba) {
    actual <- if (length(sel)) r2(sel) else c(0, 0)
    anterior <- if (length(pasos)) pasos[[length(pasos)]]$r2 else if (metodo == "hacia_atras") r2(candidatas)[1] else 0
    pasos[[length(pasos) + 1]] <<- list(paso = length(pasos) + 1, accion = accion, variable = variable,
                                        r2 = actual[1], r2_ajustada = actual[2], cambio_r2 = actual[1] - anterior,
                                        f_cambio = unname(prueba["f"]), gl1 = unname(prueba["gl1"]),
                                        gl2 = unname(prueba["gl2"]), p_cambio = unname(prueba["p"]),
                                        predictoras = length(sel))
  }
  if (metodo == "hacia_atras") {
    repeat {
      if (length(sel) == 0) break
      ps <- vapply(sel, function(v) p_de(sel, setdiff(sel, v))["p"], numeric(1))
      if (max(ps) <= p_salida) break
      sale <- sel[which.max(ps)]
      prueba <- p_de(sel, setdiff(sel, sale))
      sel <- setdiff(sel, sale)
      anotar("sale", sale, prueba)
    }
  } else {
    for (vuelta in seq_len(2 * length(candidatas) + 2)) {
      cambio <- FALSE
      resto <- setdiff(candidatas, sel)
      if (length(resto)) {
        ps <- vapply(resto, function(v) p_de(c(sel, v), sel)["p"], numeric(1))
        if (min(ps) < p_entrada) {
          entra <- resto[which.min(ps)]
          prueba <- p_de(c(sel, entra), sel)
          sel <- c(sel, entra)
          anotar("entra", entra, prueba)
          cambio <- TRUE
        }
      }
      if (metodo == "pasos_sucesivos" && length(sel) > 1) {
        ps <- vapply(sel, function(v) p_de(sel, setdiff(sel, v))["p"], numeric(1))
        if (max(ps) > p_salida) {
          sale <- sel[which.max(ps)]
          prueba <- p_de(sel, setdiff(sel, sale))
          sel <- setdiff(sel, sale)
          anotar("sale", sale, prueba)
          cambio <- TRUE
        }
      }
      if (!cambio) break
    }
  }
  tab <- if (length(pasos)) do.call(rbind, lapply(pasos, function(x) data.frame(x[setdiff(names(x), "r2")],
                                                                             r2 = x$r2, stringsAsFactors = FALSE)))
         else data.frame(paso = integer(), accion = character(), variable = character(), r2 = numeric())
  if (nrow(tab)) tab <- tab[c("paso", "accion", "variable", "r2", "r2_ajustada", "cambio_r2", "f_cambio", "gl1", "gl2", "p_cambio")]
  list(elegidas = sel, pasos = tab)
}

forma_sesgo <- function(e) { d <- e - mean(e); mean(d^3) / mean(d^2)^1.5 }
forma_exceso <- function(e) { d <- e - mean(e); mean(d^4) / mean(d^2)^2 - 3 }

# Prueba de White: residuos al cuadrado contra las predictoras, sus cuadrados
# y sus productos cruzados; n R² con tantos gl como regresores auxiliares.
prueba_white <- function(e, x) {
  partes <- list(x)
  k <- ncol(x)
  for (j in seq_len(k)) if (length(unique(x[, j])) > 2) partes[[length(partes) + 1]] <- x[, j]^2
  if (k > 1) for (i in 1:(k - 1)) for (j in (i + 1):k) partes[[length(partes) + 1]] <- x[, i] * x[, j]
  z <- do.call(cbind, partes)
  z <- z[, apply(z, 2, stats::sd) > 0, drop = FALSE]
  q <- qr(cbind(1, z))$rank - 1
  if (q >= length(e) - 1) return(list(ji2 = NA_real_, gl = NA_real_, p = NA_real_))
  r2 <- summary(stats::lm(e^2 ~ z))$r.squared
  list(ji2 = length(e) * r2, gl = q, p = stats::pchisq(length(e) * r2, q, lower.tail = FALSE))
}

# Breusch-Godfrey de orden 1 (la de lmtest::bgtest, con el primer residuo
# rezagado igual a 0).
breusch_godfrey <- function(e, x) {
  rezago <- c(0, e[-length(e)])
  r2 <- summary(stats::lm(e ~ x - 1 + rezago))$r.squared
  ji2 <- length(e) * r2
  list(ji2 = ji2, p = stats::pchisq(ji2, 1, lower.tail = FALSE))
}
