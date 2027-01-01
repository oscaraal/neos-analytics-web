# Regresión logística binaria y modelos de propensión (Hair et al., 2019,
# cap. 8).
#
# Como en SPSS, el evento es la categoría mayor de la dependiente (la última
# en orden alfabético) salvo que se elija otra (opción evento). Devuelve el
# ajuste (-2LL, ómnibus, R² de Cox y Snell y de Nagelkerke, Hosmer-Lemeshow),
# los coeficientes (B, error estándar, Wald, p, Exp(B) con su intervalo), la
# tabla de clasificación con el punto de corte, y la tabla de ganancias por
# decil que usa el marketing para la propensión. Las probabilidades se
# pueden guardar como variable nueva (la puntuación de propensión).
#
# Con la opción muestra (variable y valor de estimación) el modelo se estima
# solo con esos casos y se aplica a los demás, que dan la validación con
# casos que el modelo no vio: área bajo la curva y clasificación con el mismo
# punto de corte. La propensión guardada cubre todos los casos.

tecnica_logistica <- function(p) {
  op <- combinar_opciones("logistica", p$opciones)
  if (is.null(op$dependiente)) detener("contrato.falta_opcion", opcion = "dependiente")
  predictoras <- unlist(p$variables)
  if (length(predictoras) == 0) detener("datos.sin_variables")
  if (op$dependiente %in% predictoras) detener("regresion.dependiente_es_predictora", variable = op$dependiente)
  muestra <- op$muestra
  if (!is.null(muestra) && (is.null(muestra$variable) || is.null(muestra$estimacion))) {
    detener("contrato.valor_invalido", opcion = "muestra", valor = "")
  }
  prep <- preparar_casos(p$datos, c(op$dependiente, predictoras, muestra$variable), p$faltantes %||% "lista",
                         numericas = FALSE)
  d_todos <- prep$datos
  estimacion <- if (is.null(muestra)) rep(TRUE, nrow(d_todos)) else
    mismo_texto(d_todos[[muestra$variable]], muestra$estimacion)
  if (!is.null(muestra) && (sum(estimacion) == 0 || all(estimacion))) {
    detener("logistica.muestra_sin_casos", variable = muestra$variable, valor = muestra$estimacion)
  }
  d <- d_todos
  valores <- sort(unique(d[[op$dependiente]]))
  if (length(valores) != 2) detener("logistica.dependiente_no_dicotomica", variable = op$dependiente,
                                    valores = length(valores))
  evento <- op$evento %||% valores[2]
  if (!as.character(evento) %in% as.character(valores)) detener("contrato.valor_invalido", opcion = "evento", valor = evento)
  y <- as.integer(as.character(d[[op$dependiente]]) == as.character(evento))
  categoricas <- predictoras[!vapply(d[predictoras], is.numeric, logical(1))]
  for (v in categoricas) {
    niveles <- niveles_variable(d[[v]], v)  # orden fijado por el usuario, meses en calendario
    ref <- op$referencia[[v]] %||% niveles[1]
    d[[v]] <- stats::relevel(factor(d[[v]], levels = niveles), ref = ref)
  }
  d$.y <- y
  d_todos <- d
  d <- d[estimacion, , drop = FALSE]
  y <- y[estimacion]
  f <- stats::reformulate(paste0("`", predictoras, "`"), response = ".y")
  m <- withCallingHandlers(stats::glm(f, data = d, family = stats::binomial()),
                           warning = function(w) invokeRestart("muffleWarning"))
  if (any(is.na(stats::coef(m)))) {
    detener("regresion.colinealidad_perfecta", variables = names(stats::coef(m))[is.na(stats::coef(m))])
  }
  n <- length(y); x <- stats::model.matrix(m); k <- ncol(x) - 1
  prob <- stats::fitted(m)
  ll1 <- -m$deviance / 2
  ll0 <- -m$null.deviance / 2
  omnibus <- 2 * (ll1 - ll0)
  cox <- 1 - exp(2 * (ll0 - ll1) / n)
  nagel <- cox / (1 - exp(2 * ll0 / n))
  hl <- hosmer_lemeshow(y, prob, op$grupos_hl)
  ajuste <- data.frame(
    medida = c("menos_2ll", "omnibus_ji2", "omnibus_gl", "omnibus_p", "r2_cox_snell", "r2_nagelkerke", "r2_mcfadden",
               "hosmer_lemeshow_ji2", "hosmer_lemeshow_gl", "hosmer_lemeshow_p", "casos", "eventos"),
    valor = c(-2 * ll1, omnibus, k, stats::pchisq(omnibus, k, lower.tail = FALSE), cox, nagel, 1 - ll1 / ll0,
              hl$ji2, hl$gl, hl$p, n, sum(y))
  )
  ct <- summary(m)$coefficients
  z <- stats::qnorm(1 - (1 - op$confianza) / 2)
  coeficientes <- data.frame(termino = gsub("`", "", c("constante", colnames(x)[-1])),
                             b = ct[, 1], error_estandar = ct[, 2], wald = (ct[, 1] / ct[, 2])^2, gl = 1,
                             p = stats::pchisq((ct[, 1] / ct[, 2])^2, 1, lower.tail = FALSE),
                             exp_b = exp(ct[, 1]), exp_b_inferior = exp(ct[, 1] - z * ct[, 2]),
                             exp_b_superior = exp(ct[, 1] + z * ct[, 2]), row.names = NULL)
  asignacion <- attr(x, "assign")
  coeficientes$variable <- c(NA, predictoras[asignacion[-1]])
  coeficientes$categoria <- NA_character_
  for (j in which(coeficientes$variable %in% categoricas)) {
    coeficientes$categoria[j] <- substring(coeficientes$termino[j], nchar(coeficientes$variable[j]) + 1)
  }
  coeficientes <- coeficientes[, c("termino", "variable", "categoria", setdiff(names(coeficientes),
                                                                              c("termino", "variable", "categoria")))]
  # Clasificación con el punto de corte.
  pred <- as.integer(prob >= op$corte)
  otro <- setdiff(as.character(valores), as.character(evento))
  clasificacion <- data.frame(
    observado = c(otro, as.character(evento)),
    pronosticado_no_evento = c(sum(y == 0 & pred == 0), sum(y == 1 & pred == 0)),
    pronosticado_evento = c(sum(y == 0 & pred == 1), sum(y == 1 & pred == 1))
  )
  clasificacion$porcentaje_correcto <- c(clasificacion$pronosticado_no_evento[1], clasificacion$pronosticado_evento[2]) /
    (clasificacion$pronosticado_no_evento + clasificacion$pronosticado_evento)
  acierto <- mean(pred == y)
  azar <- mean(y)^2 + (1 - mean(y))^2
  precision <- data.frame(medida = c("acierto_global", "azar_proporcional", "azar_proporcional_125", "sensibilidad",
                                     "especificidad", "auc"),
                          valor = c(acierto, azar, 1.25 * azar, mean(pred[y == 1] == 1), mean(pred[y == 0] == 0),
                                    auc(y, prob)))
  ganancias <- tabla_ganancias(y, prob, op$grupos_ganancias)
  tablas <- list(tabla("ajuste", ajuste), tabla("coeficientes", coeficientes), tabla("clasificacion", clasificacion),
                 tabla("precision", precision), tabla("hosmer_lemeshow", hl$tabla), tabla("ganancias", ganancias))
  prob_todos <- unname(stats::predict(m, newdata = d_todos, type = "response"))
  if (!is.null(muestra)) {
    yp <- d_todos$.y[!estimacion]; pp <- prob_todos[!estimacion]; predp <- as.integer(pp >= op$corte)
    vp <- sum(predp == 1 & yp == 1); fp <- sum(predp == 1 & yp == 0)
    fn <- sum(predp == 0 & yp == 1); vn <- sum(predp == 0 & yp == 0)
    tablas <- c(tablas, list(tabla("validacion", data.frame(
      medida = c("casos", "eventos", "auc", "acierto_global", "sensibilidad", "especificidad", "precision",
                 "verdaderos_positivos", "falsos_positivos", "falsos_negativos", "verdaderos_negativos"),
      valor = c(length(yp), sum(yp), auc(yp, pp), mean(predp == yp), vp / (vp + fn), vn / (vn + fp),
                if (vp + fp > 0) vp / (vp + fp) else NA, vp, fp, fn, vn)))))
    # Ganancias en la muestra de validación: lo que se usa para decidir a
    # quién dirigir una acción (por ejemplo, quintiles de propensión).
    if (length(yp) >= op$grupos_ganancias && sum(yp) > 0) {
      tablas <- c(tablas, list(tabla("ganancias_validacion", tabla_ganancias(yp, pp, op$grupos_ganancias))))
    }
  }

  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  if (!m$converged || any(abs(ct[, 1]) > 15)) avisos <- c(avisos, list(aviso("logistica.separacion")))
  epv <- min(sum(y), n - sum(y)) / k
  if (epv < op$eventos_por_predictora) avisos <- c(avisos, list(aviso("logistica.pocos_eventos", razon = round(epv, 1),
                                                                      minimo = op$eventos_por_predictora)))
  if (!is.na(hl$p) && hl$p < op$alfa) avisos <- c(avisos, list(aviso("logistica.hosmer_lemeshow_rechaza", p = hl$p)))
  interpretacion <- list(
    aviso(if (ajuste$valor[4] < op$alfa) "logistica.modelo_significativo" else "logistica.modelo_no_significativo",
          dependiente = op$dependiente, evento = as.character(evento), ji2 = omnibus, gl = k,
          p = ajuste$valor[4], r2 = nagel),
    aviso(if (acierto > 1.25 * azar) "logistica.clasifica_mejor_que_azar" else "logistica.clasifica_como_azar",
          acierto = acierto, azar = 1.25 * azar))
  sig <- coeficientes[-1, ][coeficientes$p[-1] < op$alfa, ]
  if (nrow(sig) > 0) {
    interpretacion <- c(interpretacion, lapply(seq_len(nrow(sig)), function(i) {
      # Una categoría se compara con la de referencia y se dice cuál es.
      cat <- !is.na(sig$categoria[i])
      sube <- sig$exp_b[i] > 1
      aviso(if (cat && sube) "logistica.categoria_aumenta" else if (cat) "logistica.categoria_reduce" else
              if (sube) "logistica.aumenta_probabilidad" else "logistica.reduce_probabilidad",
            termino = sig$termino[i], variable = sig$variable[i], categoria = sig$categoria[i],
            referencia = if (cat) levels(d[[sig$variable[i]]])[1],
            evento = as.character(evento), dependiente = op$dependiente, exp_b = sig$exp_b[i],
            cambio = abs(sig$exp_b[i] - 1))
    }))
  }
  interpretacion <- c(interpretacion, list(aviso("logistica.decil_superior", lift = ganancias$lift[1],
                                                  captura = ganancias$captura_acumulada[1])))
  if (!is.null(muestra)) {
    interpretacion <- c(interpretacion, list(aviso("logistica.validacion", casos = length(yp),
                                                    auc = auc(yp, pp), auc_estimacion = auc(y, prob))))
  }
  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    variables_nuevas <- list(list(nombre = paste0(op$dependiente, "_propension"), filas = prep$filas,
                                  valores = prob_todos))
  }
  op$evento <- evento
  casos <- prep$casos
  if (!is.null(muestra)) {
    # La nota de casos habla de la muestra con la que se estimó el modelo.
    casos$usados <- sum(estimacion)
    casos$excluidos <- casos$total - casos$usados
    casos$validacion <- sum(!estimacion)
  }
  list(casos = casos, opciones = op, tablas = tablas,
       graficos = list(grafico("ganancias", "lineas", "ganancias", x = "decil", y = "captura_acumulada"),
                       grafico("lift", "barras", "ganancias", x = "decil", y = "lift", referencia = 1)),
       variables_nuevas = variables_nuevas, avisos = avisos, interpretacion = interpretacion)
}

# Hosmer y Lemeshow con grupos de tamaño parecido que no separan casos con la
# misma probabilidad (el agrupamiento de SPSS).
hosmer_lemeshow <- function(y, prob, grupos) {
  orden <- order(prob)
  ps <- prob[orden]; ys <- y[orden]; n <- length(y)
  corte <- round(seq_len(grupos - 1) * n / grupos)
  # Lleva cada corte al final del bloque de empates.
  corte <- vapply(corte, function(c) max(which(ps == ps[c])), integer(1))
  corte <- unique(corte[corte < n])
  g <- findInterval(seq_len(n), corte + 1) + 1
  t <- do.call(rbind, lapply(split(seq_len(n), g), function(i) {
    data.frame(casos = length(i), observados_evento = sum(ys[i]), esperados_evento = sum(ps[i]),
               observados_no_evento = length(i) - sum(ys[i]), esperados_no_evento = length(i) - sum(ps[i]))
  }))
  t <- cbind(grupo = seq_len(nrow(t)), t)
  ji2 <- sum((t$observados_evento - t$esperados_evento)^2 / t$esperados_evento +
               (t$observados_no_evento - t$esperados_no_evento)^2 / t$esperados_no_evento)
  gl <- nrow(t) - 2
  list(ji2 = ji2, gl = gl, p = if (gl > 0) stats::pchisq(ji2, gl, lower.tail = FALSE) else NA_real_, tabla = t)
}

# Área bajo la curva ROC (estadístico de Mann-Whitney).
auc <- function(y, prob) {
  r <- rank(prob)
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Ganancias por decil de propensión, del más alto al más bajo.
tabla_ganancias <- function(y, prob, grupos) {
  orden <- order(-prob, seq_along(prob))
  n <- length(y)
  g <- ceiling(seq_len(n) * grupos / n)
  ys <- y[orden]; ps <- prob[orden]
  t <- do.call(rbind, lapply(split(seq_len(n), g), function(i) {
    data.frame(casos = length(i), eventos = sum(ys[i]), probabilidad_media = mean(ps[i]),
               probabilidad_minima = min(ps[i]))
  }))
  t <- cbind(decil = seq_len(nrow(t)), t)
  t$tasa <- t$eventos / t$casos
  t$lift <- t$tasa / mean(y)
  t$captura_acumulada <- cumsum(t$eventos) / sum(y)
  t$lift_acumulado <- (cumsum(t$eventos) / cumsum(t$casos)) / mean(y)
  t
}
