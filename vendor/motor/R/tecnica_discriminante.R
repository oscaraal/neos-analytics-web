# Análisis discriminante lineal de dos o más grupos (Hair et al., 2019,
# cap. 7), con los cálculos de SPSS:
#   - igualdad de medias por variable (lambda de Wilks y F) y M de Box;
#   - funciones discriminantes: valores propios de W^-1 B, correlación
#     canónica, lambda de Wilks de las funciones con su ji cuadrada;
#   - coeficientes no estandarizados (escalados con la covarianza combinada
#     dentro de los grupos) y estandarizados, matriz de estructura y
#     centroides;
#   - funciones de clasificación de Fisher, clasificación de los casos y
#     validación cruzada dejando uno fuera, con el criterio del azar
#     proporcional y la Q de Press.
# Probabilidades previas iguales por defecto, como SPSS (opción previas:
# "iguales" o "tamanos").
# Muestra de retención (Hair et al., 2019): con una variable de selección
# (muestra = list(variable, estimacion), como en la logística y como
# "Seleccionar" de SPSS) o al azar por
# estratos de grupo (retencion = proporción, con semilla), la función se
# estima con la muestra de análisis y clasifica a los casos retenidos.

tecnica_discriminante <- function(p) {
  op <- combinar_opciones("discriminante", p$opciones)
  if (is.null(op$grupo)) detener("contrato.falta_opcion", opcion = "grupo")
  variables <- unlist(p$variables)
  if (length(variables) == 0) detener("datos.sin_variables")
  con_variable <- !is.null(op$muestra)
  if (con_variable && (is.null(op$muestra$variable) || is.null(op$muestra$estimacion))) {
    detener("discriminante.falta_muestra")
  }
  prep <- preparar_casos(p$datos, c(variables, op$grupo, op$muestra$variable), p$faltantes %||% "lista", numericas = FALSE)
  x_todos <- as.matrix(prep$datos[variables])
  if (!is.numeric(x_todos)) detener("datos.variable_no_numerica", variables = variables[!vapply(prep$datos[variables], is.numeric, logical(1))])
  g_todos <- prep$datos[[op$grupo]]
  analisis <- muestra_analisis(prep$datos, g_todos, op, con_variable)
  x <- x_todos[analisis, , drop = FALSE]
  g <- factor(g_todos[analisis], levels = niveles_variable(g_todos[analisis], op$grupo))
  retenidos <- which(!analisis & as.character(g_todos) %in% levels(g))
  niveles <- levels(g); kg <- length(niveles); n <- nrow(x); pv <- ncol(x)
  if (kg < 2) detener("anova.pocos_grupos", grupos = kg)
  ng <- as.vector(table(g))
  if (any(ng < 2)) detener("anova.grupo_pequeno", grupos = niveles[ng < 2])
  if (n - kg <= pv) detener("datos.pocos_casos", casos = n)
  previas <- if (op$previas == "tamanos") ng / n else rep(1 / kg, kg)

  media <- colMeans(x)
  medias <- t(vapply(niveles, function(l) colMeans(x[g == l, , drop = FALSE]), numeric(pv)))
  if (pv == 1) medias <- matrix(medias, ncol = 1, dimnames = list(niveles, variables))
  w <- Reduce(`+`, lapply(niveles, function(l) { xc <- sweep(x[g == l, , drop = FALSE], 2, medias[l, ]); crossprod(xc) }))
  tt <- crossprod(sweep(x, 2, media))
  b <- tt - w
  if (det(w) <= 0) detener("discriminante.matriz_singular")
  sw <- w / (n - kg)

  # Igualdad de medias por variable.
  lambda_v <- diag(w) / diag(tt)
  f_v <- ((1 - lambda_v) / (kg - 1)) / (lambda_v / (n - kg))
  igualdad <- data.frame(variable = variables, lambda_wilks = lambda_v, f = f_v, gl1 = kg - 1, gl2 = n - kg,
                         p = stats::pf(f_v, kg - 1, n - kg, lower.tail = FALSE))
  grupos <- data.frame(grupo = niveles, casos = ng, previa = previas, medias, check.names = FALSE, row.names = NULL)

  # Funciones discriminantes.
  r <- min(kg - 1, pv)
  ew <- eigen(solve(w) %*% b)
  lam <- Re(ew$values[seq_len(r)])
  v <- Re(ew$vectors[, seq_len(r), drop = FALSE])
  # Escala de SPSS: varianza 1 de las puntuaciones dentro de los grupos.
  for (j in seq_len(r)) v[, j] <- v[, j] / sqrt(drop(t(v[, j]) %*% sw %*% v[, j]))
  const <- -drop(media %*% v)
  # Signo: la suma de los coeficientes estandarizados queda positiva. Con
  # iris reproduce los signos que publica SPSS; falta confirmarlo con otros
  # casos de SPSS.
  signo <- ifelse(colSums(v * sqrt(diag(sw))) < 0, -1, 1)
  v <- sweep(v, 2, signo, "*"); const <- const * signo
  nombres_f <- paste0("funcion_", seq_len(r))
  autovalores <- data.frame(funcion = seq_len(r), valor_propio = lam, varianza = lam / sum(lam),
                            acumulada = cumsum(lam) / sum(lam), correlacion_canonica = sqrt(lam / (1 + lam)))
  wilks <- do.call(rbind, lapply(seq_len(r), function(m) {
    lw <- prod(1 / (1 + lam[m:r]))
    ji2 <- -(n - 1 - (pv + kg) / 2) * log(lw)
    gl <- (pv - m + 1) * (kg - m)
    data.frame(desde_funcion = m, lambda_wilks = lw, ji2 = ji2, gl = gl, p = stats::pchisq(ji2, gl, lower.tail = FALSE))
  }))
  no_est <- data.frame(termino = c(variables, "constante"), rbind(v, const), row.names = NULL)
  names(no_est)[-1] <- nombres_f
  est <- data.frame(variable = variables, v * sqrt(diag(sw)), row.names = NULL)
  names(est)[-1] <- nombres_f
  rw <- stats::cov2cor(sw)
  estructura <- data.frame(variable = variables, rw %*% (v * sqrt(diag(sw))), row.names = NULL)
  names(estructura)[-1] <- nombres_f
  puntuaciones <- sweep(x %*% v, 2, const, "+")
  centroides <- data.frame(grupo = niveles, t(vapply(niveles, function(l) colMeans(puntuaciones[g == l, , drop = FALSE]),
                                                       numeric(r))), row.names = NULL)
  if (r == 1) centroides <- data.frame(grupo = niveles, funcion_1 = tapply(puntuaciones[, 1], g, mean), row.names = NULL)
  names(centroides)[-1] <- nombres_f

  # Funciones de clasificación de Fisher.
  swi <- solve(sw)
  cf <- swi %*% t(medias)
  cc <- -0.5 * colSums(t(medias) * cf) + log(previas)
  clasif_f <- data.frame(termino = c(variables, "constante"), rbind(cf, cc), row.names = NULL, check.names = FALSE)
  names(clasif_f)[-1] <- niveles
  asignar <- function(xm, cf, cc) niveles[max.col(sweep(xm %*% cf, 2, cc, "+"), ties.method = "first")]
  pred <- factor(asignar(x, cf, cc), levels = niveles)
  # Validación cruzada dejando uno fuera.
  pred_cv <- vapply(seq_len(n), function(i) {
    xi <- x[-i, , drop = FALSE]; gi <- g[-i]
    mi <- t(vapply(niveles, function(l) colMeans(xi[gi == l, , drop = FALSE]), numeric(pv)))
    if (pv == 1) mi <- matrix(mi, ncol = 1)
    wi <- Reduce(`+`, lapply(niveles, function(l) { xc <- sweep(xi[gi == l, , drop = FALSE], 2, mi[match(l, niveles), ]); crossprod(xc) }))
    si <- solve(wi / (n - 1 - kg))
    cfi <- si %*% t(mi)
    pri <- if (op$previas == "tamanos") as.vector(table(gi)) / (n - 1) else previas
    cci <- -0.5 * colSums(t(mi) * cfi) + log(pri)
    asignar(x[i, , drop = FALSE], cfi, cci)
  }, character(1))
  tabla_clas <- function(pr, tipo) {
    t <- table(g, factor(pr, levels = niveles))
    data.frame(tipo = tipo, observado = niveles, matrix(as.vector(t), kg, dimnames = list(NULL, niveles)),
               porcentaje_correcto = diag(t) / rowSums(t), check.names = FALSE, row.names = NULL)
  }
  clasificacion <- rbind(tabla_clas(pred, "original"), tabla_clas(pred_cv, "validacion_cruzada"))
  acierto <- mean(pred == g); acierto_cv <- mean(pred_cv == g)
  azar <- sum((ng / n)^2)
  q_press <- function(correctos, nn = n) (nn - correctos * kg)^2 / (nn * (kg - 1))
  precision <- data.frame(medida = c("acierto_original", "acierto_validacion_cruzada", "azar_proporcional",
                                     "azar_proporcional_125", "azar_maximo", "azar_maximo_125", "q_press", "q_press_p"),
                          valor = c(acierto, acierto_cv, azar, 1.25 * azar, max(ng) / n, 1.25 * max(ng) / n, q_press(sum(pred_cv == g)),
                                    stats::pchisq(q_press(sum(pred_cv == g)), 1, lower.tail = FALSE)))
  # Muestra de retención: se clasifica con las funciones de la de análisis y
  # el azar se calcula con las proporciones de la retención (Hair et al., 2019).
  nh <- length(retenidos)
  if (nh > 0) {
    gh <- factor(g_todos[retenidos], levels = niveles)
    pred_h <- factor(asignar(x_todos[retenidos, , drop = FALSE], cf, cc), levels = niveles)
    th <- table(gh, pred_h)
    clasificacion <- rbind(clasificacion, data.frame(tipo = "retencion", observado = niveles,
                                                     matrix(as.vector(th), kg, dimnames = list(NULL, niveles)),
                                                     porcentaje_correcto = diag(th) / rowSums(th), check.names = FALSE, row.names = NULL))
    acierto_h <- mean(pred_h == gh); nhg <- as.vector(table(gh))
    azar_h <- sum((nhg / nh)^2); qh <- q_press(sum(pred_h == gh), nh)
    precision <- rbind(precision, data.frame(
      medida = c("acierto_retencion", "azar_proporcional_retencion", "azar_proporcional_125_retencion",
                 "azar_maximo_retencion", "azar_maximo_125_retencion", "q_press_retencion", "q_press_retencion_p"),
      valor = c(acierto_h, azar_h, 1.25 * azar_h, max(nhg) / nh, 1.25 * max(nhg) / nh, qh, stats::pchisq(qh, 1, lower.tail = FALSE))))
  }
  tablas <- list(tabla("grupos", grupos, de_datos = 3 + seq_along(variables)), tabla("igualdad_medias", igualdad), tabla("autovalores", autovalores),
                 tabla("lambda_wilks", wilks), tabla("coeficientes_estandarizados", est),
                 tabla("estructura", estructura), tabla("coeficientes_no_estandarizados", no_est),
                 tabla("centroides", centroides), tabla("funciones_clasificacion", clasif_f, de_datos = 1 + seq_len(kg)),
                 tabla("clasificacion", clasificacion, de_datos = 2 + seq_len(kg)), tabla("precision", precision),
                 # Puntuación de cada caso en las funciones, para el gráfico.
                 tabla("puntuaciones", data.frame(grupo = as.character(g), puntuaciones[, seq_len(min(r, 2)), drop = FALSE],
                                                  row.names = NULL, check.names = FALSE, stringsAsFactors = FALSE) |>
                         stats::setNames(c("grupo", nombres_f[seq_len(min(r, 2))]))))
  bm <- m_box(x, g)
  if (!is.null(bm)) tablas <- c(tablas, list(tabla("box", data.frame(m = bm$m, f = bm$f, gl1 = bm$gl1, gl2 = bm$gl2, p = bm$p))))

  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  if (nh > 0) avisos <- c(avisos, list(aviso("discriminante.retencion", analisis = n, retencion = nh)))
  if (min(ng) < op$casos_por_grupo) avisos <- c(avisos, list(aviso("discriminante.grupo_pequeno", minimo = min(ng),
                                                                   recomendado = op$casos_por_grupo)))
  if (!is.null(bm) && bm$p < op$alfa_box) avisos <- c(avisos, list(aviso("homocedasticidad.box_distintas",
                                                                       m = bm$m, p = bm$p, alfa = op$alfa_box)))
  interpretacion <- list(
    aviso(if (wilks$p[1] < op$alfa) "discriminante.funciones_significativas" else "discriminante.funciones_no_significativas",
          funciones = sum(wilks$p < op$alfa), lambda = wilks$lambda_wilks[1], p = wilks$p[1]),
    aviso(if (acierto_cv > 1.25 * azar) "discriminante.clasifica_mejor_que_azar" else "discriminante.clasifica_como_azar",
          acierto = acierto_cv, azar = 1.25 * azar))
  if (nh > 0) interpretacion <- c(interpretacion, list(
    aviso(if (acierto_h > 1.25 * azar_h) "discriminante.retencion_mejor_que_azar" else "discriminante.retencion_como_azar",
          acierto = acierto_h, azar = 1.25 * azar_h, q = qh, p = stats::pchisq(qh, 1, lower.tail = FALSE))))
  # Con dos grupos, el punto de corte de la función (Hair et al., 2019): el
  # promedio de los centroides ponderado por el tamaño del otro grupo, que con
  # grupos iguales es el punto medio. Un caso con puntuación del lado de un
  # centroide se asigna a ese grupo.
  if (length(niveles) == 2) {
    z <- centroides[[nombres_f[1]]]
    corte <- (ng[1] * z[2] + ng[2] * z[1]) / sum(ng)
    tablas <- c(tablas, list(tabla("punto_corte", data.frame(
      grupo = niveles, casos = ng, centroide = z, punto_corte = corte, lado = ifelse(z > corte, "mayor", "menor")))))
    interpretacion <- c(interpretacion, list(aviso("discriminante.punto_corte", corte = corte,
                                                   alto = niveles[which.max(z)], bajo = niveles[which.min(z)])))
  }
  carga <- estructura[order(-abs(estructura$funcion_1)), ]
  altas <- carga$variable[abs(carga$funcion_1) >= op$umbral_carga]
  # Solo si la primera función separa a los grupos tiene sentido decir qué
  # variables lo hacen.
  if (wilks$p[1] < op$alfa && length(altas) > 0) {
    interpretacion <- c(interpretacion, list(aviso("discriminante.variables_que_separan",
                                                    variables = altas, umbral = op$umbral_carga)))
  }
  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    # Pronóstico y puntuaciones para todos los casos completos, también los
    # retenidos.
    punt_todos <- sweep(x_todos %*% v, 2, const, "+")
    variables_nuevas <- c(list(list(nombre = paste0(op$grupo, "_pronosticado"), filas = prep$filas,
                                    valores = asignar(x_todos, cf, cc))),
                          lapply(seq_len(r), function(j) list(nombre = paste0("discriminante_", j), filas = prep$filas,
                                                              valores = unname(punt_todos[, j]))))
  }
  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("centroides", "dispersion", "puntuaciones", x = "funcion_1",
                               y = if (r > 1) "funcion_2" else NULL, grupo = "grupo", centros = "centroides")),
       variables_nuevas = variables_nuevas, avisos = avisos, interpretacion = interpretacion)
}

# Casos de la muestra de análisis (TRUE) y de retención (FALSE).
muestra_analisis <- function(datos, g, op, con_variable) {
  n <- length(g)
  if (con_variable) {
    en <- mismo_texto(datos[[op$muestra$variable]], op$muestra$estimacion)
    if (!any(en)) detener("discriminante.muestra_vacia", valor = op$muestra$estimacion, variable = op$muestra$variable)
    return(en)
  }
  prop <- op$retencion %||% 0
  if (prop <= 0) return(rep(TRUE, n))
  if (prop >= 1) detener("discriminante.retencion_invalida")
  previa <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(previa)) suppressWarnings(rm(".Random.seed", envir = globalenv())) else
    assign(".Random.seed", previa, envir = globalenv()), add = TRUE)
  set.seed(op$semilla)
  analisis <- rep(TRUE, n)
  # Por estratos: cada grupo aporta la misma proporción a la retención.
  for (l in sort(unique(g))) {
    i <- which(g == l)
    k <- round(length(i) * prop)
    if (k > 0) analisis[i[sample.int(length(i), k)]] <- FALSE
  }
  analisis
}
