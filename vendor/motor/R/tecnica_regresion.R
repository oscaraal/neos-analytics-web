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
# su intervalo de confianza y de predicción si se piden.

tecnica_regresion <- function(p) {
  op <- combinar_opciones("regresion", p$opciones)
  if (is.null(op$dependiente)) detener("contrato.falta_opcion", opcion = "dependiente")
  predictoras <- unlist(p$variables)
  if (length(predictoras) == 0) detener("datos.sin_variables")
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
    niveles <- sort(unique(d[[v]]))
    ref <- op$referencia[[v]] %||% niveles[1]
    if (!ref %in% niveles) detener("contrato.valor_invalido", opcion = "referencia", valor = ref)
    d[[v]] <- stats::relevel(factor(d[[v]], levels = niveles), ref = ref)
  }
  y <- d[[op$dependiente]]
  f <- stats::reformulate(paste0("`", predictoras, "`"), response = paste0("`", op$dependiente, "`"))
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
  resumen <- data.frame(
    medida = c("r", "r2", "r2_ajustada", "error_estandar", "f", "gl1", "gl2", "p", "durbin_watson", "casos"),
    valor = c(sqrt(s$r.squared), s$r.squared, s$adj.r.squared, s$sigma, f_val, gl_reg, gl_res,
              stats::pf(f_val, gl_reg, gl_res, lower.tail = FALSE), dw, n)
  )
  anova <- data.frame(fuente = c("regresion", "residuo", "total"), suma_cuadrados = c(sc_reg, sc_res, sc_tot),
                      gl = c(gl_reg, gl_res, n - 1), cuadrado_medio = c(sc_reg / gl_reg, sc_res / gl_res, NA),
                      f = c(f_val, NA, NA), p = c(stats::pf(f_val, gl_reg, gl_res, lower.tail = FALSE), NA, NA))
  ct <- s$coefficients
  ic <- stats::confint(m, level = op$confianza)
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
                             tolerancia = 1 / vif, vif = vif, row.names = NULL)
  coeficientes$termino <- gsub("`", "", coeficientes$termino)
  # Cada término dice de qué variable sale y, si es ficticia, qué categoría
  # compara contra la de referencia.
  asignacion <- attr(x, "assign")
  coeficientes$variable <- c(NA, predictoras[asignacion[-1]])
  coeficientes$categoria <- NA_character_
  for (j in which(coeficientes$variable %in% categoricas)) {
    coeficientes$categoria[j] <- substring(coeficientes$termino[j], nchar(coeficientes$variable[j]) + 1)
  }
  coeficientes <- coeficientes[, c("termino", "variable", "categoria", setdiff(names(coeficientes),
                                                                              c("termino", "variable", "categoria")))]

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
  diagnosticos <- data.frame(
    prueba = c("shapiro_wilk", "lilliefors", "jarque_bera", "breusch_pagan", "white", "breusch_godfrey"),
    estadistico = c(if (is.null(sw)) NA else unname(sw$statistic), ks$d, jb, bp, white$ji2, bg$ji2),
    gl = c(NA, NA, 2, k, white$gl, 1),
    p = c(if (is.null(sw)) NA else sw$p.value, ks$p, stats::pchisq(jb, 2, lower.tail = FALSE),
          stats::pchisq(bp, k, lower.tail = FALSE), white$p, bg$p)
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

  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  if (length(constantes) > 0) avisos <- c(avisos, list(aviso("regresion.sin_variacion", variables = constantes)))
  if (is.null(sw)) avisos <- c(avisos, list(aviso("regresion.shapiro_no_aplica", casos = n)))
  if (recortados > 0) avisos <- c(avisos, list(aviso("regresion.casos_recortados", mostrados = nrow(casos_tab),
                                                     total = nrow(casos_tab) + recortados)))
  if (n / k < op$casos_por_predictora) avisos <- c(avisos, list(aviso("regresion.pocos_casos_por_predictora",
                                                                        razon = round(n / k, 1), minimo = op$casos_por_predictora)))
  altos <- coeficientes$termino[!is.na(coeficientes$vif) & coeficientes$vif > op$umbral_vif]
  if (length(altos) > 0) avisos <- c(avisos, list(aviso("regresion.vif_alto", variables = altos, umbral = op$umbral_vif)))
  if (max(condicion$indice_condicion) > 30) avisos <- c(avisos, list(aviso("regresion.condicion_alta",
                                                                           indice = round(max(condicion$indice_condicion), 1))))
  if (!is.null(sw) && sw$p.value < op$alfa || ks$p < op$alfa) avisos <- c(avisos, list(aviso("regresion.residuos_no_normales")))
  if (stats::pchisq(bp, k, lower.tail = FALSE) < op$alfa) avisos <- c(avisos, list(aviso("regresion.heterocedasticidad")))
  if (bg$p < op$alfa) avisos <- c(avisos, list(aviso("regresion.autocorrelacion", dw = round(dw, 2))))
  if (nrow(casos_tab) > 0) avisos <- c(avisos, list(aviso("regresion.casos_marcados", casos = nrow(casos_tab) + recortados,
                                                          umbral = op$umbral_residuo)))

  p_mod <- resumen$valor[resumen$medida == "p"]
  interpretacion <- list(aviso(if (p_mod < op$alfa) "regresion.modelo_significativo" else "regresion.modelo_no_significativo",
                               dependiente = op$dependiente, r2 = s$r.squared, f = round(f_val, 2),
                               gl1 = gl_reg, gl2 = gl_res, p = p_mod))
  sig <- coeficientes[-1, ][coeficientes$p[-1] < op$alfa, ]
  if (nrow(sig) > 0) {
    sig <- sig[order(-abs(sig$beta)), ]
    interpretacion <- c(interpretacion, lapply(seq_len(nrow(sig)), function(i) {
      aviso(if (sig$b[i] > 0) "regresion.efecto_positivo" else "regresion.efecto_negativo",
            termino = sig$termino[i], variable = sig$variable[i], categoria = sig$categoria[i],
            dependiente = op$dependiente, b = signif(sig$b[i], 4),
            beta = round(sig$beta[i], 3))
    }))
  }

  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    variables_nuevas <- list(
      list(nombre = paste0(op$dependiente, "_pronostico"), filas = prep$filas, valores = unname(stats::fitted(m))),
      list(nombre = paste0(op$dependiente, "_residuo"), filas = prep$filas, valores = unname(e)))
  }

  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("residuos_pronosticos", "dispersion", "residuos", x = "pronosticado",
                               y = "residuo_tipificado", umbral = op$umbral_residuo, etiqueta = "caso")),
       variables_nuevas = variables_nuevas, avisos = avisos, interpretacion = interpretacion)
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
