# Análisis previo de los datos (Hair et al., 2019, cap. 2): datos
# faltantes, valores extremos, normalidad y homocedasticidad.

# Datos faltantes ---------------------------------------------------------
#
# Cuántos faltan por variable y por caso, los patrones de ausencia y la
# prueba MCAR de Little (1988). La media y la covarianza de la prueba salen
# del algoritmo EM con todos los casos que tienen al menos un dato, como
# mcar_test de naniar y el análisis de valores perdidos de SPSS.

tecnica_faltantes <- function(p) {
  op <- combinar_opciones("faltantes", p$opciones)
  prep <- preparar_por_variable(p$datos, p$variables, numericas = FALSE)
  x <- prep$datos
  n <- nrow(x); k <- ncol(x)
  falta <- is.na(x)
  por_variable <- data.frame(variable = names(x), validos = colSums(!falta), perdidos = colSums(falta),
                             porcentaje = colMeans(falta), row.names = NULL)
  por_caso_n <- rowSums(falta)
  por_caso <- as.data.frame(table(factor(por_caso_n, levels = 0:k)), stringsAsFactors = FALSE)
  names(por_caso) <- c("variables_perdidas", "casos")
  por_caso$variables_perdidas <- as.integer(por_caso$variables_perdidas)
  por_caso <- por_caso[por_caso$casos > 0, ]
  por_caso$porcentaje <- por_caso$casos / n
  clave_patron <- apply(falta, 1, function(r) paste(ifelse(r, "1", "0"), collapse = ""))
  tabla_pat <- sort(table(clave_patron), decreasing = TRUE)
  patrones <- data.frame(t(vapply(names(tabla_pat), function(s) strsplit(s, "")[[1]] == "1", logical(k))),
                         check.names = FALSE, row.names = NULL)
  names(patrones) <- names(x)
  patrones <- cbind(patron = seq_len(nrow(patrones)), patrones, casos = as.vector(tabla_pat),
                    porcentaje = as.vector(tabla_pat) / n)

  tablas <- list(tabla("por_variable", por_variable), tabla("por_caso", por_caso), tabla("patrones", patrones, de_datos = 1 + seq_len(k)))
  avisos <- list(); interpretacion <- list()
  altas <- por_variable$variable[por_variable$porcentaje > op$umbral_variable]
  if (length(altas) > 0) avisos <- c(avisos, list(aviso("faltantes.variable_alta", variables = altas,
                                                         umbral = op$umbral_variable)))
  casos_altos <- sum(por_caso_n / k > op$umbral_caso)
  if (casos_altos > 0) avisos <- c(avisos, list(aviso("faltantes.casos_altos", casos = casos_altos,
                                                       umbral = op$umbral_caso)))
  numericas <- names(x)[vapply(x, is.numeric, logical(1))]
  if (!any(falta)) {
    interpretacion <- list(aviso("faltantes.ninguno", casos = n))
  } else if (length(numericas) >= 2 && isTRUE(op$little)) {
    l <- prueba_little(as.matrix(x[numericas]))
    if (!is.null(l)) {
      tablas <- c(tablas, list(tabla("little", data.frame(ji2 = l$ji2, gl = l$gl, p = l$p, patrones = l$patrones))))
      interpretacion <- list(aviso(if (l$p < op$alfa) "faltantes.no_mcar" else "faltantes.mcar",
                                   ji2 = l$ji2, gl = l$gl, p = l$p))
    } else {
      avisos <- c(avisos, list(aviso("faltantes.little_no_calculable")))
    }
    no_num <- setdiff(names(x), numericas)
    if (length(no_num) > 0) avisos <- c(avisos, list(aviso("faltantes.little_solo_numericas", variables = no_num)))
  }
  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("perdidos", "barras", "por_variable", x = "variable", y = "porcentaje"),
                       grafico("patrones", "mapa_patrones", "patrones", x = names(x), y = "patron")),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

em_normal <- function(x, iteraciones = 1000L, tolerancia = 1e-10) {
  n <- nrow(x); p <- ncol(x)
  mu <- colMeans(x, na.rm = TRUE)
  s <- diag(apply(x, 2, stats::var, na.rm = TRUE), p)
  # Los casos con el mismo patrón comparten las matrices de la regresión.
  clave <- apply(!is.na(x), 1, function(r) paste(as.integer(r), collapse = ""))
  grupos <- split(seq_len(n), clave)
  for (it in seq_len(iteraciones)) {
    t1 <- numeric(p); t2 <- matrix(0, p, p)
    for (filas in grupos) {
      o <- !is.na(x[filas[1], ]); m <- !o
      xo <- x[filas, , drop = FALSE]
      if (!any(m)) {
        t1 <- t1 + colSums(xo); t2 <- t2 + crossprod(xo)
        next
      }
      completo <- matrix(mu, length(filas), p, byrow = TRUE)
      cm <- s
      if (any(o)) {
        b <- s[m, o, drop = FALSE] %*% solve(s[o, o, drop = FALSE])
        completo[, o] <- xo[, o]
        completo[, m] <- sweep(t(b %*% (t(xo[, o, drop = FALSE]) - mu[o])), 2, mu[m], "+")
        cm <- matrix(0, p, p)
        cm[m, m] <- s[m, m] - b %*% s[o, m, drop = FALSE]
      }
      t1 <- t1 + colSums(completo)
      t2 <- t2 + crossprod(completo) + length(filas) * cm
    }
    mu2 <- t1 / n; s2 <- t2 / n - tcrossprod(mu2)
    cambio <- max(abs(mu2 - mu) / (abs(mu) + 1), abs(s2 - s) / (abs(s) + 1))
    mu <- mu2; s <- s2
    if (cambio < tolerancia) break
  }
  list(media = mu, covarianza = s, iteraciones = it)
}

prueba_little <- function(x) {
  x <- x[rowSums(!is.na(x)) > 0, , drop = FALSE]
  p <- ncol(x)
  em <- tryCatch(em_normal(x), error = function(e) NULL)
  if (is.null(em)) return(NULL)
  clave <- apply(!is.na(x), 1, function(r) paste(as.integer(r), collapse = ""))
  d2 <- 0; gl <- 0
  for (filas in split(seq_len(nrow(x)), clave)) {
    o <- !is.na(x[filas[1], ])
    dif <- colMeans(x[filas, o, drop = FALSE]) - em$media[o]
    d2 <- d2 + length(filas) * drop(t(dif) %*% solve(em$covarianza[o, o, drop = FALSE]) %*% dif)
    gl <- gl + sum(o)
  }
  gl <- gl - p
  list(ji2 = d2, gl = gl, p = stats::pchisq(d2, gl, lower.tail = FALSE), patrones = length(unique(clave)))
}

# Valores extremos --------------------------------------------------------
#
# Univariados: puntuación z de cada variable con sus casos válidos; umbral de
# Hair et al. (2019): 2.5 con 80 casos o menos y 4 con más (opción
# umbral_z). Multivariados: D² de Mahalanobis con los casos completos; se
# marca el caso si p < .001 con p grados de libertad (Hair et al., 2019).

tecnica_extremos <- function(p) {
  op <- combinar_opciones("extremos", p$opciones)
  prep <- preparar_por_variable(p$datos, p$variables, numericas = TRUE)
  x <- prep$datos
  base <- obtener_datos(p$datos)
  ids <- if (!is.null(op$identificador)) as.character(base[[op$identificador]] %||%
    detener("datos.variable_no_existe", variables = op$identificador)) else as.character(seq_len(nrow(x)))
  filas <- list()
  resumen <- list()
  # Una variable sin variación no tiene puntuaciones z: queda en blanco y
  # fuera de la distancia de Mahalanobis, con un aviso.
  constantes <- names(x)[vapply(x, function(z) { z <- z[!is.na(z)]; length(z) > 1 && stats::sd(z) == 0 }, logical(1))]
  # Escala: la variable tal cual o su logaritmo natural (para montos sesgados;
  # con ceros o negativos se usa ln(1 + x), con un aviso).
  logaritmo <- identical(op$escala, "logaritmo")
  con_uno <- character()
  if (logaritmo) {
    for (v in names(x)) {
      xv <- x[[v]]
      if (any(xv <= -1, na.rm = TRUE)) detener("extremos.log_negativos", variable = v)
      if (any(xv <= 0, na.rm = TRUE)) { x[[v]] <- log1p(xv); con_uno <- c(con_uno, v) } else x[[v]] <- log(xv)
    }
  }
  ric <- identical(op$regla, "ric")
  for (v in names(x)) {
    xv <- x[[v]]; ok <- !is.na(xv); n <- sum(ok)
    original <- prep$datos[[v]]
    umbral <- if (ric) op$ric_k else op$umbral_z %||% if (n <= 80) 2.5 else 4
    if (v %in% constantes) {
      resumen[[v]] <- data.frame(variable = v, casos = n, umbral = umbral, extremos = NA_integer_,
                                 z_minimo = NA_real_, z_maximo = NA_real_, limite_inferior = NA_real_, limite_superior = NA_real_)
      next
    }
    z <- (xv - mean(xv, na.rm = TRUE)) / stats::sd(xv, na.rm = TRUE)
    # Regla del rango intercuartílico (Tukey): fuera de Q1 - k RIC y Q3 + k RIC,
    # con los cuartiles lineales (los de pandas y Excel) o los de SPSS.
    q <- cuantiles(xv[ok], c(0.25, 0.75), op$cuartiles)
    lim <- if (ric) c(q[1] - umbral * diff(q), q[2] + umbral * diff(q)) else c(NA_real_, NA_real_)
    marcados <- if (ric) which(ok & (xv < lim[1] | xv > lim[2])) else which(ok & abs(z) > umbral)
    # Los límites se informan en la escala de la variable.
    lim_orig <- if (!logaritmo || !ric) lim else if (v %in% con_uno) expm1(lim) else exp(lim)
    resumen[[v]] <- data.frame(variable = v, casos = n, umbral = umbral, extremos = length(marcados),
                               z_minimo = min(z, na.rm = TRUE), z_maximo = max(z, na.rm = TRUE),
                               limite_inferior = lim_orig[1], limite_superior = lim_orig[2])
    if (length(marcados) > 0) {
      filas[[v]] <- data.frame(variable = v, caso = ids[marcados], fila = marcados, valor = original[marcados],
                               z = z[marcados], stringsAsFactors = FALSE)
    }
  }
  univariados <- if (length(filas) > 0) do.call(rbind, filas) else
    data.frame(variable = character(), caso = character(), fila = integer(), valor = numeric(), z = numeric())
  tablas <- list(tabla("resumen_univariado", do.call(rbind, resumen)), tabla("univariados", univariados))
  avisos <- list(); interpretacion <- list()
  if (length(constantes) > 0) avisos <- c(avisos, list(aviso("extremos.sin_variacion", variables = constantes)))
  if (logaritmo) avisos <- c(avisos, list(aviso("extremos.escala_log")))
  if (length(con_uno) > 0) avisos <- c(avisos, list(aviso("extremos.log_con_uno", variables = con_uno)))
  if (ric) avisos <- c(avisos, list(aviso("extremos.regla_ric", k = op$ric_k, cuartiles = paste0("cuartiles_", op$cuartiles))))
  xm <- prep$datos[setdiff(names(x), constantes)]
  completos <- stats::complete.cases(xm)
  if (ncol(xm) >= 2 && sum(completos) > ncol(xm) + 1) {
    xc <- as.matrix(xm[completos, , drop = FALSE])
    s <- stats::cov(xc)
    if (det(s) <= 0) {
      avisos <- c(avisos, list(aviso("extremos.matriz_singular")))
    } else {
      d2 <- stats::mahalanobis(xc, colMeans(xc), s)
      gl <- ncol(xc)
      pv <- stats::pchisq(d2, gl, lower.tail = FALSE)
      sel <- which(pv < op$alfa_mahalanobis)
      orden <- sel[order(-d2[sel])]
      multivariados <- data.frame(caso = ids[completos][orden], fila = which(completos)[orden], d2 = d2[orden],
                                  d2_gl = d2[orden] / gl, p = pv[orden], stringsAsFactors = FALSE)
      tablas <- c(tablas, list(
        tabla("resumen_multivariado", data.frame(casos = nrow(xc), gl = gl, umbral_p = op$alfa_mahalanobis,
                                                 extremos = length(sel), d2_maxima = max(d2))),
        tabla("multivariados", multivariados)))
      if (sum(!completos) > 0) avisos <- c(avisos, list(aviso("extremos.mahalanobis_completos",
                                                              usados = nrow(xc), total = nrow(x))))
      interpretacion <- c(interpretacion, list(aviso("extremos.multivariados", extremos = length(sel),
                                                     casos = nrow(xc), porcentaje = length(sel) / nrow(xc))))
    }
  }
  interpretacion <- c(list(if (nrow(univariados) == 0) aviso("extremos.sin_univariados") else
    aviso("extremos.univariados", extremos = nrow(univariados), variables = length(unique(univariados$variable)))),
    interpretacion)
  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("rango_z", "rango", "resumen_univariado", x = "variable",
                               y = c("z_minimo", "z_maximo"), umbral = "umbral")),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

# Normalidad --------------------------------------------------------------
#
# Por variable: asimetría y curtosis con su error estándar y su valor z
# (Hair et al., 2019: |z| > 2.58 rechaza al .01), Shapiro-Wilk (3 a 5,000
# casos, algoritmo de Royston, el de SPSS) y Kolmogorov-Smirnov con la
# corrección de Lilliefors (aproximación de Dallal y Wilkinson, la de
# nortest y SPSS).

tecnica_normalidad <- function(p) {
  op <- combinar_opciones("normalidad", p$opciones)
  prep <- preparar_por_variable(p$datos, p$variables, numericas = TRUE)
  filas <- lapply(names(prep$datos), function(v) {
    x <- prep$datos[[v]]; x <- x[!is.na(x)]; n <- length(x)
    f <- asimetria_curtosis(x)
    sw <- if (n >= 3 && n <= 5000 && stats::sd(x) > 0) stats::shapiro.test(x) else NULL
    ks <- if (n > 4 && stats::sd(x) > 0) lilliefors(x) else NULL
    data.frame(variable = v, casos = n, asimetria = f$g1, ee_asimetria = f$ee_g1, z_asimetria = f$g1 / f$ee_g1,
               curtosis = f$g2, ee_curtosis = f$ee_g2, z_curtosis = f$g2 / f$ee_g2,
               shapiro_w = if (is.null(sw)) NA_real_ else unname(sw$statistic),
               shapiro_p = if (is.null(sw)) NA_real_ else sw$p.value,
               lilliefors_d = if (is.null(ks)) NA_real_ else ks$d,
               lilliefors_p = if (is.null(ks)) NA_real_ else ks$p)
  })
  tab <- do.call(rbind, filas)
  histograma <- do.call(rbind, lapply(names(prep$datos), tabla_histograma, datos = prep$datos))
  no_normales <- tab$variable[(abs(tab$z_asimetria) > op$umbral_z | abs(tab$z_curtosis) > op$umbral_z) %in% TRUE]
  interpretacion <- list(aviso(if (length(no_normales) > 0) "normalidad.forma_no_normal" else "normalidad.forma_normal",
                               variables = no_normales, umbral = op$umbral_z))
  avisos <- list()
  grandes <- tab$variable[tab$casos > 5000]
  if (length(grandes) > 0) avisos <- c(avisos, list(aviso("normalidad.shapiro_no_aplica", variables = grandes)))
  if (any(tab$casos > 200)) avisos <- c(avisos, list(aviso("normalidad.muestra_grande")))
  list(casos = prep$casos, opciones = op,
       tablas = c(list(tabla("normalidad", tab), tabla("histograma", histograma)), tablas_qq(prep$datos)),
       graficos = list(grafico("histogramas", "histograma", "histograma", x = "desde", y = "casos",
                               hasta = "hasta", normal = "normal", panel = "variable"),
                       grafico("qq", "dispersion", "qq", x = "teorico", y = "observado", panel = "variable",
                               rectas = "qq_rectas")),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

# Gráfico de probabilidad normal (Q-Q): los valores ordenados contra los
# cuantiles de una normal estándar (puntos de ppoints, como qqnorm) y la recta
# de mínimos cuadrados entre ambos, como stats.probplot de SciPy. Con más de
# 2,000 casos se grafican 2,000 cuantiles repartidos a lo largo de la serie.
tabla_qq <- function(v, x) {
  x <- sort(x[!is.na(x)]); n <- length(x)
  if (n < 3 || stats::sd(x) == 0) return(list(puntos = NULL, recta = NULL))
  teorico <- stats::qnorm(stats::ppoints(n))
  ajuste <- stats::lm.fit(cbind(1, teorico), x)$coefficients
  r <- stats::cor(teorico, x)
  i <- if (n > 2000) unique(round(seq(1, n, length.out = 2000))) else seq_len(n)
  list(puntos = data.frame(variable = v, teorico = teorico[i], observado = x[i], stringsAsFactors = FALSE),
       recta = data.frame(variable = v, a = unname(ajuste[1]), b = unname(ajuste[2]), r = r, stringsAsFactors = FALSE))
}

tablas_qq <- function(datos, nombre = "qq") {
  partes <- lapply(names(datos), function(v) tabla_qq(v, datos[[v]]))
  puntos <- do.call(rbind, lapply(partes, `[[`, "puntos"))
  rectas <- do.call(rbind, lapply(partes, `[[`, "recta"))
  if (is.null(puntos)) {
    puntos <- data.frame(variable = character(), teorico = numeric(), observado = numeric())
    rectas <- data.frame(variable = character(), a = numeric(), b = numeric(), r = numeric())
  }
  list(tabla(nombre, puntos), tabla(paste0(nombre, "_rectas"), rectas))
}

# Intervalos del histograma (regla de Sturges, la de hist(), o uno por valor
# si son pocos enteros) con los casos de
# cada uno y los que esperaría una normal con la misma media y desviación.
tabla_histograma <- function(v, datos) {
  x <- datos[[v]]; x <- x[!is.na(x)]
  vacia <- data.frame(variable = character(), desde = numeric(), hasta = numeric(), casos = integer(),
                      normal = numeric(), media = numeric(), de = numeric(), stringsAsFactors = FALSE)
  if (length(x) < 2 || stats::sd(x) == 0) return(vacia)
  # Datos enteros con pocos valores (escalas de Likert, conteos): un
  # intervalo por valor, centrado en él.
  enteros <- all(x == round(x)) && length(unique(x)) <= 15
  cortes <- if (enteros) seq(min(x) - 0.5, max(x) + 0.5, by = 1) else "Sturges"
  h <- graphics::hist(x, breaks = cortes, plot = FALSE)
  k <- length(h$counts)
  esperados <- length(x) * diff(stats::pnorm(h$breaks, mean(x), stats::sd(x)))
  data.frame(variable = v, desde = h$breaks[-(k + 1)], hasta = h$breaks[-1], casos = h$counts,
             normal = esperados, media = mean(x), de = stats::sd(x), stringsAsFactors = FALSE)
}

lilliefors <- function(x) {
  x <- sort(x); n <- length(x)
  pz <- stats::pnorm((x - mean(x)) / stats::sd(x))
  d <- max(seq_len(n) / n - pz, pz - (seq_len(n) - 1) / n)
  if (n <= 100) { kd <- d; nd <- n } else { kd <- d * (n / 100)^0.49; nd <- 100 }
  pv <- exp(-7.01256 * kd^2 * (nd + 2.78019) + 2.99587 * kd * sqrt(nd + 2.78019) -
              0.122119 + 0.974598 / sqrt(nd) + 1.67997 / nd)
  if (pv > 0.1) {
    kk <- (sqrt(n) - 0.01 + 0.85 / sqrt(n)) * d
    pv <- if (kk <= 0.302) 1 else if (kk <= 0.5) 2.76773 - 19.828315 * kk + 80.709644 * kk^2 -
      138.55152 * kk^3 + 81.218052 * kk^4 else if (kk <= 0.9) -4.901232 + 40.662806 * kk -
      97.490286 * kk^2 + 94.029866 * kk^3 - 32.355711 * kk^4 else if (kk <= 1.31) 6.198765 -
      19.558097 * kk + 23.186922 * kk^2 - 12.234627 * kk^3 + 2.423045 * kk^4 else 0
  }
  list(d = d, p = pv)
}

# Homocedasticidad --------------------------------------------------------
#
# Levene (con la media, como SPSS) para cada variable entre los grupos y la M
# de Box para la matriz de covarianzas, con su aproximación F (la de SPSS) y
# la ji cuadrada.

tecnica_homocedasticidad <- function(p) {
  op <- combinar_opciones("homocedasticidad", p$opciones)
  if (is.null(op$grupo)) detener("contrato.falta_opcion", opcion = "grupo")
  variables <- unlist(p$variables)
  prep <- preparar_casos(p$datos, c(variables, op$grupo), p$faltantes %||% "lista", numericas = FALSE)
  x <- prep$datos[variables]
  no_num <- variables[!vapply(x, is.numeric, logical(1))]
  if (length(no_num) > 0) detener("datos.variable_no_numerica", variables = no_num)
  g <- droplevels(factor_ordenado(prep$datos[[op$grupo]], op$grupo, p$datos))
  if (nlevels(g) < 2) detener("anova.pocos_grupos", grupos = nlevels(g))
  ng <- table(g)
  if (any(ng < 2)) detener("anova.grupo_pequeno", grupos = names(ng)[ng < 2])
  # Si dentro de cada grupo todos los casos se alejan lo mismo de su media
  # (por ejemplo, grupos de dos casos o sin variación), Levene no tiene
  # varianza de error: F y p quedan en blanco con un aviso.
  sin_error <- character(0)
  lev <- do.call(rbind, lapply(variables, function(v) {
    l <- levene(x[[v]], g)
    z <- abs(x[[v]] - stats::ave(x[[v]], g))
    resto <- sum((z - stats::ave(z, g))^2)
    if (!is.finite(l$f) || resto <= 1e-12 * max(1, sum(z^2))) {
      sin_error <<- c(sin_error, v)
      l$f <- NA_real_; l$p <- NA_real_
    }
    data.frame(variable = v, f = l$f, gl1 = l$gl1, gl2 = l$gl2, p = l$p)
  }))
  tablas <- list(tabla("levene", lev))
  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  if (length(sin_error) > 0) avisos <- c(avisos, list(aviso("homocedasticidad.levene_no_calculable", variables = sin_error)))
  distintas <- lev$variable[which(lev$p < op$alfa)]
  calculadas <- lev$variable[!is.na(lev$p)]
  interpretacion <- if (length(calculadas) == 0) list() else if (length(distintas) > 0)
    list(aviso("homocedasticidad.levene_distintas", variables = distintas, grupo = op$grupo)) else if (length(sin_error) > 0)
    list(aviso("homocedasticidad.levene_iguales_en", variables = calculadas, grupo = op$grupo)) else
    list(aviso("homocedasticidad.levene_iguales", variables = distintas, grupo = op$grupo))
  if (length(variables) >= 2) {
    bm <- m_box(as.matrix(x), g)
    if (is.null(bm)) {
      avisos <- c(avisos, list(aviso("homocedasticidad.box_no_calculable")))
    } else {
      tablas <- c(tablas, list(tabla("box", data.frame(m = bm$m, f = bm$f, gl1 = bm$gl1, gl2 = bm$gl2, p = bm$p,
                                                       ji2 = bm$ji2, gl_ji2 = bm$gl1, p_ji2 = bm$p_ji2))))
      interpretacion <- c(interpretacion, list(aviso(if (bm$p < op$alfa_box) "homocedasticidad.box_distintas" else
        "homocedasticidad.box_iguales", m = bm$m, p = bm$p, alfa = op$alfa_box)))
    }
  }
  list(casos = prep$casos, opciones = op, tablas = tablas, graficos = list(),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

m_box <- function(x, g) {
  grupos <- split(as.data.frame(x), g)
  p <- ncol(x); k <- length(grupos)
  n_i <- vapply(grupos, nrow, integer(1))
  if (any(n_i <= p)) return(NULL)
  s_i <- lapply(grupos, stats::cov)
  n <- sum(n_i)
  sp <- Reduce(`+`, Map(function(s, m) (m - 1) * s, s_i, n_i)) / (n - k)
  dets <- vapply(s_i, det, numeric(1))
  if (det(sp) <= 0 || any(dets <= 0)) return(NULL)
  m <- (n - k) * log(det(sp)) - sum((n_i - 1) * log(dets))
  a1 <- (sum(1 / (n_i - 1)) - 1 / (n - k)) * (2 * p^2 + 3 * p - 1) / (6 * (p + 1) * (k - 1))
  a2 <- (sum(1 / (n_i - 1)^2) - 1 / (n - k)^2) * (p - 1) * (p + 2) / (6 * (k - 1))
  gl1 <- (k - 1) * p * (p + 1) / 2
  ji2 <- m * (1 - a1)
  if (a2 - a1^2 > 0) {
    gl2 <- (gl1 + 2) / (a2 - a1^2)
    b <- gl1 / (1 - a1 - gl1 / gl2)
    f <- m / b
  } else {
    gl2 <- (gl1 + 2) / (a1^2 - a2)
    b <- gl2 / (1 - a1 + 2 / gl2)
    f <- gl2 * m / (gl1 * (b - m))
  }
  list(m = m, f = f, gl1 = gl1, gl2 = gl2, p = stats::pf(f, gl1, gl2, lower.tail = FALSE),
       ji2 = ji2, p_ji2 = stats::pchisq(ji2, gl1, lower.tail = FALSE))
}
