# PLS-SEM con rutina propia (Hair et al., 2022, A primer on PLS-SEM).
#
# Algoritmo de Lohmöller con constructos compuestos en modo A y esquema de
# ponderación por trayectorias, indicadores estandarizados, criterio de
# parada 1e-7 y hasta 300 iteraciones (los valores de SmartPLS y seminr).
# Evalúa el modelo de medida (cargas, alfa, rho_A, fiabilidad compuesta,
# AVE, Fornell-Larcker y HTMT) y el estructural (trayectorias, R², R²
# ajustada, f², efectos indirectos y totales). El bootstrap de percentiles
# con semilla fija da los intervalos y los valores p.
#
# El modelo va en las opciones:
#   constructos: {"SAT": ["sat1", "sat2", "sat3"], ...}
#   trayectorias: [["SERV", "SAT"], ["SAT", "LEA"], ...]

tecnica_pls <- function(p) {
  op <- combinar_opciones("pls", p$opciones)
  modelo <- modelo_sem(op)
  indicadores <- unlist(modelo$constructos, use.names = FALSE)
  prep <- preparar_casos(p$datos, indicadores, p$faltantes %||% "lista", numericas = TRUE)
  x <- as.matrix(prep$datos[indicadores])
  consistente <- isTRUE(op$consistente)
  est <- pls_estimar(x, modelo, op$tolerancia, op$iteraciones, consistente = consistente)
  if (!est$convergio) detener("pls.no_convergio", iteraciones = op$iteraciones)
  n <- nrow(x)
  nombres <- names(modelo$constructos)

  # Bootstrap.
  previa <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(previa)) suppressWarnings(rm(".Random.seed", envir = globalenv())) else
    assign(".Random.seed", previa, envir = globalenv()), add = TRUE)
  set.seed(op$semilla)
  especificos <- pls_caminos_especificos(modelo$matriz)
  diferencias <- pls_pares_diferencia(modelo$matriz, est$caminos)
  vec <- function(e) c(e$caminos[modelo$matriz], e$cargas_vec, e$indirectos_vec, e$totales_vec,
                       vapply(especificos, function(r) prod(e$caminos[cbind(r[-length(r)], r[-1])]), numeric(1)),
                       if (nrow(diferencias) > 0) e$caminos[cbind(diferencias$desde_1, diferencias$hacia)] -
                         e$caminos[cbind(diferencias$desde_2, diferencias$hacia)] else numeric(0))
  original <- vec(est)
  boot <- matrix(NA_real_, op$bootstrap, length(original))
  fallos <- 0L
  for (b in seq_len(op$bootstrap)) {
    i <- sample.int(n, n, replace = TRUE)
    eb <- tryCatch(pls_estimar(x[i, , drop = FALSE], modelo, op$tolerancia, op$iteraciones, completo = FALSE,
                               consistente = consistente),
                   error = function(e) NULL)
    if (is.null(eb) || !eb$convergio) { fallos <- fallos + 1L; next }
    boot[b, ] <- vec(eb)
  }
  boot <- boot[stats::complete.cases(boot), , drop = FALSE]
  if (nrow(boot) < 2) boot <- matrix(NA_real_, 0, length(original))
  a <- (1 - op$confianza) / 2
  # BCa (Efron, 1987): corrige el sesgo (z0, con las remuestras) y la
  # asimetría (aceleración, con el jackknife: el modelo sin cada caso).
  if (!op$intervalo %in% c("percentil", "bca")) detener("contrato.valor_invalido", opcion = "intervalo", valor = op$intervalo)
  bca <- NULL
  if (op$intervalo == "bca" && nrow(boot) >= 2) {
    jack <- t(vapply(seq_len(n), function(k) {
      ej <- tryCatch(pls_estimar(x[-k, , drop = FALSE], modelo, op$tolerancia, op$iteraciones, completo = FALSE,
                                 consistente = consistente), error = function(e) NULL)
      if (is.null(ej) || !ej$convergio) rep(NA_real_, length(original)) else vec(ej)
    }, numeric(length(original))))
    bca <- pls_bca(boot, original, jack, a)
  }
  resumen_boot <- function(cols) {
    r <- data.frame(
      original = original[cols], media_bootstrap = colMeans(boot[, cols, drop = FALSE]),
      error_estandar = apply(boot[, cols, drop = FALSE], 2, stats::sd),
      t = original[cols] / apply(boot[, cols, drop = FALSE], 2, stats::sd),
      p = 2 * stats::pnorm(-abs(original[cols] / apply(boot[, cols, drop = FALSE], 2, stats::sd))),
      ic_inferior = apply(boot[, cols, drop = FALSE], 2, stats::quantile, probs = a, names = FALSE, type = 7),
      ic_superior = apply(boot[, cols, drop = FALSE], 2, stats::quantile, probs = 1 - a, names = FALSE, type = 7))
    if (!is.null(bca)) { r$bca_inferior <- bca[cols, 1]; r$bca_superior <- bca[cols, 2] }
    r
  }
  np <- sum(modelo$matriz); nl <- length(est$cargas_vec); ni <- length(est$indirectos_vec)
  desde <- rownames(modelo$matriz)[which(modelo$matriz, arr.ind = TRUE)[, 1]]
  hacia <- colnames(modelo$matriz)[which(modelo$matriz, arr.ind = TRUE)[, 2]]
  trayectorias <- data.frame(desde = desde, hacia = hacia, resumen_boot(seq_len(np)), row.names = NULL)
  trayectorias$f2 <- est$f2[cbind(desde, hacia)]
  cargas <- data.frame(constructo = est$cargas_tab$constructo, indicador = est$cargas_tab$indicador,
                       peso = est$cargas_tab$peso, resumen_boot(np + seq_len(nl)), row.names = NULL)
  names(cargas)[names(cargas) == "original"] <- "carga"
  indirectos <- if (ni > 0) data.frame(est$indirectos_tab[, c("desde", "hacia")], resumen_boot(np + nl + seq_len(ni)),
                                       row.names = NULL) else NULL
  nt <- nrow(est$totales_tab); ne <- length(especificos)
  totales <- data.frame(est$totales_tab[, c("desde", "hacia")],
                        resumen_boot(np + nl + ni + seq_len(nt)), row.names = NULL)
  # Efectos indirectos específicos: cada ruta de dos o más trayectorias, con
  # el producto de sus coeficientes (Hair et al., 2022, cap. 7).
  especificos_tab <- if (ne > 0) data.frame(
    ruta = vapply(especificos, paste, character(1), collapse = " \u2192 "),
    desde = vapply(especificos, `[`, character(1), 1),
    hacia = vapply(especificos, function(r) r[length(r)], character(1)),
    resumen_boot(np + nl + ni + nt + seq_len(ne)), row.names = NULL) else NULL
  # Diferencias entre trayectorias que llegan al mismo constructo, con el
  # intervalo percentil de las mismas remuestras.
  diferencias_tab <- if (nrow(diferencias) > 0) data.frame(
    comparacion = paste0(diferencias$desde_1, " \u2192 ", diferencias$hacia, " \u2212 ",
                         diferencias$desde_2, " \u2192 ", diferencias$hacia),
    diferencias, resumen_boot(np + nl + ni + nt + ne + seq_len(nrow(diferencias))), row.names = NULL) else NULL
  if (!is.null(diferencias_tab)) names(diferencias_tab)[names(diferencias_tab) == "original"] <- "diferencia"

  tablas <- list(tabla("fiabilidad", est$fiabilidad), tabla("cargas", cargas), tabla("fornell_larcker", est$fornell, de_datos = seq_along(est$fornell)[-1]),
                 tabla("htmt", est$htmt, de_datos = seq_along(est$htmt)[-1]), tabla("trayectorias", trayectorias), tabla("r2", est$r2),
                 tabla("efectos_totales", totales), tabla("vif_internos", est$vif_internos),
                 tabla("cargas_cruzadas", est$cruzadas, de_datos = seq_along(est$cruzadas)[-(1:2)]))
  if (!is.null(indirectos)) tablas <- c(tablas, list(tabla("efectos_indirectos", indirectos)))
  if (!is.null(especificos_tab)) tablas <- c(tablas, list(tabla("indirectos_especificos", especificos_tab)))
  if (!is.null(diferencias_tab)) tablas <- c(tablas, list(tabla("diferencias_trayectorias", diferencias_tab)))
  tablas <- c(tablas, list(tabla("bootstrap", data.frame(muestras_pedidas = op$bootstrap, muestras_validas = nrow(boot),
                                                         semilla = op$semilla, iteraciones = est$iteraciones))))

  prediccion <- if (isTRUE(op$predict)) pls_predict(x, modelo, op) else NULL
  if (!is.null(prediccion)) tablas <- c(tablas, list(tabla("predict", prediccion)))

  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  if (consistente) avisos <- c(avisos, list(aviso("pls.consistente")))
  if (consistente && isTRUE(est$fuera_rango)) avisos <- c(avisos, list(aviso("pls.consistente_fuera")))
  if (fallos > 0) avisos <- c(avisos, list(aviso("pls.bootstrap_fallos", fallos = fallos)))
  bajas <- cargas$indicador[cargas$carga < op$umbral_carga]
  if (length(bajas) > 0) avisos <- c(avisos, list(aviso("pls.carga_baja", variables = bajas, umbral = op$umbral_carga)))
  ave_baja <- est$fiabilidad$constructo[est$fiabilidad$ave < 0.5]
  if (length(ave_baja) > 0) avisos <- c(avisos, list(aviso("pls.ave_baja", constructos = ave_baja)))
  cr_fuera <- est$fiabilidad$constructo[est$fiabilidad$fiabilidad_compuesta < 0.7 | est$fiabilidad$fiabilidad_compuesta > 0.95]
  if (length(cr_fuera) > 0) avisos <- c(avisos, list(aviso("pls.fiabilidad_fuera", constructos = cr_fuera)))
  htmt_alto <- est$htmt[!is.na(est$htmt$htmt) & est$htmt$htmt > op$umbral_htmt, ]
  if (nrow(htmt_alto) > 0) avisos <- c(avisos, list(aviso("pls.htmt_alto", pares = paste(htmt_alto$constructo_1, htmt_alto$constructo_2, sep = "-"),
                                                          umbral = op$umbral_htmt)))
  if (any(est$vif_internos$vif > 3, na.rm = TRUE)) avisos <- c(avisos, list(aviso("pls.vif_interno_alto")))
  # Sin bootstrap (bootstrap = 0) no hay intervalos: solo las estimaciones.
  interpretacion <- if (nrow(boot) < 2) list() else lapply(seq_len(nrow(trayectorias)), function(i) {
    tr <- trayectorias[i, ]
    sig <- tr$ic_inferior > 0 | tr$ic_superior < 0
    aviso(if (sig) "pls.trayectoria_significativa" else "pls.trayectoria_no_significativa",
          desde = tr$desde, hacia = tr$hacia, beta = tr$original, ic_inferior = tr$ic_inferior,
          ic_superior = tr$ic_superior)
  })
  interpretacion <- c(interpretacion, lapply(seq_len(nrow(est$r2)), function(i) {
    aviso("pls.varianza_explicada", constructo = est$r2$constructo[i], r2 = est$r2$r2[i],
          nivel = nivel_r2(est$r2$r2[i]))
  }))
  if (!is.null(prediccion)) {
    menores <- sum(prediccion$rmse_pls < prediccion$rmse_lm); k <- nrow(prediccion)
    poder <- if (menores == k) "alto" else if (menores == 0) "nulo" else if (menores > k / 2) "medio" else "bajo"
    interpretacion <- c(interpretacion, list(aviso("pls.poder_predictivo", menores = menores, indicadores = k, poder = poder)))
    sin_q2 <- prediccion$indicador[prediccion$q2_predict <= 0]
    if (length(sin_q2) > 0) avisos <- c(avisos, list(aviso("pls.no_mejora_media", indicadores = sin_q2)))
  }
  # Puntuaciones de los constructos (media 0 y desviación 1), de los pesos de
  # PLS también cuando las trayectorias son consistentes.
  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    z <- scale(x)
    variables_nuevas <- lapply(nombres, function(j) {
      w <- est$cargas_tab[est$cargas_tab$constructo == j, ]
      list(nombre = paste0(j, "_puntuacion"), filas = prep$filas, valores = unname(drop(z[, w$indicador, drop = FALSE] %*% w$peso)))
    })
  }
  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("modelo", "diagrama_trayectorias", "trayectorias", x = "desde", y = "hacia", valor = "original")),
       variables_nuevas = variables_nuevas, avisos = avisos, interpretacion = interpretacion)
}

# Umbrales de Hair et al. (2022) para R² en marketing.
nivel_r2 <- function(r2) if (r2 >= .75) "sustancial" else if (r2 >= .50) "moderada" else if (r2 >= .25) "debil" else "muy_debil"

modelo_sem <- function(op) {
  constructos <- lapply(op$constructos, unlist)
  if (length(constructos) < 2 || is.null(names(constructos))) detener("pls.modelo_incompleto")
  tray <- op$trayectorias
  if (length(tray) == 0) detener("pls.modelo_incompleto")
  nombres <- names(constructos)
  m <- matrix(FALSE, length(nombres), length(nombres), dimnames = list(nombres, nombres))
  for (t in tray) {
    t <- unlist(t)
    if (length(t) != 2 || !all(t %in% nombres)) detener("pls.trayectoria_invalida", trayectoria = paste(t, collapse = "-"))
    m[t[1], t[2]] <- TRUE
  }
  # El modelo debe ser recursivo (sin ciclos).
  alcanza <- m
  for (i in seq_along(nombres)) alcanza <- alcanza | (alcanza %*% m > 0)
  if (any(diag(alcanza))) detener("pls.modelo_con_ciclos")
  sueltos <- nombres[rowSums(m) + colSums(m) == 0]
  if (length(sueltos) > 0) detener("pls.constructo_sin_trayectoria", constructos = sueltos)
  list(constructos = constructos, matriz = m)
}

# Rutas de dos o más trayectorias entre constructos (para los efectos
# indirectos específicos), como vectores de nombres.
pls_caminos_especificos <- function(m) {
  nombres <- rownames(m); rutas <- list()
  extender <- function(r) {
    for (s in nombres[m[r[length(r)], ]]) {
      r2 <- c(r, s)
      if (length(r2) >= 3) rutas[[length(rutas) + 1]] <<- r2
      extender(r2)
    }
  }
  for (a in nombres) extender(a)
  rutas
}

# Pares de trayectorias que llegan al mismo constructo. Se ordenan para que la
# diferencia estimada sea positiva (la mayor menos la menor).
pls_pares_diferencia <- function(m, caminos) {
  filas <- list()
  for (j in colnames(m)) {
    ante <- rownames(m)[m[, j]]
    if (length(ante) < 2) next
    for (par in utils::combn(ante, 2, simplify = FALSE)) {
      if (caminos[par[2], j] > caminos[par[1], j]) par <- rev(par)
      filas[[length(filas) + 1]] <- data.frame(desde_1 = par[1], desde_2 = par[2], hacia = j, stringsAsFactors = FALSE)
    }
  }
  if (length(filas) == 0) data.frame(desde_1 = character(0), desde_2 = character(0), hacia = character(0)) else do.call(rbind, filas)
}

# rho_A de Dijkstra y Henseler (2015) para un bloque con pesos wj.
pls_rho_a <- function(wj, s) {
  if (length(wj) < 2) return(1)
  ww <- wj / sqrt(drop(t(wj) %*% s %*% wj))
  sfuera <- s; diag(sfuera) <- 0
  wfuera <- tcrossprod(ww); diag(wfuera) <- 0
  drop(crossprod(ww))^2 * sum(ww %*% t(ww) * sfuera) / sum(wfuera * tcrossprod(ww))
}

pls_estimar <- function(x, modelo, tolerancia, iteraciones, completo = TRUE, consistente = FALSE) {
  # Todo el algoritmo trabaja sobre la matriz de correlaciones de los
  # indicadores: las puntuaciones son combinaciones lineales de indicadores
  # estandarizados, así que sus correlaciones, las cargas y los pesos salen
  # de R sin recorrer los casos en cada iteración.
  rx <- stats::cor(x)
  if (any(!is.finite(rx))) stop("indicador constante")
  bloques <- modelo$constructos
  nombres <- names(bloques); k <- length(nombres)
  m <- modelo$matriz
  ind <- colnames(x)
  bloque <- matrix(0, length(ind), k, dimnames = list(ind, nombres))
  for (j in nombres) bloque[bloques[[j]], j] <- 1
  normalizar <- function(w) w / rep(sqrt(colSums(w * (rx %*% w))), each = nrow(w))
  w <- normalizar(bloque)
  convergio <- FALSE
  for (it in seq_len(iteraciones)) {
    ry <- crossprod(w, rx %*% w)
    # Esquema de trayectorias: regresión sobre los antecedentes,
    # correlación con los consecuentes.
    e <- matrix(0, k, k, dimnames = list(nombres, nombres))
    for (j in nombres) {
      ante <- nombres[m[, j]]
      if (length(ante) > 0) e[ante, j] <- solve(ry[ante, ante, drop = FALSE], ry[ante, j])
      cons <- nombres[m[j, ]]
      if (length(cons) > 0) e[cons, j] <- ry[cons, j]
    }
    # Modo A: pesos = covarianzas de los indicadores con el proxy interno.
    w_nuevo <- normalizar((rx %*% w %*% e) * bloque)
    cambio <- max(abs(w_nuevo - w))
    w <- w_nuevo
    if (cambio < tolerancia) { convergio <- TRUE; break }
  }
  ry <- crossprod(w, rx %*% w)
  cargas_mat <- rx %*% w
  cruzadas <- cargas_mat
  rho_a <- vapply(nombres, function(j) pls_rho_a(w[bloques[[j]], j], rx[bloques[[j]], bloques[[j]], drop = FALSE]), numeric(1))
  fuera_rango <- FALSE
  if (consistente) {
    # PLSc (Dijkstra y Henseler, 2015): las correlaciones entre constructos
    # se corrigen por atenuación con rho_A y las cargas son
    # sqrt(rho_A) * w / (w'w); las trayectorias salen de la matriz corregida.
    if (any(rho_a <= 0 | !is.finite(rho_a))) stop("rho_A no positiva")
    ry <- ry / sqrt(tcrossprod(rho_a)); diag(ry) <- 1
    fuera_rango <- any(abs(ry[upper.tri(ry)]) >= 1)
    for (j in nombres) {
      b <- bloques[[j]]; wj <- w[b, j]
      cargas_mat[b, j] <- sqrt(rho_a[j]) * wj / sum(wj^2)
    }
  }
  w <- lapply(stats::setNames(nombres, nombres), function(j) stats::setNames(w[bloques[[j]], j], bloques[[j]]))
  caminos <- matrix(0, k, k, dimnames = list(nombres, nombres))
  r2 <- stats::setNames(rep(NA_real_, k), nombres)
  endogenos <- nombres[colSums(m) > 0]
  vif_int <- list()
  for (j in endogenos) {
    ante <- nombres[m[, j]]
    b <- solve(ry[ante, ante, drop = FALSE], ry[ante, j])
    caminos[ante, j] <- b
    r2[j] <- sum(b * ry[ante, j])
    if (completo) {
      vif <- if (length(ante) > 1) diag(solve(ry[ante, ante])) else 1
      vif_int[[j]] <- data.frame(predictor = ante, constructo = j, vif = unname(vif))
    }
  }
  # f²: cambio en R² al quitar cada antecedente.
  f2 <- matrix(NA_real_, k, k, dimnames = list(nombres, nombres))
  for (j in endogenos) {
    ante <- nombres[m[, j]]
    for (a in ante) {
      resto <- setdiff(ante, a)
      r2_sin <- if (length(resto) == 0) 0 else sum(solve(ry[resto, resto, drop = FALSE], ry[resto, j]) * ry[resto, j])
      f2[a, j] <- (r2[j] - r2_sin) / (1 - r2[j])
    }
  }
  # Efectos totales e indirectos (series de la matriz de caminos).
  total <- matrix(0, k, k, dimnames = list(nombres, nombres)); potencia <- caminos
  for (i in seq_len(k)) { total <- total + potencia; potencia <- potencia %*% caminos }
  indirecto <- total - caminos
  ind_pos <- which(abs(indirecto) > 0 & !is.na(indirecto), arr.ind = TRUE)
  tot_pos <- which(abs(total) > 0, arr.ind = TRUE)
  base <- list(convergio = convergio, iteraciones = it, caminos = caminos, fuera_rango = fuera_rango,
               cargas_vec = unlist(lapply(nombres, function(j) cargas_mat[bloques[[j]], j]), use.names = FALSE),
               indirectos_vec = indirecto[ind_pos], totales_vec = total[tot_pos])
  if (!completo) return(base)
  # Medida.
  cargas_tab <- do.call(rbind, lapply(nombres, function(j) {
    data.frame(constructo = j, indicador = bloques[[j]], peso = unname(w[[j]]),
               carga = unname(cargas_mat[bloques[[j]], j]), stringsAsFactors = FALSE)
  }))
  fiab <- do.call(rbind, lapply(nombres, function(j) {
    b <- bloques[[j]]; l <- cargas_tab$carga[cargas_tab$constructo == j]; q <- length(b)
    alfa <- if (q > 1) q / (q - 1) * (1 - q / sum(rx[b, b])) else 1
    data.frame(constructo = j, indicadores = q, alfa = alfa, rho_a = unname(rho_a[j]),
               fiabilidad_compuesta = sum(l)^2 / (sum(l)^2 + sum(1 - l^2)), ave = mean(l^2))
  }))
  fornell <- data.frame(constructo = nombres, ry, check.names = FALSE, row.names = NULL)
  for (i in seq_len(k)) fornell[i, i + 1] <- sqrt(fiab$ave[i])
  htmt <- htmt_tabla(rx, bloques)
  cruzadas_tab <- data.frame(constructo = rep(nombres, lengths(bloques)),
                             indicador = unlist(bloques, use.names = FALSE),
                             cruzadas[unlist(bloques, use.names = FALSE), , drop = FALSE],
                             check.names = FALSE, row.names = NULL)
  c(base, list(
    f2 = f2, cruzadas = cruzadas_tab, cargas_tab = cargas_tab,
    indirectos_tab = data.frame(desde = nombres[ind_pos[, 1]], hacia = nombres[ind_pos[, 2]], stringsAsFactors = FALSE),
    totales_tab = data.frame(desde = nombres[tot_pos[, 1]], hacia = nombres[tot_pos[, 2]], stringsAsFactors = FALSE),
    r2 = data.frame(constructo = endogenos, r2 = r2[endogenos],
                    r2_ajustada = 1 - (1 - r2[endogenos]) * (nrow(x) - 1) /
                      (nrow(x) - colSums(m)[endogenos] - 1), row.names = NULL),
    fiabilidad = fiab, fornell = fornell, htmt = htmt, vif_internos = do.call(rbind, vif_int)
  ))
}

# HTMT de Henseler, Ringle y Sarstedt (2015): media de las correlaciones entre
# los indicadores de dos constructos entre la media geométrica de las
# correlaciones dentro de cada uno.
htmt_tabla <- function(rx, bloques) {
  # Henseler, Ringle y Sarstedt (2015): con los valores absolutos de las
  # correlaciones, para que un constructo con signo contrario no dé HTMT negativa.
  rx <- abs(rx)
  do.call(rbind, utils::combn(names(bloques), 2, function(par) {
    a <- bloques[[par[1]]]; b <- bloques[[par[2]]]
    mono <- function(bl) { if (length(bl) < 2) return(NA_real_); r <- rx[bl, bl]; mean(r[upper.tri(r)]) }
    data.frame(constructo_1 = par[1], constructo_2 = par[2], htmt = mean(rx[a, b]) / sqrt(mono(a) * mono(b)))
  }, simplify = FALSE))
}

# Intervalos BCa de cada columna de las remuestras: z0 con la proporción de
# remuestras por debajo del original (los empates cuentan la mitad) y la
# aceleración con el jackknife; los cuantiles ajustados con el tipo 7.
pls_bca <- function(boot, original, jack, a) {
  t(vapply(seq_along(original), function(j) {
    b <- boot[, j]
    prop <- (sum(b < original[j]) + 0.5 * sum(b == original[j])) / length(b)
    if (prop <= 0 || prop >= 1) return(c(NA_real_, NA_real_))
    z0 <- stats::qnorm(prop)
    jj <- jack[!is.na(jack[, j]), j]
    d <- mean(jj) - jj
    acel <- if (sum(d^2) > 0) sum(d^3) / (6 * sum(d^2)^1.5) else 0
    ajustar <- function(q) { z <- stats::qnorm(q); stats::pnorm(z0 + (z0 + z) / (1 - acel * (z0 + z))) }
    stats::quantile(b, c(ajustar(a), ajustar(1 - a)), names = FALSE, type = 7)
  }, numeric(2)))
}

# PLSpredict (Shmueli et al., 2016, 2019): validación cruzada de k pliegues
# repetida. En cada pliegue el modelo se estima sin los casos apartados. De
# ellos solo se usan los indicadores de los constructos exógenos: sus
# puntuaciones avanzan por las trayectorias hasta cada constructo endógeno, y
# de ahí a sus indicadores. Se compara con una regresión lineal (LM) de cada
# indicador sobre todos los indicadores exógenos, y Q² con la media de la
# muestra de entrenamiento. Los errores de todas las repeticiones cuentan
# juntos, como en SmartPLS y en el cuaderno del Tema 6 de LMK3082.
pls_predict <- function(x, modelo, op) {
  n <- nrow(x); k <- as.integer(op$pliegues)
  if (k < 2 || k > n) detener("contrato.valor_invalido", opcion = "pliegues", valor = k)
  m <- modelo$matriz; bloques <- modelo$constructos
  endogenos <- colnames(m)[colSums(m) > 0]
  salida <- unlist(bloques[endogenos], use.names = FALSE)
  de <- rep(endogenos, lengths(bloques[endogenos]))
  exogenos <- setdiff(names(bloques), endogenos)
  if (length(exogenos) == 0) detener("pls.predict_fallo")
  ante <- unlist(bloques[exogenos], use.names = FALSE)
  # Orden en que avanzan las puntuaciones: un constructo entra cuando ya
  # entraron sus antecedentes (el modelo es recursivo).
  orden <- character(0)
  while (length(orden) < length(endogenos)) {
    listos <- Filter(function(j) all(rownames(m)[m[, j] != 0] %in% c(exogenos, orden)), setdiff(endogenos, orden))
    if (length(listos) == 0) detener("pls.predict_fallo")
    orden <- c(orden, listos)
  }
  y <- x[, salida, drop = FALSE]
  cero <- stats::setNames(numeric(length(salida)), salida)
  suma <- list(pls = cero, lin = cero, media = cero); absoluto <- suma
  anotar <- function(cual, e) {
    suma[[cual]] <<- suma[[cual]] + colSums(e^2)
    absoluto[[cual]] <<- absoluto[[cual]] + colSums(abs(e))
  }
  set.seed(op$semilla)
  for (r in seq_len(op$repeticiones)) {
    pliegue <- sample(rep_len(seq_len(k), n))
    for (i in seq_len(k)) {
      fuera <- pliegue == i
      xe <- x[!fuera, , drop = FALSE]
      est <- tryCatch(pls_estimar(xe, modelo, op$tolerancia, op$iteraciones), error = function(e) NULL)
      if (is.null(est) || !est$convergio) detener("pls.predict_fallo")
      mu <- colMeans(xe); s <- apply(xe, 2, stats::sd)
      z <- sweep(sweep(x[fuera, , drop = FALSE], 2, mu), 2, s, "/")
      tab <- est$cargas_tab
      punt <- matrix(0, sum(fuera), length(bloques), dimnames = list(NULL, names(bloques)))
      for (j in exogenos) { w <- tab[tab$constructo == j, ]; punt[, j] <- z[, w$indicador, drop = FALSE] %*% w$peso }
      for (j in orden) punt[, j] <- punt %*% est$caminos[colnames(punt), j]
      carga <- stats::setNames(tab$carga, tab$indicador)[salida]
      yf <- y[fuera, , drop = FALSE]
      centro <- matrix(mu[salida], sum(fuera), length(salida), byrow = TRUE)
      anotar("pls", yf - centro - sweep(punt[, de, drop = FALSE], 2, s[salida] * carga, "*"))
      b <- stats::lm.fit(cbind(1, xe[, ante, drop = FALSE]), xe[, salida, drop = FALSE])$coefficients
      b <- matrix(b, ncol = length(salida)); b[is.na(b)] <- 0
      anotar("lin", yf - cbind(1, x[fuera, ante, drop = FALSE]) %*% b)
      anotar("media", yf - centro)
    }
  }
  total <- n * op$repeticiones
  rmse <- lapply(suma, function(v) sqrt(v / total))
  data.frame(constructo = de, indicador = salida, q2_predict = 1 - suma$pls / suma$media,
             rmse_pls = rmse$pls, mae_pls = absoluto$pls / total, rmse_lm = rmse$lin, mae_lm = absoluto$lin / total,
             diferencia_rmse = rmse$pls - rmse$lin, row.names = NULL)
}
