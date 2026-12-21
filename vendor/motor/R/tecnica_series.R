# Series de tiempo y pronósticos (Hanke y Wichern, 2010, con las
# convenciones de Minitab, el programa de LMK3082 y LMK4022).
#
# Las filas de la base están en orden de tiempo. La variable es la serie;
# los valores ausentes no se admiten porque rompen el orden.

serie_de <- function(p) {
  variables <- unlist(p$variables)
  if (length(variables) != 1) detener("series.una_variable", variables = length(variables))
  base <- obtener_datos(p$datos)
  if (!variables %in% names(base)) detener("datos.variable_no_existe", variables = variables)
  y <- base[[variables]]
  if (!is.numeric(y)) detener("datos.variable_no_numerica", variables = variables)
  # Periodos vacíos al final (por pronosticar, con sus covariables): no son
  # parte de la serie.
  ultimo <- max(c(0L, which(!is.na(y))))
  y <- y[seq_len(ultimo)]
  if (anyNA(y)) detener("series.valores_ausentes", variable = variables, ausentes = sum(is.na(y)))
  list(y = y, nombre = variables,
       casos = list(total = length(y), usados = length(y), excluidos = 0L, tratamiento = "ninguno"))
}

# Autocorrelación ----------------------------------------------------------
#
# Autocorrelaciones de la serie y de sus primeras diferencias, con el error
# estándar de Bartlett, el valor t y la Q de Ljung-Box, como la función de
# autocorrelación de Minitab.

tecnica_autocorrelacion <- function(p) {
  op <- combinar_opciones("autocorrelacion", p$opciones)
  s <- serie_de(p)
  n <- length(s$y)
  rezagos <- op$rezagos %||% min(n %/% 4, 24L)
  acf_tabla <- function(y, serie) {
    m <- length(y)
    if (m <= rezagos + 1) detener("series.serie_corta", casos = m, minimo = rezagos + 2)
    d <- y - mean(y)
    r <- vapply(seq_len(rezagos), function(k) sum(d[1:(m - k)] * d[(k + 1):m]) / sum(d^2), numeric(1))
    ee <- sqrt((1 + 2 * c(0, cumsum(r^2)[-rezagos])) / m)
    q <- m * (m + 2) * cumsum(r^2 / (m - seq_len(rezagos)))
    data.frame(serie = serie, rezago = seq_len(rezagos), autocorrelacion = r, error_estandar = ee, t = r / ee,
               ljung_box = q, gl = seq_len(rezagos), p = stats::pchisq(q, seq_len(rezagos), lower.tail = FALSE))
  }
  t1 <- acf_tabla(s$y, "original")
  t2 <- acf_tabla(diff(s$y), "primera_diferencia")
  z <- stats::qnorm(0.975)
  interpretar <- function(t) {
    sig <- t$rezago[abs(t$autocorrelacion) > z * t$error_estandar]
    if (length(sig) == 0) return("ruido")
    if (all(seq_len(min(3, nrow(t))) %in% sig) && t$autocorrelacion[1] > 0 &&
        t$autocorrelacion[min(3, nrow(t))] > 0) return("tendencia")
    if (!is.null(op$estacionalidad) && op$estacionalidad %in% sig) return("estacional")
    "autocorrelada"
  }
  claves <- c(ruido = "series.patron_ruido", tendencia = "series.patron_tendencia",
              estacional = "series.patron_estacional", autocorrelada = "series.patron_autocorrelada")
  interpretacion <- list(aviso(claves[[interpretar(t1)]], serie = "original", variable = s$nombre),
                         aviso(claves[[interpretar(t2)]], serie = "primera_diferencia", variable = s$nombre))
  list(casos = s$casos, opciones = c(op, list(rezagos = rezagos)), tablas = list(tabla("autocorrelacion", rbind(t1, t2))),
       graficos = list(grafico("correlograma", "barras_con_limites", "autocorrelacion", x = "rezago", y = "autocorrelacion",
                               panel = "serie")),
       variables_nuevas = list(), avisos = list(), interpretacion = interpretacion)
}

# Pronósticos --------------------------------------------------------------
#
# Métodos: ingenuo, promedio, promedio móvil, suavización exponencial simple,
# Holt (tendencia), Winters (tendencia y estacionalidad, multiplicativo o
# aditivo), descomposición clásica y regresión con tendencia y
# estacionalidad. Cada método da el ajuste dentro de la muestra, las medidas
# de error de Minitab (MAPE, MAD y MSD) y los pronósticos hacia adelante. La
# combinación ponderada de métodos se pide con metodo = "combinacion",
# combinar = lista de métodos y pesos.

tecnica_pronostico <- function(p) {
  op <- combinar_opciones("pronostico", p$opciones)
  s <- serie_de(p)
  y <- s$y; n <- length(y)
  if (!op$inicio %in% c("minitab", "primer_valor")) detener("contrato.valor_invalido", opcion = "inicio", valor = op$inicio)
  # Ventana de evaluación: los periodos donde se miden los errores y donde se
  # eligen las constantes que no se dieron (todos, si no se dice).
  desde <- as.integer(op$evaluar_desde %||% 1L); hasta <- as.integer(op$evaluar_hasta %||% n)
  if (is.na(desde) || is.na(hasta) || desde < 1 || hasta > n || desde > hasta) {
    detener("series.ventana_invalida", desde = op$evaluar_desde %||% 1, hasta = op$evaluar_hasta %||% n, casos = n)
  }
  prueba <- as.integer(op$prueba %||% 0L)
  if (prueba < 0 || prueba >= n - 2) detener("series.prueba_invalida", prueba = prueba, casos = n)
  # Con periodos de prueba, la ventana de ajuste termina donde empieza la
  # prueba (calibración y prueba no se cruzan), salvo que se diga otra cosa.
  cruza_prueba <- FALSE
  if (prueba > 0) {
    if (is.null(op$evaluar_hasta)) hasta <- min(hasta, n - prueba) else cruza_prueba <- hasta > n - prueba
    if (desde > hasta) detener("series.ventana_invalida", desde = desde, hasta = hasta, casos = n)
  }
  ventana_para <- function(m) { v <- seq_len(m) >= desde & seq_len(m) <= hasta; v }
  calendario <- if (op$metodo == "regresion_tendencia") calendario_regresion(p, op, n) else NULL
  ajuste_metodo <- function(metodo, y, h) {
    v <- ventana_para(length(y))
    switch(metodo,
           ingenuo = pron_ingenuo(y, h),
           ingenuo_estacional = pron_ingenuo_estacional(y, h, periodo(op)),
           promedio = pron_promedio(y, h),
           promedio_movil = pron_promedio_movil(y, h, op$longitud),
           suavizacion_simple = pron_ses(y, h, op$alfa, op$inicio, v),
           holt = pron_holt(y, h, op$alfa, op$gamma, op$inicio, v),
           winters = pron_winters(y, h, op$alfa, op$gamma, op$delta, periodo(op), op$tipo_estacional, op$inicio, v),
           descomposicion = pron_descomposicion(y, h, periodo(op), op$tipo_estacional, as.integer(unlist(op$excluir_periodos))),
           regresion_tendencia = pron_regresion(y, h, op$estacionalidad, calendario$x),
           detener("contrato.valor_invalido", opcion = "metodo", valor = metodo))
  }
  ajustar <- function(y, h) {
    if (op$metodo != "combinacion") return(ajuste_metodo(op$metodo, y, h))
    if (length(op$combinar) < 2) detener("series.combinacion_incompleta")
    metodos <- vapply(op$combinar, function(c) c$metodo, character(1))
    pesos <- vapply(op$combinar, function(c) as.numeric(c$peso), numeric(1))
    pesos <- pesos / sum(pesos)
    partes <- lapply(metodos, ajuste_metodo, y = y, h = h)
    ajustado <- Reduce(`+`, Map(function(a, w) a$ajustado * w, partes, pesos))
    futuro <- Reduce(`+`, Map(function(a, w) a$futuro * w, partes, pesos))
    list(ajustado = ajustado, futuro = futuro, parametros = data.frame(parametro = metodos, valor = pesos))
  }
  r <- ajustar(y, op$horizonte)
  e <- y - r$ajustado
  ok <- !is.na(e) & ventana_para(n)
  errores <- data.frame(medida = c("mape", "mad", "msd", "rmse", "mpe", "casos_evaluados"),
                        valor = medidas_error(y[ok], e[ok]))
  # MASE (Hyndman y Koehler, 2006): el MAD entre el MAD del ingenuo dentro de
  # la muestra (el simple y, con estacionalidad, el estacional), en la misma
  # ventana. Menos de 1: mejor que el ingenuo.
  L <- if (!is.null(op$estacionalidad) && op$estacionalidad >= 2) as.integer(op$estacionalidad) else NULL
  escala_mase <- function(yy, m, v) {
    t <- which(v & seq_along(yy) > m)
    if (length(t) == 0) return(NA_real_)
    d <- mean(abs(yy[t] - yy[t - m]))
    if (d == 0) NA_real_ else d
  }
  escalas <- c(mase = escala_mase(y, 1L, ventana_para(n)),
               mase_estacional = if (is.null(L)) NA_real_ else escala_mase(y, L, ventana_para(n)))
  if (is.null(L)) escalas <- escalas[1]
  filas_mase <- data.frame(medida = names(escalas), valor = errores$valor[2] / unname(escalas))
  errores <- rbind(errores[1:5, ], filas_mase, errores[6, ])
  # Prueba fuera de la muestra: el método se ajusta sin los últimos periodos
  # y sus pronósticos, congelados en ese origen, se comparan con lo real.
  prueba_tab <- NULL
  if (prueba > 0) {
    entrena <- y[seq_len(n - prueba)]
    rp <- ajustar(entrena, prueba)
    real <- y[n - prueba + seq_len(prueba)]
    ep <- real - rp$futuro
    entrena_v <- seq_len(n - prueba) >= desde & seq_len(n - prueba) <= min(hasta, n - prueba)
    esc_p <- c(escala_mase(entrena, 1L, entrena_v), if (!is.null(L)) escala_mase(entrena, L, entrena_v))
    mp <- medidas_error(real, ep)
    errores$prueba <- c(mp[1:5], mp[2] / esc_p, mp[6])
    prueba_tab <- data.frame(periodo = n - prueba + seq_len(prueba), observado = real, pronostico = rp$futuro, error = ep)
    parametros_prueba <- rp$parametros
  }
  # Periodo a periodo, como la tabla de la actividad 3.1: error, error
  # absoluto, al cuadrado y en porcentaje del valor real.
  serie_tab <- data.frame(periodo = seq_len(n), observado = y, ajustado = r$ajustado, error = e,
                          error_absoluto = abs(e), error_cuadrado = e^2,
                          error_porcentual = ifelse(y == 0, NA_real_, e / y * 100), en_ventana = ventana_para(n))
  futuro <- data.frame(periodo = n + seq_len(op$horizonte), pronostico = r$futuro)
  tablas <- list(tabla("errores", errores), tabla("parametros", r$parametros), tabla("serie", serie_tab),
                 tabla("pronosticos", futuro))
  if (!is.null(prueba_tab)) tablas <- c(tablas, list(tabla("prueba", prueba_tab)))
  # Los parámetros con que se pronosticó la prueba (ajustados sin ella), para
  # que el pronóstico de prueba se pueda reproducir a mano.
  if (!is.null(prueba_tab) && !is.null(parametros_prueba)) tablas <- c(tablas, list(tabla("parametros_prueba", parametros_prueba)))
  if (!is.null(r$extra)) tablas <- c(tablas, r$extra)
  # Pesos de la suavización exponencial simple: cuánto pesa cada dato pasado
  # en el pronóstico, alfa (1 - alfa)^k, hasta juntar el 99 % (máximo 30).
  if (op$metodo == "suavizacion_simple") {
    a <- r$parametros$valor[r$parametros$parametro == "alfa"][1]
    if (!is.na(a) && a > 0 && a < 1) {
      k <- 0:29
      w <- a * (1 - a)^k
      corte <- min(30L, which(cumsum(w) >= 0.99)[1] %||% 30L)
      tablas <- c(tablas, list(tabla("pesos", data.frame(retraso = k[seq_len(corte)], peso = w[seq_len(corte)],
                                                         peso_acumulado = cumsum(w)[seq_len(corte)]))))
      memoria <- which(cumsum(w) >= 0.9)[1] %||% 30L
      interpretacion_pesos <- aviso("series.pesos_ses", alfa = round(a, 3), periodos = memoria, edad = round((1 - a) / a, 2))
    }
  }
  avisos <- list()
  if (!is.null(r$avisos)) avisos <- c(avisos, r$avisos)
  if (!is.null(calendario)) avisos <- c(avisos, calendario$avisos)
  if (any(y[ok] == 0)) avisos <- c(avisos, list(aviso("series.mape_con_ceros")))
  if (desde > 1 || hasta < n) avisos <- c(avisos, list(aviso("series.ventana", desde = desde, hasta = hasta)))
  if (cruza_prueba) avisos <- c(avisos, list(aviso("series.ventana_cruza_prueba", hasta = hasta, inicio = n - prueba + 1)))
  interpretacion <- list(aviso("series.error_pronostico", metodo = op$metodo, mape = round(errores$valor[1], 2),
                               mad = round(errores$valor[2], 2), horizonte = op$horizonte))
  if (!is.na(errores$valor[6])) interpretacion <- c(interpretacion, list(aviso(
    if (errores$valor[6] < 1) "series.mase_mejor" else "series.mase_peor", mase = round(errores$valor[6], 3))))
  if (exists("interpretacion_pesos", inherits = FALSE)) interpretacion <- c(interpretacion, list(interpretacion_pesos))
  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    variables_nuevas <- list(
      list(nombre = paste0(s$nombre, "_pronostico"), filas = seq_len(n), valores = unname(r$ajustado)),
      list(nombre = paste0(s$nombre, "_error"), filas = seq_len(n), valores = unname(e)))
  }
  list(casos = s$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("serie", "lineas", "serie", x = "periodo", y = c("observado", "ajustado"))),
       variables_nuevas = variables_nuevas, avisos = avisos, interpretacion = interpretacion)
}

# Medidas de error del capítulo 10: MAPE, MAD, MSD (o MSE), RMSE y MPE, y
# cuántos periodos se evaluaron. El error es real menos pronóstico.
medidas_error <- function(real, e) {
  if (length(e) == 0) return(c(NA, NA, NA, NA, NA, 0))
  con_cero <- any(real == 0)
  c(if (con_cero) NA else mean(abs(e / real)) * 100, mean(abs(e)), mean(e^2), sqrt(mean(e^2)),
    if (con_cero) NA else mean(e / real) * 100, length(e))
}

# Error cuadrático medio en la ventana, para elegir las constantes.
msd_en <- function(y, ajustado, ventana) {
  ok <- ventana & !is.na(ajustado)
  mean((y[ok] - ajustado[ok])^2)
}

periodo <- function(op) {
  if (is.null(op$estacionalidad) || op$estacionalidad < 2) detener("contrato.falta_opcion", opcion = "estacionalidad")
  as.integer(op$estacionalidad)
}

pron_ingenuo <- function(y, h) {
  list(ajustado = c(NA, y[-length(y)]), futuro = rep(y[length(y)], h), parametros = data.frame(parametro = character(), valor = numeric()))
}

# Ingenuo estacional: el pronóstico es el valor del mismo periodo del ciclo anterior.
pron_ingenuo_estacional <- function(y, h, L) {
  n <- length(y)
  if (n <= L) detener("series.serie_corta", casos = n, minimo = L + 1)
  list(ajustado = c(rep(NA, L), y[seq_len(n - L)]), futuro = y[n - L + (seq_len(h) - 1) %% L + 1],
       parametros = data.frame(parametro = "periodos_por_ciclo", valor = L))
}

pron_promedio <- function(y, h) {
  n <- length(y)
  list(ajustado = c(NA, cumsum(y)[-n] / seq_len(n - 1)), futuro = rep(mean(y), h),
       parametros = data.frame(parametro = character(), valor = numeric()))
}

# El pronóstico del periodo t + 1 es el promedio de los k últimos (Hanke y
# Wichern; Minitab lo alinea igual con "pronóstico" activado).
pron_promedio_movil <- function(y, h, k) {
  n <- length(y)
  if (k < 1 || k >= n) detener("contrato.valor_invalido", opcion = "longitud", valor = k)
  pm <- as.numeric(stats::filter(y, rep(1 / k, k), sides = 1))
  list(ajustado = c(NA, pm[-n]), futuro = rep(pm[n], h), parametros = data.frame(parametro = "longitud", valor = k))
}

# Suavización exponencial simple. Valor inicial "minitab": promedio de las
# seis primeras observaciones (o de todas si hay menos), como Minitab con
# peso fijo. "primer_valor": el pronóstico del periodo 2 es el dato del
# periodo 1 (el libro y ewm(adjust = False) de pandas); el periodo 1 queda sin
# pronóstico. Si no se da alfa, se elige la que minimiza el MSD en la ventana.
# Elige las constantes (entre 0 y 1) que minimizan el MSD del ajuste en la
# ventana: primero una rejilla y luego L-BFGS-B, acotado a [0, 1], desde los
# mejores puntos de la rejilla, para no quedarse en un óptimo local. Devuelve
# las constantes y el MSD que se minimizó.
optimizar_constantes <- function(criterio, k) {
  paso <- if (k == 1) 0.02 else if (k == 2) 0.05 else 0.1
  rejilla <- as.matrix(expand.grid(rep(list(seq(0, 1, by = paso)), k)))
  valor <- apply(rejilla, 1, function(v) { r <- criterio(v); if (is.finite(r)) r else Inf })
  inicios <- rejilla[order(valor)[seq_len(min(3, nrow(rejilla)))], , drop = FALSE]
  mejor <- list(par = rejilla[which.min(valor), ], value = min(valor))
  for (i in seq_len(nrow(inicios))) {
    o <- tryCatch(stats::optim(inicios[i, ], function(v) { r <- criterio(v); if (is.finite(r)) r else 1e300 },
                               method = "L-BFGS-B", lower = rep(0, k), upper = rep(1, k)), error = function(e) NULL)
    if (!is.null(o) && o$value < mejor$value) mejor <- list(par = o$par, value = o$value)
  }
  list(par = unname(mejor$par), msd = mejor$value)
}

# Tabla de constantes; si el programa las eligió, también el MSD del ajuste
# que se minimizó (el criterio), para que se pueda comparar con otras.
parametros_con_criterio <- function(nombres, valores, criterio) {
  d <- data.frame(parametro = nombres, valor = valores)
  if (!is.null(criterio)) d <- rbind(d, data.frame(parametro = "msd_minimizado", valor = criterio))
  d
}

# Aviso cuando una constante elegida por el programa queda en el borde.
avisos_borde <- function(nombres, valores) {
  b <- nombres[valores <= 0.01 | valores >= 0.99]
  if (length(b) == 0) return(list())
  list(aviso("series.constante_borde", constantes = paste(paste0(b, " = ", round(valores[nombres %in% b], 3)), collapse = ", ")))
}

pron_ses <- function(y, h, alfa, inicio = "minitab", ventana = rep(TRUE, length(y))) {
  primero <- identical(inicio, "primer_valor")
  inicial <- if (primero) y[1] else mean(y[seq_len(min(6, length(y)))])
  correr <- function(a) {
    s <- numeric(length(y)); prev <- inicial
    for (t in seq_along(y)) {
      s[t] <- prev
      prev <- if (primero && t == 1) y[1] else a * y[t] + (1 - a) * prev
    }
    if (primero) s[1] <- NA
    list(ajustado = s, siguiente = prev)
  }
  avisos <- list(); criterio <- NULL
  if (is.null(alfa)) {
    o <- optimizar_constantes(function(v) msd_en(y, correr(v[1])$ajustado, ventana), 1)
    alfa <- o$par[1]; criterio <- o$msd
    avisos <- avisos_borde("alfa", alfa)
  }
  r <- correr(alfa)
  list(ajustado = r$ajustado, futuro = rep(r$siguiente, h), avisos = avisos,
       parametros = parametros_con_criterio(c("alfa"), c(alfa), criterio))
}

# Holt. Valores iniciales: constante y pendiente de la regresión lineal de
# la serie contra el tiempo, como Minitab con pesos fijos.
pron_holt <- function(y, h, alfa, gamma, inicio = "minitab", ventana = rep(TRUE, length(y))) {
  n <- length(y); tt <- seq_len(n)
  b <- stats::coef(stats::lm(y ~ tt))
  # "primer_valor": nivel = Y1 y tendencia = 0, el pronóstico empieza en el periodo 2 (el libro).
  primero <- identical(inicio, "primer_valor")
  correr <- function(a, g) {
    nivel <- if (primero) y[1] else b[[1]]; tend <- if (primero) 0 else b[[2]]; aj <- numeric(n)
    if (primero) aj[1] <- NA
    for (t in if (primero) tt[-1] else tt) {
      aj[t] <- nivel + tend
      nuevo <- a * y[t] + (1 - a) * (nivel + tend)
      tend <- g * (nuevo - nivel) + (1 - g) * tend
      nivel <- nuevo
    }
    list(ajustado = aj, nivel = nivel, tend = tend)
  }
  avisos <- list(); criterio <- NULL
  if (is.null(alfa) || is.null(gamma)) {
    dados <- c(alfa %||% NA, gamma %||% NA)
    libres <- is.na(dados)
    o <- optimizar_constantes(function(v) { w <- dados; w[libres] <- v; msd_en(y, correr(w[1], w[2])$ajustado, ventana) }, sum(libres))
    dados[libres] <- o$par; alfa <- dados[1]; gamma <- dados[2]; criterio <- o$msd
    avisos <- avisos_borde(c("alfa", "gamma")[libres], dados[libres])
  }
  r <- correr(alfa, gamma)
  list(ajustado = r$ajustado, futuro = r$nivel + r$tend * seq_len(h), avisos = avisos,
       parametros = parametros_con_criterio(c("alfa", "gamma"), c(alfa, gamma), criterio))
}

# Winters. Valores iniciales de la descomposición de los datos: nivel y
# tendencia de la recta y los índices estacionales.
pron_winters <- function(y, h, alfa, gamma, delta, L, tipo, inicio = "minitab", ventana = rep(TRUE, length(y))) {
  n <- length(y)
  if (n < 2 * L) detener("series.serie_corta", casos = n, minimo = 2 * L)
  mult <- tipo == "multiplicativo"
  # "primer_valor" (el libro): nivel = media del primer ciclo, tendencia 0 e
  # índices = dato / nivel en ese ciclo; el pronóstico empieza en el ciclo 2.
  primero <- identical(inicio, "primer_valor")
  dec <- if (primero) {
    nivel0 <- mean(y[seq_len(L)])
    list(constante = nivel0, pendiente = 0, indices = if (mult) y[seq_len(L)] / nivel0 else y[seq_len(L)] - nivel0)
  } else descomponer(y, L, tipo)
  correr <- function(a, g, dl) {
    nivel <- dec$constante; tend <- dec$pendiente; est <- dec$indices; aj <- numeric(n)
    if (primero) aj[seq_len(L)] <- NA
    for (t in if (primero) (L + 1):n else seq_len(n)) {
      j <- (t - 1) %% L + 1
      aj[t] <- if (mult) (nivel + tend) * est[j] else nivel + tend + est[j]
      nuevo <- if (mult) a * y[t] / est[j] + (1 - a) * (nivel + tend) else a * (y[t] - est[j]) + (1 - a) * (nivel + tend)
      tend <- g * (nuevo - nivel) + (1 - g) * tend
      est[j] <- if (mult) dl * y[t] / nuevo + (1 - dl) * est[j] else dl * (y[t] - nuevo) + (1 - dl) * est[j]
      nivel <- nuevo
    }
    list(ajustado = aj, nivel = nivel, tend = tend, est = est)
  }
  avisos <- list(); criterio <- NULL
  if (is.null(alfa) || is.null(gamma) || is.null(delta)) {
    dados <- c(alfa %||% NA, gamma %||% NA, delta %||% NA)
    libres <- is.na(dados)
    o <- optimizar_constantes(function(v) { w <- dados; w[libres] <- v; msd_en(y, correr(w[1], w[2], w[3])$ajustado, ventana) }, sum(libres))
    dados[libres] <- o$par; alfa <- dados[1]; gamma <- dados[2]; delta <- dados[3]; criterio <- o$msd
    avisos <- avisos_borde(c("alfa", "gamma", "delta")[libres], dados[libres])
  }
  r <- correr(alfa, gamma, delta)
  pasos <- seq_len(h); j <- (n + pasos - 1) %% L + 1
  futuro <- if (mult) (r$nivel + r$tend * pasos) * r$est[j] else r$nivel + r$tend * pasos + r$est[j]
  list(ajustado = r$ajustado, futuro = futuro, avisos = avisos,
       parametros = parametros_con_criterio(c("alfa", "gamma", "delta"), c(alfa, gamma, delta), criterio))
}

# Descomposición clásica (Minitab): recta de tendencia por mínimos
# cuadrados; la serie sin tendencia se suaviza con un promedio móvil
# centrado de longitud L; los índices son las medianas, por estación, de la
# razón (o la diferencia) entre los datos y ese promedio, normalizadas para
# sumar L (o 0).
descomponer <- function(y, L, tipo, excluir = integer(0)) {
  n <- length(y); tt <- seq_len(n)
  b <- stats::coef(stats::lm(y ~ tt))
  pesos <- if (L %% 2 == 0) c(0.5, rep(1, L - 1), 0.5) / L else rep(1 / L, L)
  pmc <- as.numeric(stats::filter(y, pesos, sides = 2))
  mult <- tipo == "multiplicativo"
  if (!tipo %in% c("multiplicativo", "aditivo")) detener("contrato.valor_invalido", opcion = "tipo_estacional", valor = tipo)
  razon <- if (mult) y / pmc else y - pmc
  # Periodos atípicos (un cierre, una huelga) fuera del cálculo de los índices.
  excluir <- excluir[excluir >= 1 & excluir <= n]
  razon[excluir] <- NA
  est <- vapply(seq_len(L), function(j) stats::median(razon[seq(j, n, by = L)], na.rm = TRUE), numeric(1))
  est <- if (mult) est * L / sum(est) else est - mean(est)
  list(constante = b[[1]], pendiente = b[[2]], tendencia = b[[1]] + b[[2]] * tt, indices = est)
}

pron_descomposicion <- function(y, h, L, tipo, excluir = integer(0)) {
  n <- length(y)
  if (n < 2 * L) detener("series.serie_corta", casos = n, minimo = 2 * L)
  d <- descomponer(y, L, tipo, excluir)
  mult <- tipo == "multiplicativo"
  j <- (seq_len(n + h) - 1) %% L + 1
  tend <- d$constante + d$pendiente * seq_len(n + h)
  todo <- if (mult) tend * d$indices[j] else tend + d$indices[j]
  list(ajustado = todo[seq_len(n)], futuro = todo[n + seq_len(h)],
       parametros = data.frame(parametro = c("constante", "pendiente"), valor = c(d$constante, d$pendiente)),
       extra = list(tabla("indices_estacionales", data.frame(estacion = seq_len(L), indice = d$indices))))
}

# Calendario de la regresión con tendencia: el mes de una fecha (ficticias
# mensuales en una serie semanal o diaria) y covariables de la base
# (promociones, quincenas). Los periodos por pronosticar toman la fecha
# siguiente (al paso más común de la serie) y covariables en 0, salvo que la
# base traiga esos periodos al final con la serie vacía.
calendario_regresion <- function(p, op, n) {
  usar_mes <- identical(op$estacion_por, "mes")
  covs <- unlist(op$covariables)
  if (!usar_mes && length(covs) == 0) return(NULL)
  base <- obtener_datos(p$datos)
  h <- max(as.integer(op$horizonte), 0L)
  total <- n + h
  x <- data.frame(row.names = seq_len(total))
  avisos <- list()
  extra <- nrow(base) - n
  if (usar_mes) {
    if (is.null(op$fecha) || !op$fecha %in% names(base)) detener("contrato.falta_opcion", opcion = "fecha")
    f <- leer_fecha(base[[op$fecha]])
    if (is.null(f) || anyNA(f[seq_len(n)])) detener("pasos.no_es_fecha")
    f <- f[seq_len(n)]
    paso <- as.numeric(stats::median(diff(f)))
    futuras <- f[n] + paso * seq_len(h)
    x$mes <- as.integer(format(c(f, futuras), "%m"))
  }
  for (v in covs) {
    if (!v %in% names(base)) detener("datos.variable_no_existe", variables = v)
    if (!is.numeric(base[[v]])) detener("datos.variable_no_numerica", variables = v)
    valores <- base[[v]][seq_len(min(nrow(base), total))]
    if (anyNA(valores[seq_len(n)])) detener("series.valores_ausentes", variable = v, ausentes = sum(is.na(valores[seq_len(n)])))
    if (length(valores) < total) valores <- c(valores, rep(NA, total - length(valores)))
    faltan <- is.na(valores[n + seq_len(h)])
    if (h > 0 && any(faltan)) {
      valores[n + which(faltan)] <- 0
      avisos <- c(avisos, list(aviso("series.covariable_futura_cero", variable = v)))
    }
    x[[v]] <- valores
  }
  list(x = x, avisos = avisos)
}

# Regresión con tendencia y, si se da la estacionalidad, variables ficticias
# de estación (la primera es la referencia). Incluye Durbin-Watson y
# Breusch-Godfrey para la autocorrelación de los residuos.
pron_regresion <- function(y, h, L, x = NULL) {
  n <- length(y); tt <- seq_len(n + h)
  d <- data.frame(t = tt)
  if (!is.null(x) && "mes" %in% names(x)) L <- NULL  # el mes sustituye a la estación por periodo
  if (!is.null(L) && L >= 2) d$estacion <- factor((tt - 1) %% L + 1)
  if (!is.null(x)) {
    if (nrow(x) < n + h) detener("series.covariables_cortas")
    d <- cbind(d, x[tt, , drop = FALSE])
    if ("mes" %in% names(d)) d$mes <- factor(d$mes, levels = sort(unique(d$mes[seq_len(n)])))
  }
  m <- stats::lm(y ~ ., data = cbind(y = c(y, rep(NA, h)), d)[seq_len(n), ])
  e <- stats::residuals(m)
  dw <- sum(diff(e)^2) / sum(e^2)
  bg <- breusch_godfrey(e, stats::model.matrix(m))
  ct <- summary(m)$coefficients
  # Términos con nombre propio, no el de R: constante, tendencia y estación:k.
  terminos <- rownames(ct)
  terminos[terminos == "(Intercept)"] <- "constante"
  terminos[terminos == "t"] <- "tendencia"
  terminos <- sub("^estacion(\\d+)$", "estacion:\\1", terminos)
  terminos <- sub("^mes(\\d+)$", "mes:\\1", terminos)
  terminos <- gsub("`", "", terminos)
  coef_tab <- data.frame(termino = terminos, b = ct[, 1], error_estandar = ct[, 2], t = ct[, 3], p = ct[, 4], row.names = NULL)
  avisos <- if (bg$p < 0.05) list(aviso("regresion.autocorrelacion", dw = round(dw, 2))) else list()
  list(ajustado = unname(stats::fitted(m)), futuro = unname(stats::predict(m, d[n + seq_len(h), , drop = FALSE])),
       parametros = data.frame(parametro = c("r2", "durbin_watson", "breusch_godfrey_p"),
                               valor = c(summary(m)$r.squared, dw, bg$p)),
       extra = list(tabla("coeficientes", coef_tab)), avisos = avisos)
}
