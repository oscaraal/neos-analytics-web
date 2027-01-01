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
  huecos <- huecos_por_filtro(p$datos, ultimo)
  avisos <- if (huecos > 0) list(aviso("series.filtro_con_huecos", variable = variables, periodos = huecos)) else list()
  list(y = y, nombre = variables, avisos = avisos,
       casos = list(total = length(y), usados = length(y), excluidos = 0L, tratamiento = "ninguno"))
}

# Cuántos periodos de en medio quitó el filtro. Quitar el principio o el final
# no rompe la serie. Tampoco la rompe separar una serie de una base que trae
# varias apiladas (una tienda de varias): si alguna variable (la semana, la
# fecha) recorre sin saltos sus valores, los periodos siguen seguidos.
huecos_por_filtro <- function(nombre, n) {
  filtro <- filtro_de(nombre)
  if (is.null(filtro)) return(0L)
  filas <- utils::head(which(filtro), n)
  if (length(filas) < 2) return(0L)
  huecos <- filas[length(filas)] - filas[1] + 1L - length(filas)
  if (huecos == 0) return(0L)
  df <- datos_completos(nombre)
  for (v in names(df)) {
    x <- df[[v]]
    if (anyNA(x[filas]) || anyDuplicated(x[filas])) next
    if (!is.numeric(x)) x <- leer_fecha(x)
    if (is.null(x)) next
    pos <- match(x[filas], sort(unique(x)))
    if (!anyNA(pos) && all(diff(pos) == 1)) return(0L)
  }
  as.integer(huecos)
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
       variables_nuevas = list(), avisos = s$avisos, interpretacion = interpretacion)
}

# Pronósticos --------------------------------------------------------------
#
# Métodos: ingenuo, promedio, promedio móvil, suavización exponencial simple,
# Holt (tendencia), Winters (tendencia y estacionalidad, multiplicativo o
# aditivo), descomposición clásica y regresión con tendencia y
# estacionalidad. Cada método da el ajuste dentro de la muestra, las medidas
# de error de Minitab (MAPE, MAD y MSD) y los pronósticos hacia adelante. La
# combinación ponderada de métodos se pide con metodo = "combinacion",
# combinar = lista de métodos y pesos. comparar = lista de métodos da una
# tabla con el error de cada uno en la misma ventana y la misma prueba, y
# origenes > 1 repite la prueba desde varios orígenes (torneo).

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
  combinados <- if (op$metodo == "combinacion") vapply(op$combinar, function(c) c$metodo, character(1)) else character(0)
  usa_regresion <- "regresion_tendencia" %in% c(op$metodo, combinados, unlist(op$comparar))
  usa_calendario <- identical(op$descomposicion, "calendario") && "descomposicion" %in% c(op$metodo, combinados, unlist(op$comparar))
  if (!op$descomposicion %in% c("clasica", "calendario")) detener("contrato.valor_invalido", opcion = "descomposicion", valor = op$descomposicion)
  conf <- configuracion_regresion(op, n)
  calendario <- if (usa_regresion || usa_calendario) calendario_regresion(p, op, n, if (usa_regresion) conf$grupos else list()) else NULL
  ajuste_metodo <- function(metodo, y, h, alfa = op$alfa, longitud = op$longitud) {
    v <- ventana_para(length(y))
    switch(metodo,
           ingenuo = pron_ingenuo(y, h),
           ingenuo_estacional = pron_ingenuo_estacional(y, h, periodo(op)),
           promedio = pron_promedio(y, h),
           promedio_movil = pron_promedio_movil(y, h, longitud),
           suavizacion_simple = pron_ses(y, h, alfa, op$inicio, v),
           holt = pron_holt(y, h, op$alfa, op$gamma, op$inicio, v),
           winters = pron_winters(y, h, op$alfa, op$gamma, op$delta, periodo(op), op$tipo_estacional, op$inicio, v),
           descomposicion = if (usa_calendario) pron_descomposicion_calendario(y, h, op, calendario$x) else pron_descomposicion(y, h, periodo(op), op$tipo_estacional, as.integer(unlist(op$excluir_periodos))),
           regresion_tendencia = pron_regresion(y, h, op$estacionalidad, calendario$x, conf),
           detener("contrato.valor_invalido", opcion = "metodo", valor = metodo))
  }
  ajustar <- function(y, h) {
    if (op$metodo != "combinacion") return(ajuste_metodo(op$metodo, y, h))
    if (length(op$combinar) < 2) detener("series.combinacion_incompleta")
    pesos <- vapply(op$combinar, function(c) as.numeric(c$peso), numeric(1))
    if (anyNA(pesos) || any(pesos < 0) || sum(pesos) <= 0) detener("series.pesos_invalidos")
    pesos <- pesos / sum(pesos)
    partes <- lapply(combinados, ajuste_metodo, y = y, h = h)
    ajustado <- Reduce(`+`, Map(function(a, w) a$ajustado * w, partes, pesos))
    futuro <- Reduce(`+`, Map(function(a, w) a$futuro * w, partes, pesos))
    de_partes <- do.call(rbind, Map(function(m, a) if (nrow(a$parametros) > 0) data.frame(metodo = m, a$parametros), combinados, partes))
    list(ajustado = ajustado, futuro = futuro, parametros = data.frame(parametro = combinados, valor = pesos),
         partes = partes, pesos = pesos, avisos = unlist(lapply(partes, `[[`, "avisos"), recursive = FALSE),
         extra = if (!is.null(de_partes)) list(tabla("parametros_combinacion", data.frame(de_partes, row.names = NULL))))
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
    if (isTRUE(op$intervalos)) {
      li <- limites_pronostico(rp, entrena, ventana_para(length(entrena)), prueba, op$confianza)
      prueba_tab$ip_inferior <- li$inferior
      prueba_tab$ip_superior <- li$superior
    }
    parametros_prueba <- rp$parametros
  }
  # Periodo a periodo, como la tabla de la actividad 3.1: error, error
  # absoluto, al cuadrado y en porcentaje del valor real.
  serie_tab <- data.frame(periodo = seq_len(n), observado = y, ajustado = r$ajustado, error = e,
                          error_absoluto = abs(e), error_cuadrado = e^2,
                          error_porcentual = ifelse(y == 0, NA_real_, e / y * 100), en_ventana = ventana_para(n))
  futuro <- data.frame(periodo = n + seq_len(op$horizonte), pronostico = r$futuro)
  total_tab <- NULL
  if (isTRUE(op$intervalos)) {
    li <- limites_pronostico(r, y, ventana_para(n), op$horizonte, op$confianza)
    futuro$ip_inferior <- li$inferior
    futuro$ip_superior <- li$superior
    total_tab <- data.frame(periodos = op$horizonte, total = sum(r$futuro), ip_inferior = li$total[1], ip_superior = li$total[2])
  }
  juicio <- ajuste_de_juicio(op$juicio, futuro$periodo)
  if (!is.null(juicio)) {
    futuro$ajuste_juicio <- juicio$porcentaje
    futuro$pronostico_ajustado <- futuro$pronostico * (1 + juicio$porcentaje)
    futuro$motivo <- juicio$motivo
  }
  tablas <- list(tabla("errores", errores), tabla("parametros", r$parametros), tabla("serie", serie_tab),
                 tabla("pronosticos", futuro))
  if (!is.null(total_tab)) tablas <- c(tablas, list(tabla("total_pronosticado", total_tab)))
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
      corte <- which(cumsum(w) >= 0.99)[1]
      if (is.na(corte)) corte <- 30L
      tablas <- c(tablas, list(tabla("pesos", data.frame(retraso = k[seq_len(corte)], peso = w[seq_len(corte)],
                                                         peso_acumulado = cumsum(w)[seq_len(corte)]))))
      # Los k últimos datos juntan 1 - (1 - alfa)^k del peso.
      memoria <- as.integer(ceiling(log(0.1) / log(1 - a) - 1e-9))
      interpretacion_pesos <- if (memoria > n) aviso("series.pesos_ses_larga", alfa = a, periodos = memoria, casos = n) else
        aviso("series.pesos_ses", alfa = a, periodos = memoria, edad = round((1 - a) / a, 2))
    }
  }
  comp <- comparar_metodos(op, y, prueba, ajuste_metodo, ajustar, ventana_para, combinados)
  tablas <- c(tablas, comp$tablas)
  esc <- escenarios_regresion(op, y, r, calendario$x, ventana_para(n), conf)
  tablas <- c(tablas, esc$tablas)
  avisos <- c(s$avisos, r$avisos, comp$avisos, esc$avisos)
  if (!is.null(calendario)) avisos <- c(avisos, calendario$avisos)
  if (any(y[ok] == 0)) avisos <- c(avisos, list(aviso("series.mape_con_ceros")))
  if (desde > 1 || hasta < n) avisos <- c(avisos, list(aviso("series.ventana", desde = desde, hasta = hasta)))
  if (cruza_prueba) avisos <- c(avisos, list(aviso("series.ventana_cruza_prueba", hasta = hasta, inicio = n - prueba + 1)))
  interpretacion <- list(aviso("series.error_pronostico", metodo = op$metodo, mape = errores$valor[1],
                               mad = errores$valor[2], horizonte = op$horizonte))
  if (!is.na(errores$valor[6])) interpretacion <- c(interpretacion, list(aviso(
    if (errores$valor[6] < 1) "series.mase_mejor" else "series.mase_peor", mase = errores$valor[6])))
  if (exists("interpretacion_pesos", inherits = FALSE)) interpretacion <- c(interpretacion, list(interpretacion_pesos))
  if (!is.null(prueba_tab) && isTRUE(op$intervalos)) {
    interpretacion <- c(interpretacion, list(aviso("series.cobertura", prueba = prueba, confianza = op$confianza,
      dentro = sum(prueba_tab$observado >= prueba_tab$ip_inferior & prueba_tab$observado <= prueba_tab$ip_superior))))
  }
  interpretacion <- c(interpretacion, r$interpretacion, comp$interpretacion)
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
  list(ajustado = c(NA, y[-length(y)]), futuro = rep(y[length(y)], h), parametros = data.frame(parametro = character(), valor = numeric()),
       trayectoria = function(e) y[length(y)] + cumsum(e))
}

# Ingenuo estacional: el pronóstico es el valor del mismo periodo del ciclo anterior.
pron_ingenuo_estacional <- function(y, h, L) {
  n <- length(y)
  if (n <= L) detener("series.serie_corta", casos = n, minimo = L + 1)
  list(ajustado = c(rep(NA, L), y[seq_len(n - L)]), futuro = y[n - L + (seq_len(h) - 1) %% L + 1],
       parametros = data.frame(parametro = "periodos_por_ciclo", valor = L),
       trayectoria = function(e) { z <- c(y, e); for (t in n + seq_along(e)) z[t] <- z[t - L] + z[t]; z[-seq_len(n)] })
}

pron_promedio <- function(y, h) {
  n <- length(y)
  list(ajustado = c(NA, cumsum(y)[-n] / seq_len(n - 1)), futuro = rep(mean(y), h),
       parametros = data.frame(parametro = character(), valor = numeric()),
       # El promedio también se estima: su varianza, 1/n, entra en cada periodo.
       covarianza = function(sigma, h) sigma^2 * (diag(h) + 1 / n))
}

# El pronóstico del periodo t + 1 es el promedio de los k últimos (Hanke y
# Wichern; Minitab lo alinea igual con "pronóstico" activado).
pron_promedio_movil <- function(y, h, k) {
  n <- length(y)
  if (k < 1 || k >= n) detener("contrato.valor_invalido", opcion = "longitud", valor = k)
  pm <- as.numeric(stats::filter(y, rep(1 / k, k), sides = 1))
  list(ajustado = c(NA, pm[-n]), futuro = rep(pm[n], h), parametros = data.frame(parametro = "longitud", valor = k),
       trayectoria = function(e) { z <- c(y, e); for (t in n + seq_along(e)) z[t] <- mean(z[t - seq_len(k)]) + z[t]; z[-seq_len(n)] })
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
       parametros = parametros_con_criterio(c("alfa"), c(alfa), criterio),
       trayectoria = function(e) { nivel <- r$siguiente; for (t in seq_along(e)) { a <- nivel + e[t]; nivel <- nivel + alfa * e[t]; e[t] <- a }; e })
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
       parametros = parametros_con_criterio(c("alfa", "gamma"), c(alfa, gamma), criterio),
       trayectoria = function(e) {
         nivel <- r$nivel; tend <- r$tend
         for (t in seq_along(e)) {
           previsto <- nivel + tend; dato <- previsto + e[t]
           nuevo <- alfa * dato + (1 - alfa) * previsto
           tend <- gamma * (nuevo - nivel) + (1 - gamma) * tend; nivel <- nuevo; e[t] <- dato
         }
         e
       })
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
       parametros = parametros_con_criterio(c("alfa", "gamma", "delta"), c(alfa, gamma, delta), criterio),
       trayectoria = function(e) {
         nivel <- r$nivel; tend <- r$tend; est <- r$est
         for (t in seq_along(e)) {
           j <- (n + t - 1) %% L + 1
           previsto <- nivel + tend
           dato <- (if (mult) previsto * est[j] else previsto + est[j]) + e[t]
           nuevo <- alfa * (if (mult) dato / est[j] else dato - est[j]) + (1 - alfa) * previsto
           tend <- gamma * (nuevo - nivel) + (1 - gamma) * tend
           est[j] <- delta * (if (mult) dato / nuevo else dato - nuevo) + (1 - delta) * est[j]
           nivel <- nuevo; e[t] <- dato
         }
         e
       })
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
       covarianza = function(sigma, h) sigma^2 * diag(h),
       extra = list(tabla("indices_estacionales", data.frame(estacion = seq_len(L), indice = d$indices))))
}

# Calendario de la regresión con tendencia: el mes de una fecha (ficticias
# mensuales en una serie semanal o diaria) y covariables de la base
# (promociones, quincenas). Los periodos por pronosticar toman la fecha
# siguiente (al paso más común de la serie) y covariables en 0, salvo que la
# base traiga esos periodos al final con la serie vacía.
calendario_regresion <- function(p, op, n, grupos = list()) {
  usar_mes <- identical(op$estacion_por, "mes")
  covs <- unique(c(unlist(op$covariables), unlist(grupos)))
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

# Descomposición con calendario (LMK4022, Tema 4): tendencia, estación (mes o
# periodo del ciclo) y un factor por evento 0/1 (quincena, promoción), que se
# estiman por turnos. El calendario se centra para que la tendencia quede en
# la escala de la serie, y la recta se ajusta a la serie sin estación ni
# calendario. Los periodos atípicos no entran en ningún cálculo.
pron_descomposicion_calendario <- function(y, h, op, x, vueltas = 10L) {
  n <- length(y); tt <- seq_len(n + h); dentro <- seq_len(n)
  tipo <- op$tipo_estacional
  if (!tipo %in% c("multiplicativo", "aditivo")) detener("contrato.valor_invalido", opcion = "tipo_estacional", valor = tipo)
  mult <- tipo == "multiplicativo"
  por_mes <- "mes" %in% names(x)
  estacion <- if (por_mes) x$mes[tt] else (tt - 1L) %% periodo(op) + 1L
  niveles <- sort(unique(estacion[dentro]))
  minimo <- 2L * if (por_mes) length(niveles) else periodo(op)
  if (n < minimo) detener("series.serie_corta", casos = n, minimo = minimo)
  eventos <- unlist(op$covariables)
  m <- lapply(stats::setNames(eventos, eventos), function(v) {
    if (!all(x[[v]][tt] %in% c(0, 1))) detener("series.calendario_binario", variable = v)
    x[[v]][tt] == 1
  })
  usar <- !dentro %in% as.integer(unlist(op$excluir_periodos))
  t1 <- dentro[usar]
  recta <- function(z) stats::lm.fit(cbind(1, t1), z[usar])$coefficients
  quitar <- function(z, k) if (mult) z / k else z - k
  juntar <- function(z, k) if (mult) z * k else z + k
  neutro <- if (mult) 1 else 0
  ab <- recta(y)
  factores <- stats::setNames(rep(neutro, length(m)), names(m))
  for (i in seq_len(vueltas)) {
    tend <- ab[[1]] + ab[[2]] * tt
    ind <- vapply(niveles, function(j) mean(quitar(y, tend[dentro])[usar & estacion[dentro] == j]), numeric(1))
    if (anyNA(ind)) detener("series.serie_corta", casos = n, minimo = minimo)
    ind <- quitar(ind, mean(ind))
    s <- ind[match(estacion, niveles)]
    s[is.na(s)] <- neutro
    limpia <- quitar(y, juntar(tend, s)[dentro])
    cal <- rep(neutro, n + h)
    for (v in names(m)) {
      si <- m[[v]][dentro] & usar; no <- !m[[v]][dentro] & usar
      factores[[v]] <- if (any(si) && any(no)) quitar(mean(limpia[si]), mean(limpia[no])) else neutro
      cal <- juntar(cal, ifelse(m[[v]], factores[[v]], neutro))
    }
    if (length(m) > 0) cal <- quitar(cal, mean(cal[dentro][usar]))
    ab <- recta(quitar(y, juntar(s, cal)[dentro]))
  }
  todo <- juntar(juntar(ab[[1]] + ab[[2]] * tt, s), cal)
  extra <- list(tabla("indices_estacionales", data.frame(estacion = niveles, indice = ind)))
  if (length(m) > 0) {
    fc <- data.frame(variable = names(m), periodos = vapply(m, function(v) sum(v[dentro] & usar), numeric(1)), factor = unname(factores), row.names = NULL)
    if (mult) fc$efecto_porcentual <- (fc$factor - 1) * 100
    extra <- c(extra, list(tabla("factores_calendario", fc)))
  }
  list(ajustado = todo[dentro], futuro = todo[n + seq_len(h)],
       parametros = data.frame(parametro = c("constante", "pendiente"), valor = c(ab[[1]], ab[[2]])),
       covarianza = function(sigma, h) sigma^2 * diag(h), extra = extra)
}

# Lo que la regresión agrega a la recta y a las covariables: logaritmo de la
# serie, errores AR(1), cambios de pendiente (tramos), periodos atípicos con
# su propia ficticia y grupos de publicidad con arrastre.
configuracion_regresion <- function(op, n) {
  if (!op$transformacion %in% c("ninguna", "log")) detener("contrato.valor_invalido", opcion = "transformacion", valor = op$transformacion)
  if (!op$errores_regresion %in% c("independientes", "autorregresivos")) {
    detener("contrato.valor_invalido", opcion = "errores_regresion", valor = op$errores_regresion)
  }
  tramos <- sort(unique(as.integer(unlist(op$tramos))))
  if (any(tramos < 2 | tramos > n - 2)) detener("series.tramos_invalidos", periodos = tramos[tramos < 2 | tramos > n - 2], casos = n)
  grupos <- if (isTRUE(op$arrastre)) Filter(length, lapply(list(op$arrastre_primero, op$arrastre_segundo, op$arrastre_tercero), unlist)) else list()
  repetidas <- unlist(grupos)[duplicated(unlist(grupos))]
  if (length(repetidas) > 0) detener("series.arrastre_repetida", variables = unique(repetidas))
  names(grupos) <- vapply(grupos, paste, character(1), collapse = " + ")
  saturacion <- op$arrastre_saturacion
  if (!is.null(saturacion) && !isTRUE(saturacion > 0)) detener("contrato.valor_invalido", opcion = "arrastre_saturacion", valor = saturacion)
  tasas <- as.numeric(unlist(op$arrastre_tasas))
  if (length(grupos) > 0 && length(tasas) > 0 && (length(tasas) != length(grupos) || any(tasas < 0 | tasas >= 1))) {
    detener("series.arrastre_tasas_invalidas", grupos = length(grupos))
  }
  list(log = op$transformacion == "log", ar = op$errores_regresion == "autorregresivos", tramos = tramos,
       atipicos = sort(unique(as.integer(unlist(op$excluir_periodos)))), grupos = grupos, saturacion = saturacion, tasas = tasas)
}

# Acervo de publicidad (adstock): A_t = x_t + tasa A_{t-1}. Con saturación, a
# la regresión entra log(1 + A / escala): cada peso de más rinde menos.
acervo <- function(x, tasa, saturacion) {
  a <- as.numeric(stats::filter(x, tasa, method = "recursive"))
  if (is.null(saturacion)) a else log1p(a / saturacion)
}

# Regresión con tendencia y, si se da la estacionalidad, variables ficticias
# de estación (la primera es la referencia). Incluye Durbin-Watson,
# Breusch-Godfrey y Ljung-Box para la autocorrelación de los residuos. En
# logaritmos, el pronóstico vuelve a unidades con la corrección de la media,
# exp(pronóstico + s² / 2), y los límites con exp(). La tasa de arrastre de
# cada grupo de publicidad es la de menor suma de residuos al cuadrado en la
# rejilla 0, .1, ..., .8.
pron_regresion <- function(y, h, L, x = NULL, conf = list()) {
  n <- length(y); tt <- seq_len(n + h); dentro <- seq_len(n)
  logs <- isTRUE(conf$log)
  if (logs && any(y <= 0)) detener("series.log_no_positivos", casos = sum(y <= 0))
  z <- if (logs) log(y) else y
  d <- data.frame(t = tt)
  for (k in conf$tramos[conf$tramos < n - 1]) d[[paste0("tramo:", k)]] <- pmax(tt - k, 0)
  if (!is.null(x) && "mes" %in% names(x)) L <- NULL  # el mes sustituye a la estación por periodo
  if (!is.null(L) && L >= 2) d$estacion <- factor((tt - 1) %% L + 1)
  if (!is.null(x)) {
    if (nrow(x) < n + h) detener("series.covariables_cortas")
    d <- cbind(d, x[tt, setdiff(names(x), unlist(conf$grupos)), drop = FALSE])
    if ("mes" %in% names(d)) d$mes <- factor(d$mes, levels = sort(unique(d$mes[dentro])))
  }
  for (k in conf$atipicos[conf$atipicos >= 1 & conf$atipicos <= n]) d[[paste0("atipico:", k)]] <- as.numeric(tt == k)
  arrastre <- NULL
  if (length(conf$grupos) > 0) {
    negativas <- Filter(function(v) any(x[[v]][tt] < 0), unlist(conf$grupos))
    if (length(negativas) > 0) detener("series.arrastre_negativa", variables = unname(negativas))
    gasto <- lapply(conf$grupos, function(v) rowSums(x[tt, v, drop = FALSE]))
    acervos <- function(tasas) vapply(seq_along(gasto), function(g) acervo(gasto[[g]], tasas[g], conf$saturacion), numeric(n + h))
    base <- stats::model.matrix(~ ., d[dentro, , drop = FALSE])
    sce <- function(tasas) sum(stats::lm.fit(cbind(base, acervos(tasas)[dentro, , drop = FALSE]), z)$residuals^2)
    tasas <- conf$tasas
    if (length(tasas) == 0) {
      rejilla <- as.matrix(expand.grid(rep(list(seq(0, 0.8, by = 0.1)), length(gasto))))
      errores <- apply(rejilla, 1, sce)
      tasas <- unname(rejilla[which.min(errores), ])
    }
    a <- acervos(tasas)
    for (g in seq_along(gasto)) d[[paste0("arrastre:", names(gasto)[g])]] <- a[, g]
    arrastre <- list(tasas = tasas, sce = sce(tasas), sin = sce(rep(0, length(gasto))))
  }
  m <- stats::lm(y ~ ., data = cbind(y = c(z, rep(NA, h)), d)[dentro, ])
  ct <- summary(m)$coefficients
  con <- !is.na(stats::coef(m))
  # La matriz de los periodos por pronosticar, con las mismas columnas.
  x1 <- stats::model.matrix(m)[, con, drop = FALSE]
  x0 <- stats::model.matrix(stats::delete.response(stats::terms(m)), d[n + seq_len(h), , drop = FALSE], xlev = m$xlevels)
  x0 <- x0[, names(stats::coef(m))[con], drop = FALSE]
  avisos <- list(); extra_ar <- list()
  if (isTRUE(conf$ar)) {
    ar <- errores_autorregresivos(z, x1, x0)
    ct <- ar$coeficientes; e <- ar$residuos; futuro <- ar$futuro; covarianza <- ar$covarianza
    s2 <- ar$sigma2; s2_futuro <- ar$varianza_futura
    gl <- Inf
    extra_ar <- list(tabla("errores_ar", ar$phi))
    parametros <- data.frame(parametro = c("error_residual", "log_verosimilitud"), valor = c(sqrt(s2), ar$log_verosimilitud))
  } else {
    e <- stats::residuals(m)
    futuro <- drop(x0 %*% stats::coef(m)[con])
    s2 <- summary(m)$sigma^2; s2_futuro <- rep(s2, h)
    gl <- m$df.residual
    # Covarianza de los errores de pronóstico: la del error de cada periodo más
    # la de los coeficientes estimados (los intervalos de predict()).
    vb <- stats::vcov(m)[con, con, drop = FALSE]
    covarianza <- function(sigma, h) x0 %*% vb %*% t(x0) + s2 * diag(h)
    dw <- sum(diff(e)^2) / sum(e^2)
    bg <- breusch_godfrey(e, stats::model.matrix(m))
    if (isTRUE(bg$p < 0.05)) avisos <- list(aviso("regresion.autocorrelacion", dw = dw))
    parametros <- data.frame(parametro = c("r2", "durbin_watson", "breusch_godfrey_p", "error_residual"),
                             valor = c(summary(m)$r.squared, dw, bg$p, sqrt(s2)))
  }
  if (n > 20) {
    lb <- stats::Box.test(e, lag = 10, type = "Ljung-Box")
    parametros <- rbind(parametros, data.frame(parametro = c("ljung_box", "ljung_box_p"), valor = c(lb$statistic[[1]], lb$p.value)))
  }
  if (!is.null(arrastre)) {
    parametros <- rbind(parametros, data.frame(parametro = c("sce", "sce_sin_arrastre"), valor = c(arrastre$sce, arrastre$sin)))
  }
  # Términos con nombre propio, no el de R: constante, tendencia y estación:k.
  terminos <- gsub("`", "", rownames(ct))
  terminos[terminos == "(Intercept)"] <- "constante"
  terminos[terminos == "t"] <- "tendencia"
  terminos <- sub("^estacion(\\d+)$", "estacion:\\1", terminos)
  terminos <- sub("^mes(\\d+)$", "mes:\\1", terminos)
  coef_tab <- data.frame(termino = terminos, b = ct[, 1], error_estandar = ct[, 2], t = ct[, 3], p = ct[, 4], row.names = NULL)
  # En logaritmos, cada unidad más cambia la serie (exp(b) - 1) * 100 %. No
  # se lee así en la constante ni en la publicidad con saturación.
  if (logs) coef_tab$efecto_porcentual <- ifelse(terminos == "constante" | (!is.null(conf$saturacion) & startsWith(terminos, "arrastre:")),
                                                 NA_real_, (exp(coef_tab$b) - 1) * 100)
  extra <- c(list(tabla("coeficientes", coef_tab)), extra_ar)
  if (!is.null(arrastre)) {
    extra <- c(extra, list(tabla("arrastre", data.frame(grupo = names(conf$grupos), tasa = arrastre$tasas,
      coeficiente = coef_tab$b[match(paste0("arrastre:", names(conf$grupos)), terminos)]))))
  }
  ajustado <- unname(z - e); futuro <- unname(futuro)
  if (logs) {
    centro <- futuro
    ajustado <- exp(ajustado + s2 / 2); futuro <- exp(futuro + s2_futuro / 2)
  }
  interpretacion <- list()
  if (!is.null(arrastre)) interpretacion <- unname(Map(function(g, tasa) {
    if (tasa > 0) aviso("series.arrastre_tasa", grupo = g, tasa = tasa) else aviso("series.arrastre_sin", grupo = g)
  }, names(conf$grupos), arrastre$tasas))
  if (isTRUE(conf$ar)) interpretacion <- c(interpretacion, list(aviso(
    if (ar$phi$p < 0.05) "series.ar_significativo" else "series.ar_no_significativo", phi = ar$phi$phi, p = ar$phi$p)))
  list(interpretacion = interpretacion, ajustado = ajustado, futuro = futuro, parametros = parametros, extra = extra, avisos = avisos, covarianza = covarianza, gl = gl,
       centro_log = if (logs) centro, coeficientes = stats::setNames(coef_tab$b, coef_tab$termino))
}

# Regresión con errores AR(1) por máxima verosimilitud: el error de un periodo
# arrastra phi veces el del anterior. Los residuos son los de un periodo
# adelante; el pronóstico descuenta lo que queda del último error.
errores_autorregresivos <- function(z, x1, x0) {
  n <- length(z); h <- nrow(x0)
  m <- tryCatch(suppressWarnings(stats::arima(z, order = c(1, 0, 0), xreg = x1, include.mean = FALSE, method = "ML",
                                              optim.control = list(maxit = 1000, reltol = 1e-12))), error = function(e) NULL)
  if (is.null(m) || m$code != 0 || any(diag(m$var.coef) <= 0)) detener("series.ar_no_converge")
  ee <- sqrt(diag(m$var.coef)); z_valor <- m$coef / ee
  tab <- cbind(m$coef, ee, z_valor, 2 * stats::pnorm(-abs(z_valor)))
  phi <- m$coef[[1]]; b <- m$coef[-1]; s2 <- m$sigma2
  rownames(tab) <- c("phi", colnames(x1))
  k <- seq_len(h)
  ultimo <- z[n] - sum(x1[n, ] * b)
  cov_ar <- outer(k, k, function(i, j) s2 * phi^abs(i - j) * (1 - phi^(2 * pmin(i, j))) / (1 - phi^2))
  xd <- x0 - outer(phi^k, x1[n, ])
  vb <- m$var.coef[-1, -1, drop = FALSE]
  list(coeficientes = tab[-1, , drop = FALSE],
       phi = data.frame(phi = phi, error_estandar = ee[[1]], z = z_valor[[1]], p = tab[1, 4], row.names = NULL),
       residuos = as.numeric(stats::residuals(m)), futuro = drop(x0 %*% b) + phi^k * ultimo,
       covarianza = function(sigma, h) cov_ar + xd %*% vb %*% t(xd),
       sigma2 = s2, varianza_futura = diag(cov_ar), log_verosimilitud = m$loglik)
}

# Intervalos de predicción -------------------------------------------------
#
# El error de un pronóstico a h periodos junta los errores de los periodos
# intermedios. En los métodos recursivos (ingenuos, promedio móvil,
# suavización, Holt y Winters) su covarianza es sigma² C C', donde C[h, i] es
# cuánto mueve al periodo h un error de tamaño 1 en el periodo i; se obtiene
# corriendo el método hacia adelante con ese error. En los aditivos da las
# fórmulas de Hyndman y Athanasopoulos (2021): sigma² h en el ingenuo,
# sigma² [1 + (h - 1) alfa²] en la suavización simple. En Winters
# multiplicativo es la aproximación lineal. sigma es el RMSE del ajuste.
# En una combinación, el semiancho es el promedio ponderado de los de sus
# métodos: el exacto si sus errores se mueven juntos y, si no, uno mayor.
# En la regresión en logaritmos los límites son los del logaritmo llevados a
# unidades (no quedan a la misma distancia del pronóstico), y el total se
# trata como una lognormal con la media y la varianza de la suma.
# Devuelve los límites de cada periodo y los del total de los h periodos.
limites_pronostico <- function(r, y, ventana, h, confianza) {
  if (!is.null(r$partes)) {
    s <- lapply(r$partes, limites_pronostico, y = y, ventana = ventana, h = h, confianza = confianza)
    pesar <- function(cual) Reduce(`+`, Map(function(a, w) a[[cual]] * w, s, r$pesos))
    return(list(inferior = pesar("inferior"), superior = pesar("superior"), total = pesar("total")))
  }
  e <- (y - r$ajustado)[ventana & !is.na(r$ajustado)]
  sigma <- sqrt(mean(e^2))
  v <- if (!is.null(r$covarianza)) r$covarianza(sigma, h) else {
    paso <- 1e-4 * max(mean(abs(y)), 1e-8)
    cmat <- vapply(seq_len(h), function(i) {
      d <- replace(numeric(h), i, paso)
      (r$trayectoria(d) - r$trayectoria(-d)) / (2 * paso)
    }, numeric(h))
    sigma^2 * tcrossprod(matrix(cmat, h))
  }
  q <- stats::qt(1 - (1 - confianza) / 2, r$gl %||% Inf)
  total <- sum(r$futuro)
  if (!is.null(r$centro_log)) {
    s <- sqrt(log1p(sum(outer(r$futuro, r$futuro) * expm1(v)) / total^2))
    return(list(inferior = exp(r$centro_log - q * sqrt(diag(v))), superior = exp(r$centro_log + q * sqrt(diag(v))),
                total = total * exp(-s^2 / 2 + c(-1, 1) * q * s)))
  }
  ancho <- q * sqrt(diag(v))
  list(inferior = r$futuro - ancho, superior = r$futuro + ancho, total = total + c(-1, 1) * q * sqrt(sum(v)))
}

# Ajuste de juicio: un porcentaje por periodo, con su motivo. Dos ajustes al
# mismo periodo se suman.
ajuste_de_juicio <- function(juicio, periodos) {
  if (length(juicio) == 0) return(NULL)
  cual <- vapply(juicio, function(j) as.numeric(j$periodo), numeric(1))
  fuera <- cual[!cual %in% periodos]
  if (length(fuera) > 0) detener("series.juicio_fuera", periodos = fuera, desde = min(periodos), hasta = max(periodos))
  porcentaje <- vapply(juicio, function(j) as.numeric(j$porcentaje) / 100, numeric(1))
  motivo <- vapply(juicio, function(j) as.character(j$motivo %||% ""), character(1))
  list(porcentaje = vapply(periodos, function(k) sum(porcentaje[cual == k]), numeric(1)),
       motivo = vapply(periodos, function(k) { m <- motivo[cual == k]; paste(m[nzchar(m)], collapse = "; ") }, character(1)))
}

# Comparación de métodos ---------------------------------------------------
#
# Un renglón por método con sus errores en la misma ventana de ajuste y en la
# misma prueba. El torneo repite la prueba, del mismo largo, retrocediendo un
# periodo cada vez, y da el promedio de las medidas. En una combinación se
# comparan también los métodos que la forman.
comparar_metodos <- function(op, y, prueba, ajuste_metodo, ajustar, ventana_para, combinados) {
  combina <- op$metodo == "combinacion"
  if (length(unlist(op$comparar)) == 0 && !combina) return(list())
  n <- length(y)
  pedidos <- unique(c(if (combina) combinados else op$metodo, unlist(op$comparar)))
  entradas <- list()
  poner <- function(nombre, f) entradas[[nombre]] <<- f
  for (m in pedidos) {
    local({
      m <- m
      poner(m, function(y, h) ajuste_metodo(m, y, h))
      if (m == "promedio_movil") for (k in setdiff(unlist(op$comparar_longitudes), op$longitud)) local({
        k <- k; poner(paste0(m, ":", k), function(y, h) ajuste_metodo(m, y, h, longitud = k)) })
      if (m == "suavizacion_simple") for (a in setdiff(unlist(op$comparar_alfas), op$alfa)) local({
        a <- a; poner(paste0(m, ":", a), function(y, h) ajuste_metodo(m, y, h, alfa = a)) })
    })
  }
  if (combina) poner("combinacion", ajustar)
  fuera <- character(0)
  medir <- function(real, e, metodo) {
    x <- medidas_error(real, e)
    data.frame(metodo = metodo, mape = x[1], mad = x[2], rmse = x[4], mpe = x[5], casos_evaluados = x[6])
  }
  # Un método que no se puede ajustar (serie corta, sin periodos por ciclo) no
  # detiene a los demás: sale de la tabla con un aviso.
  intentar <- function(nombre, f) tryCatch(f, neos_error = function(e) { fuera <<- unique(c(fuera, nombre)); NULL })
  juntar <- function(l) { l <- Filter(Negate(is.null), l); if (length(l)) do.call(rbind, l) else NULL }
  mejor <- function(t) { v <- if (anyNA(t$mape)) t$mad else t$mape; v == min(v) }
  tablas <- list(); interpretacion <- list()
  ajuste <- juntar(lapply(names(entradas), function(m) intentar(m, {
    a <- entradas[[m]](y, 1L)$ajustado
    ok <- ventana_para(n) & !is.na(a)
    medir(y[ok], y[ok] - a[ok], m)
  })))
  if (!is.null(ajuste)) tablas <- c(tablas, list(tabla("comparacion_ajuste", data.frame(ajuste, mejor = mejor(ajuste)))))
  if (prueba > 0) {
    en_origen <- function(corte) juntar(lapply(names(entradas), function(m) intentar(m, {
      real <- y[corte + seq_len(prueba)]
      medir(real, real - entradas[[m]](y[seq_len(corte)], prueba)$futuro, m)
    })))
    t1 <- en_origen(n - prueba)
    if (!is.null(t1)) {
      t1$mejor <- mejor(t1)
      tablas <- c(tablas, list(tabla("comparacion_prueba", t1)))
      if (nrow(t1) > 1) interpretacion <- list(aviso("series.mejor_en_prueba", metodo = t1$metodo[t1$mejor][1],
        medida = if (anyNA(t1$mape)) "MAD" else "MAPE", error = if (anyNA(t1$mape)) t1$mad[t1$mejor][1] else t1$mape[t1$mejor][1]))
    }
    origenes <- as.integer(op$origenes %||% 1L)
    if (origenes > 1 && !is.null(t1)) {
      # Cada origen retrocede origenes_paso periodos; con tantos como los de
      # prueba, las ventanas no se enciman.
      paso <- as.integer(op$origenes_paso %||% 1L)
      if (is.na(paso) || paso < 1) detener("contrato.valor_invalido", opcion = "origenes_paso", valor = op$origenes_paso)
      if (n - prueba - paso * (origenes - 1) < 3) detener("series.origenes_invalidos", origenes = origenes, prueba = prueba, casos = n)
      cortes <- n - prueba - paso * (seq_len(origenes) - 1L)
      todos <- lapply(cortes, function(k) { t <- en_origen(k); if (is.null(t)) NULL else data.frame(origen = k, t, mejor = mejor(t)) })
      todos <- juntar(todos)
      # Solo compiten los métodos que se pudieron ajustar desde todos los orígenes.
      cuantos <- table(todos$metodo)
      completos <- intersect(names(entradas), names(cuantos)[cuantos == origenes])
      fuera <- unique(c(fuera, setdiff(names(entradas), completos)))
      todos <- todos[todos$metodo %in% completos, ]
      if (nrow(todos) > 0) {
        todos$mejor <- unlist(lapply(split(todos, factor(todos$origen, levels = cortes)), mejor))
        torneo <- do.call(rbind, lapply(completos, function(m) {
          x <- todos[todos$metodo == m, ]
          data.frame(metodo = m, mape = mean(x$mape), mad = mean(x$mad), rmse = mean(x$rmse), mpe = mean(x$mpe),
                     veces_mejor = sum(x$mejor))
        }))
        torneo$mejor <- mejor(torneo)
        tablas <- c(tablas, list(tabla("torneo", torneo), tabla("torneo_origenes", todos[setdiff(names(todos), "casos_evaluados")])))
        if (nrow(torneo) > 1) interpretacion <- c(interpretacion, list(aviso("series.mejor_torneo", metodo = torneo$metodo[torneo$mejor][1],
          origenes = origenes, veces = torneo$veces_mejor[torneo$mejor][1])))
      }
    }
  }
  avisos <- if (length(fuera) > 0) list(aviso("series.comparacion_fuera", metodos = fuera)) else list()
  list(tablas = tablas, avisos = avisos, interpretacion = interpretacion)
}

# Escenarios de la regresión con covariables: pesimista, base y optimista, con
# cada covariable que no es 0/1 movida k desviaciones estándar de su historia
# hacia donde baja o sube la serie (según el signo de su coeficiente).
# escenario_variables deja mover solo algunas, con las demás como en el base.
escenarios_regresion <- function(op, y, r, x, ventana, conf) {
  if (!isTRUE(op$escenarios) || op$metodo != "regresion_tendencia") return(list())
  n <- length(y); h <- op$horizonte
  mover <- setdiff(names(x), "mes")
  mover <- mover[vapply(mover, function(v) length(unique(x[[v]][seq_len(n)])) > 2, logical(1))]
  elegidas <- unlist(op$escenario_variables)
  if (length(elegidas) > 0) mover <- intersect(mover, elegidas)
  if (length(mover) == 0) return(list(avisos = list(aviso("series.escenarios_sin_covariables"))))
  # La publicidad con arrastre se mueve según el coeficiente de su grupo.
  signo <- function(v) {
    g <- names(conf$grupos)[vapply(conf$grupos, function(k) v %in% k, logical(1))]
    b <- r$coeficientes[if (length(g) > 0) paste0("arrastre:", g[1]) else v]
    if (is.na(b)) 0 else sign(b)
  }
  por <- list(); totales <- list()
  for (esc in c("pesimista", "base", "optimista")) {
    k <- switch(esc, pesimista = -1, base = 0, optimista = 1) * op$escenario_desviaciones
    xe <- x
    for (v in mover) {
      futuras <- n + seq_len(h)
      xe[[v]][futuras] <- x[[v]][futuras] + k * signo(v) * stats::sd(x[[v]][seq_len(n)])
      if (v %in% unlist(conf$grupos)) xe[[v]][futuras] <- pmax(xe[[v]][futuras], 0)  # no hay gasto negativo
    }
    re <- pron_regresion(y, h, op$estacionalidad, xe, conf)
    li <- limites_pronostico(re, y, ventana, h, op$confianza)
    por[[esc]] <- data.frame(escenario = esc, periodo = n + seq_len(h), pronostico = re$futuro,
                             ip_inferior = li$inferior, ip_superior = li$superior)
    totales[[esc]] <- data.frame(escenario = esc, total = sum(re$futuro), ip_inferior = li$total[1], ip_superior = li$total[2])
  }
  list(tablas = list(tabla("escenarios_total", do.call(rbind, totales)), tabla("escenarios", do.call(rbind, por))),
       avisos = list(aviso("series.escenarios", variables = mover, desviaciones = op$escenario_desviaciones)))
}
