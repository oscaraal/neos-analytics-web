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
  ajuste_metodo <- function(metodo) {
    switch(metodo,
           ingenuo = pron_ingenuo(y, op$horizonte),
           promedio = pron_promedio(y, op$horizonte),
           promedio_movil = pron_promedio_movil(y, op$horizonte, op$longitud),
           suavizacion_simple = pron_ses(y, op$horizonte, op$alfa),
           holt = pron_holt(y, op$horizonte, op$alfa, op$gamma),
           winters = pron_winters(y, op$horizonte, op$alfa, op$gamma, op$delta, periodo(op), op$tipo_estacional),
           descomposicion = pron_descomposicion(y, op$horizonte, periodo(op), op$tipo_estacional),
           regresion_tendencia = pron_regresion(y, op$horizonte, op$estacionalidad),
           detener("contrato.valor_invalido", opcion = "metodo", valor = metodo))
  }
  extra <- list()
  if (op$metodo == "combinacion") {
    if (length(op$combinar) < 2) detener("series.combinacion_incompleta")
    metodos <- vapply(op$combinar, function(c) c$metodo, character(1))
    pesos <- vapply(op$combinar, function(c) as.numeric(c$peso), numeric(1))
    pesos <- pesos / sum(pesos)
    partes <- lapply(metodos, ajuste_metodo)
    ajustado <- Reduce(`+`, Map(function(a, w) a$ajustado * w, partes, pesos))
    futuro <- Reduce(`+`, Map(function(a, w) a$futuro * w, partes, pesos))
    r <- list(ajustado = ajustado, futuro = futuro, parametros = data.frame(parametro = metodos, valor = pesos))
  } else {
    r <- ajuste_metodo(op$metodo)
  }
  e <- y - r$ajustado
  ok <- !is.na(e)
  errores <- data.frame(medida = c("mape", "mad", "msd", "casos_evaluados"),
                        valor = c(mean(abs(e[ok] / y[ok])) * 100, mean(abs(e[ok])), mean(e[ok]^2), sum(ok)))
  if (any(y[ok] == 0)) errores$valor[1] <- NA
  serie_tab <- data.frame(periodo = seq_len(n), observado = y, ajustado = r$ajustado, error = e)
  futuro <- data.frame(periodo = n + seq_len(op$horizonte), pronostico = r$futuro)
  tablas <- list(tabla("errores", errores), tabla("parametros", r$parametros), tabla("serie", serie_tab),
                 tabla("pronosticos", futuro))
  if (!is.null(r$extra)) tablas <- c(tablas, r$extra)
  avisos <- list()
  if (!is.null(r$avisos)) avisos <- c(avisos, r$avisos)
  if (any(y[ok] == 0)) avisos <- c(avisos, list(aviso("series.mape_con_ceros")))
  interpretacion <- list(aviso("series.error_pronostico", metodo = op$metodo, mape = round(errores$valor[1], 2),
                               mad = signif(errores$valor[2], 4), horizonte = op$horizonte))
  list(casos = s$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("serie", "lineas", "serie", x = "periodo", y = c("observado", "ajustado"))),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

periodo <- function(op) {
  if (is.null(op$estacionalidad) || op$estacionalidad < 2) detener("contrato.falta_opcion", opcion = "estacionalidad")
  as.integer(op$estacionalidad)
}

pron_ingenuo <- function(y, h) {
  list(ajustado = c(NA, y[-length(y)]), futuro = rep(y[length(y)], h), parametros = data.frame(parametro = character(), valor = numeric()))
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

# Suavización exponencial simple. Valor inicial: promedio de las seis
# primeras observaciones (o de todas si hay menos), como Minitab con peso
# fijo. Si no se da alfa, se elige la que minimiza el MSD.
pron_ses <- function(y, h, alfa) {
  inicial <- mean(y[seq_len(min(6, length(y)))])
  correr <- function(a) {
    s <- numeric(length(y)); prev <- inicial
    for (t in seq_along(y)) { s[t] <- prev; prev <- a * y[t] + (1 - a) * prev }
    list(ajustado = s, siguiente = prev)
  }
  if (is.null(alfa)) alfa <- stats::optimize(function(a) mean((y - correr(a)$ajustado)^2), c(0.001, 0.999))$minimum
  r <- correr(alfa)
  list(ajustado = r$ajustado, futuro = rep(r$siguiente, h), parametros = data.frame(parametro = "alfa", valor = alfa))
}

# Holt. Valores iniciales: constante y pendiente de la regresión lineal de
# la serie contra el tiempo, como Minitab con pesos fijos.
pron_holt <- function(y, h, alfa, gamma) {
  n <- length(y); tt <- seq_len(n)
  b <- stats::coef(stats::lm(y ~ tt))
  correr <- function(a, g) {
    nivel <- b[[1]]; tend <- b[[2]]; aj <- numeric(n)
    for (t in tt) {
      aj[t] <- nivel + tend
      nuevo <- a * y[t] + (1 - a) * (nivel + tend)
      tend <- g * (nuevo - nivel) + (1 - g) * tend
      nivel <- nuevo
    }
    list(ajustado = aj, nivel = nivel, tend = tend)
  }
  if (is.null(alfa) || is.null(gamma)) {
    o <- stats::optim(c(0.3, 0.1), function(v) {
      if (any(v <= 0 | v >= 1)) return(1e300)
      mean((y - correr(v[1], v[2])$ajustado)^2)
    })
    alfa <- alfa %||% o$par[1]; gamma <- gamma %||% o$par[2]
  }
  r <- correr(alfa, gamma)
  list(ajustado = r$ajustado, futuro = r$nivel + r$tend * seq_len(h),
       parametros = data.frame(parametro = c("alfa", "gamma"), valor = c(alfa, gamma)))
}

# Winters. Valores iniciales de la descomposición de los datos: nivel y
# tendencia de la recta y los índices estacionales.
pron_winters <- function(y, h, alfa, gamma, delta, L, tipo) {
  n <- length(y)
  if (n < 2 * L) detener("series.serie_corta", casos = n, minimo = 2 * L)
  dec <- descomponer(y, L, tipo)
  mult <- tipo == "multiplicativo"
  correr <- function(a, g, dl) {
    nivel <- dec$constante; tend <- dec$pendiente; est <- dec$indices; aj <- numeric(n)
    for (t in seq_len(n)) {
      j <- (t - 1) %% L + 1
      aj[t] <- if (mult) (nivel + tend) * est[j] else nivel + tend + est[j]
      nuevo <- if (mult) a * y[t] / est[j] + (1 - a) * (nivel + tend) else a * (y[t] - est[j]) + (1 - a) * (nivel + tend)
      tend <- g * (nuevo - nivel) + (1 - g) * tend
      est[j] <- if (mult) dl * y[t] / nuevo + (1 - dl) * est[j] else dl * (y[t] - nuevo) + (1 - dl) * est[j]
      nivel <- nuevo
    }
    list(ajustado = aj, nivel = nivel, tend = tend, est = est)
  }
  if (is.null(alfa) || is.null(gamma) || is.null(delta)) {
    o <- stats::optim(c(0.2, 0.2, 0.2), function(v) {
      if (any(v <= 0 | v >= 1)) return(1e300)
      mean((y - correr(v[1], v[2], v[3])$ajustado)^2)
    })
    alfa <- alfa %||% o$par[1]; gamma <- gamma %||% o$par[2]; delta <- delta %||% o$par[3]
  }
  r <- correr(alfa, gamma, delta)
  pasos <- seq_len(h); j <- (n + pasos - 1) %% L + 1
  futuro <- if (mult) (r$nivel + r$tend * pasos) * r$est[j] else r$nivel + r$tend * pasos + r$est[j]
  list(ajustado = r$ajustado, futuro = futuro,
       parametros = data.frame(parametro = c("alfa", "gamma", "delta"), valor = c(alfa, gamma, delta)))
}

# Descomposición clásica (Minitab): recta de tendencia por mínimos
# cuadrados; la serie sin tendencia se suaviza con un promedio móvil
# centrado de longitud L; los índices son las medianas, por estación, de la
# razón (o la diferencia) entre los datos y ese promedio, normalizadas para
# sumar L (o 0).
descomponer <- function(y, L, tipo) {
  n <- length(y); tt <- seq_len(n)
  b <- stats::coef(stats::lm(y ~ tt))
  pesos <- if (L %% 2 == 0) c(0.5, rep(1, L - 1), 0.5) / L else rep(1 / L, L)
  pmc <- as.numeric(stats::filter(y, pesos, sides = 2))
  mult <- tipo == "multiplicativo"
  if (!tipo %in% c("multiplicativo", "aditivo")) detener("contrato.valor_invalido", opcion = "tipo_estacional", valor = tipo)
  razon <- if (mult) y / pmc else y - pmc
  est <- vapply(seq_len(L), function(j) stats::median(razon[seq(j, n, by = L)], na.rm = TRUE), numeric(1))
  est <- if (mult) est * L / sum(est) else est - mean(est)
  list(constante = b[[1]], pendiente = b[[2]], tendencia = b[[1]] + b[[2]] * tt, indices = est)
}

pron_descomposicion <- function(y, h, L, tipo) {
  n <- length(y)
  if (n < 2 * L) detener("series.serie_corta", casos = n, minimo = 2 * L)
  d <- descomponer(y, L, tipo)
  mult <- tipo == "multiplicativo"
  j <- (seq_len(n + h) - 1) %% L + 1
  tend <- d$constante + d$pendiente * seq_len(n + h)
  todo <- if (mult) tend * d$indices[j] else tend + d$indices[j]
  list(ajustado = todo[seq_len(n)], futuro = todo[n + seq_len(h)],
       parametros = data.frame(parametro = c("constante", "pendiente"), valor = c(d$constante, d$pendiente)),
       extra = list(tabla("indices_estacionales", data.frame(estacion = seq_len(L), indice = d$indices))))
}

# Regresión con tendencia y, si se da la estacionalidad, variables ficticias
# de estación (la primera es la referencia). Incluye Durbin-Watson y
# Breusch-Godfrey para la autocorrelación de los residuos.
pron_regresion <- function(y, h, L) {
  n <- length(y); tt <- seq_len(n + h)
  d <- data.frame(t = tt)
  if (!is.null(L) && L >= 2) d$estacion <- factor((tt - 1) %% L + 1)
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
  coef_tab <- data.frame(termino = terminos, b = ct[, 1], error_estandar = ct[, 2], t = ct[, 3], p = ct[, 4], row.names = NULL)
  avisos <- if (bg$p < 0.05) list(aviso("regresion.autocorrelacion", dw = round(dw, 2))) else list()
  list(ajustado = unname(stats::fitted(m)), futuro = unname(stats::predict(m, d[n + seq_len(h), , drop = FALSE])),
       parametros = data.frame(parametro = c("r2", "durbin_watson", "breusch_godfrey_p"),
                               valor = c(summary(m)$r.squared, dw, bg$p)),
       extra = list(tabla("coeficientes", coef_tab)), avisos = avisos)
}
