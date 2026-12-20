# Frecuencias y descriptivos.
#
# Miran una variable a la vez, así que cada variable usa todos sus casos
# válidos (como Frecuencias y Descriptivos de SPSS) y la tabla dice cuántos
# fueron. Asimetría y curtosis con las fórmulas de SPSS (G1 y G2, con sus
# errores estándar); percentiles con la definición de SPSS (promedio
# ponderado en x(n+1)p, tipo 6 de R).

tecnica_frecuencias <- function(p) {
  op <- combinar_opciones("frecuencias", p$opciones)
  prep <- preparar_por_variable(p$datos, p$variables, numericas = FALSE)
  filas <- list()
  avisos <- list()
  for (v in names(prep$datos)) {
    x <- prep$datos[[v]]
    n <- length(x)
    validos <- x[!is.na(x)]
    if (length(validos) == 0) {
      avisos <- c(avisos, list(aviso("datos.variable_vacia", variables = v)))
      next
    }
    niveles <- niveles_variable(validos, v, p$datos)
    if (length(niveles) > op$maximo_categorias) {
      avisos <- c(avisos, list(aviso("frecuencias.demasiadas_categorias", variable = v,
                                     categorias = length(niveles), maximo = op$maximo_categorias)))
      next
    }
    f <- as.vector(table(factor(validos, levels = niveles)))
    filas[[length(filas) + 1]] <- data.frame(
      variable = v, valor = etiquetas_valores(niveles, v, p$datos), frecuencia = f,
      porcentaje = f / n, porcentaje_valido = f / length(validos),
      porcentaje_acumulado = cumsum(f) / length(validos), stringsAsFactors = FALSE
    )
    perdidos <- n - length(validos)
    if (perdidos > 0) {
      filas[[length(filas) + 1]] <- data.frame(
        variable = v, valor = NA_character_, frecuencia = perdidos, porcentaje = perdidos / n,
        porcentaje_valido = NA_real_, porcentaje_acumulado = NA_real_, stringsAsFactors = FALSE
      )
    }
  }
  frecuencias <- if (length(filas) > 0) do.call(rbind, filas) else
    data.frame(variable = character(), valor = character(), frecuencia = integer(),
               porcentaje = numeric(), porcentaje_valido = numeric(), porcentaje_acumulado = numeric())
  list(
    casos = prep$casos,
    opciones = op,
    tablas = list(tabla("frecuencias", frecuencias)),
    graficos = list(grafico("barras", "barras", "frecuencias", x = "valor", y = "frecuencia",
                            panel = "variable")),
    variables_nuevas = list(),
    avisos = avisos,
    interpretacion = list()
  )
}

tecnica_descriptivos <- function(p) {
  op <- combinar_opciones("descriptivos", p$opciones)
  prep <- preparar_por_variable(p$datos, p$variables, numericas = TRUE)
  grupos <- list(todos = rep(TRUE, prep$casos$total))
  if (!is.null(op$grupo)) {
    g <- obtener_datos(p$datos)[[op$grupo]] %||%
      detener("datos.variable_no_existe", variables = op$grupo)
    niveles <- niveles_variable(g, op$grupo, p$datos)
    grupos <- stats::setNames(lapply(niveles, function(l) !is.na(g) & g == l), etiquetas_valores(niveles, op$grupo, p$datos))
  }
  filas <- list()
  for (v in names(prep$datos)) {
    for (gn in names(grupos)) {
      x <- prep$datos[[v]][grupos[[gn]]]
      d <- describir(x, op$percentiles)
      filas[[length(filas) + 1]] <- data.frame(variable = v, grupo = if (is.null(op$grupo)) NA else gn,
                                               d, check.names = FALSE, stringsAsFactors = FALSE)
    }
  }
  tab <- do.call(rbind, filas)
  if (is.null(op$grupo)) tab$grupo <- NULL
  avisos <- list()
  if (!is.null(op$grupo) && sum(is.na(g)) > 0) avisos <- c(avisos, list(aviso("datos.sin_grupo", casos = sum(is.na(g)), grupo = op$grupo)))
  vacias <- unique(tab$variable[tab$validos == 0])
  if (length(vacias) > 0) avisos <- c(avisos, list(aviso("datos.variable_vacia", variables = vacias)))
  list(
    casos = prep$casos,
    opciones = op,
    tablas = list(tabla("descriptivos", tab)),
    graficos = list(grafico("cajas", "cajas", "descriptivos", x = "variable",
                            y = c("minimo", "p25", "mediana", "p75", "maximo"))),
    variables_nuevas = list(),
    avisos = avisos,
    interpretacion = list()
  )
}

describir <- function(x, percentiles) {
  perdidos <- sum(is.na(x))
  x <- x[!is.na(x)]
  n <- length(x)
  m <- if (n > 0) mean(x) else NA_real_
  de <- if (n > 1) stats::sd(x) else NA_real_
  forma <- asimetria_curtosis(x)
  pc <- if (n > 0) stats::quantile(x, percentiles, type = 6, names = FALSE) else rep(NA_real_, length(percentiles))
  # Con pocos casos el tipo 6 no extrapola: queda en el mínimo o el máximo.
  pc <- pmin(pmax(pc, if (n > 0) min(x) else NA), if (n > 0) max(x) else NA)
  r <- data.frame(
    validos = n, perdidos = perdidos, media = m,
    error_estandar = if (n > 1) de / sqrt(n) else NA_real_, de = de,
    minimo = if (n > 0) min(x) else NA_real_, maximo = if (n > 0) max(x) else NA_real_,
    mediana = if (n > 0) stats::median(x) else NA_real_,
    asimetria = forma$g1, ee_asimetria = forma$ee_g1, curtosis = forma$g2, ee_curtosis = forma$ee_g2
  )
  for (i in seq_along(percentiles)) r[[paste0("p", round(percentiles[i] * 100))]] <- pc[i]
  r
}

# Asimetría y curtosis de SPSS (Joanes y Gill, 1998, tipo G).
asimetria_curtosis <- function(x) {
  n <- length(x)
  vacio <- list(g1 = NA_real_, ee_g1 = NA_real_, g2 = NA_real_, ee_g2 = NA_real_)
  if (n < 3) return(vacio)
  d <- x - mean(x)
  m2 <- mean(d^2)
  if (m2 == 0) return(vacio)
  m3 <- mean(d^3)
  m4 <- mean(d^4)
  g1 <- sqrt(n * (n - 1)) / (n - 2) * m3 / m2^1.5
  ee_g1 <- sqrt(6 * n * (n - 1) / ((n - 2) * (n + 1) * (n + 3)))
  if (n < 4) return(list(g1 = g1, ee_g1 = ee_g1, g2 = NA_real_, ee_g2 = NA_real_))
  g2 <- (n - 1) / ((n - 2) * (n - 3)) * ((n + 1) * (m4 / m2^2 - 3) + 6)
  ee_g2 <- 2 * ee_g1 * sqrt((n^2 - 1) / ((n - 3) * (n + 5)))
  list(g1 = g1, ee_g1 = ee_g1, g2 = g2, ee_g2 = ee_g2)
}
