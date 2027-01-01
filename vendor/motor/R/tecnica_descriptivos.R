# Frecuencias y descriptivos.
#
# Miran una variable a la vez, así que cada variable usa todos sus casos
# válidos (como Frecuencias y Descriptivos de SPSS) y la tabla dice cuántos
# fueron. Asimetría y curtosis con las fórmulas de SPSS (G1 y G2, con sus
# errores estándar); percentiles con la definición de SPSS (promedio
# ponderado en x(n+1)p, tipo 6 de R).

# Pesos de los casos (encuesta ponderada). Con tope, los pesos mayores que
# tope × el promedio se recortan a ese valor y se reescalan para conservar la
# suma. Efecto de diseño de Kish: n Σw² / (Σw)²; tamaño efectivo: n / efecto.
pesos_de <- function(nombre, peso, tope = NULL) {
  if (is.null(peso)) return(NULL)
  df <- obtener_datos(nombre)
  w <- df[[peso]] %||% detener("datos.variable_no_existe", variables = peso)
  if (!is.numeric(w)) detener("datos.variable_no_numerica", variables = peso)
  if (any(w < 0, na.rm = TRUE)) detener("pesos.negativos", variable = peso)
  recortados <- 0L
  if (!is.null(tope)) {
    ok <- !is.na(w)
    suma <- sum(w[ok]); limite <- as.numeric(tope) * mean(w[ok])
    recortados <- sum(w[ok] > limite)
    w[ok] <- pmin(w[ok], limite)
    w[ok] <- w[ok] * suma / sum(w[ok])
  }
  list(w = w, nombre = peso, recortados = recortados, tope = tope)
}

resumen_pesos <- function(w, recortados = 0L, tope = NULL) {
  w <- w[!is.na(w)]
  n <- length(w); deff <- n * sum(w^2) / sum(w)^2
  data.frame(medida = c("casos", "suma_pesos", "peso_minimo", "peso_maximo", "efecto_diseno", "n_efectivo",
                        if (!is.null(tope)) c("tope_pesos", "pesos_recortados")),
             valor = c(n, sum(w), min(w), max(w), deff, n / deff, if (!is.null(tope)) c(as.numeric(tope), recortados)))
}

tecnica_frecuencias <- function(p) {
  op <- combinar_opciones("frecuencias", p$opciones)
  prep <- preparar_por_variable(p$datos, p$variables, numericas = FALSE)
  pw <- pesos_de(p$datos, op$peso, op$tope_pesos)
  if (!op$intervalo %in% c("ninguno", "wilson", "wald")) detener("contrato.valor_invalido", opcion = "intervalo", valor = op$intervalo)
  if (!op$orden %in% c("variable", "descendente", "ascendente")) detener("contrato.valor_invalido", opcion = "orden", valor = op$orden)
  filas <- list()
  avisos <- list()
  for (v in names(prep$datos)) {
    x <- prep$datos[[v]]
    w <- if (is.null(pw)) rep(1, length(x)) else pw$w
    usar <- !is.na(w)
    x <- x[usar]; w <- w[usar]
    n <- length(x)
    validos <- !is.na(x)
    if (!any(validos)) {
      avisos <- c(avisos, list(aviso("datos.variable_vacia", variables = v)))
      next
    }
    niveles <- niveles_variable(x[validos], v, p$datos)
    if (length(niveles) > op$maximo_categorias) {
      avisos <- c(avisos, list(aviso("frecuencias.demasiadas_categorias", variable = v,
                                     categorias = length(niveles), maximo = op$maximo_categorias)))
      next
    }
    fx <- factor(x[validos], levels = niveles)
    f <- as.vector(table(fx))
    fw <- as.vector(tapply(w[validos], fx, sum)); fw[is.na(fw)] <- 0
    total_w <- sum(w); validos_w <- sum(w[validos])
    pv <- fw / validos_w
    d <- data.frame(variable = v, valor = etiquetas_valores(niveles, v, p$datos), frecuencia = f,
                    porcentaje = fw / total_w, porcentaje_valido = pv, stringsAsFactors = FALSE)
    if (!is.null(pw)) d$frecuencia_ponderada <- fw
    if (op$orden != "variable") d <- d[order(d$porcentaje_valido, decreasing = op$orden == "descendente"), , drop = FALSE]
    d$porcentaje_acumulado <- cumsum(d$porcentaje_valido)
    if (op$intervalo != "ninguno") {
      # Con pesos, el intervalo usa el tamaño efectivo (Kish) de los válidos.
      wv <- w[validos]
      ne <- if (is.null(pw)) sum(validos) else sum(wv)^2 / sum(wv^2)
      ic <- t(vapply(d$porcentaje_valido, function(pp) {
        if (op$intervalo == "wilson") ic_wilson(pp * ne, ne, op$confianza) else ic_wald(pp * ne, ne, op$confianza)
      }, numeric(2)))
      d$ic_inferior <- ic[, 1]; d$ic_superior <- ic[, 2]
      d$margen_error <- stats::qnorm(1 - (1 - op$confianza) / 2) * sqrt(d$porcentaje_valido * (1 - d$porcentaje_valido) / ne)
    }
    filas[[length(filas) + 1]] <- d
    perdidos <- sum(!validos)
    if (perdidos > 0) {
      m <- d[1, , drop = FALSE]
      m[1, ] <- NA; m$variable <- v; m$frecuencia <- perdidos; m$porcentaje <- sum(w[!validos]) / total_w
      if (!is.null(pw)) m$frecuencia_ponderada <- sum(w[!validos])
      filas[[length(filas) + 1]] <- m
    }
  }
  frecuencias <- if (length(filas) > 0) do.call(rbind, filas) else
    data.frame(variable = character(), valor = character(), frecuencia = integer(),
               porcentaje = numeric(), porcentaje_valido = numeric(), porcentaje_acumulado = numeric())
  rownames(frecuencias) <- NULL
  tablas <- list(tabla("frecuencias", frecuencias))
  if (!is.null(pw)) {
    tablas <- c(tablas, list(tabla("pesos", resumen_pesos(pw$w, pw$recortados, pw$tope))))
    avisos <- c(avisos, list(aviso("pesos.usados", peso = pw$nombre)))
  }
  list(
    casos = prep$casos,
    opciones = op,
    tablas = tablas,
    graficos = list(grafico("barras", "barras", "frecuencias", x = "valor", y = if (is.null(pw)) "frecuencia" else "frecuencia_ponderada",
                            panel = "variable", horizontal = isTRUE(op$horizontal),
                            inferior = if (op$intervalo != "ninguno") "ic_inferior" else NULL,
                            superior = if (op$intervalo != "ninguno") "ic_superior" else NULL)),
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
  pw <- pesos_de(p$datos, op$peso, op$tope_pesos)
  filas <- list()
  for (v in names(prep$datos)) {
    for (gn in names(grupos)) {
      x <- prep$datos[[v]][grupos[[gn]]]
      d <- describir(x, op$percentiles, op$cuartiles)
      if (!is.null(pw)) {
        # Media, DE y error estándar ponderados; el error con el tamaño
        # efectivo de Kish. Los percentiles quedan sin ponderar.
        w <- pw$w[grupos[[gn]]]; ok <- !is.na(x) & !is.na(w)
        xx <- x[ok]; ww <- w[ok]
        if (length(xx) > 1 && sum(ww) > 0) {
          mw <- sum(ww * xx) / sum(ww)
          ne <- sum(ww)^2 / sum(ww^2)
          dw <- sqrt(sum(ww * (xx - mw)^2) / sum(ww) * ne / (ne - 1))
          d$media <- mw; d$de <- dw; d$error_estandar <- dw / sqrt(ne)
          d$n_efectivo <- ne
        }
      }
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
  # Medias con su intervalo (t), una por variable (y grupo), para graficarlas
  # juntas; con orden, de la media más alta a la más baja.
  zt <- function(n) if (n > 1) stats::qt(1 - (1 - op$confianza) / 2, n - 1) else NA_real_
  nn <- if (is.null(tab$n_efectivo)) tab$validos else ifelse(is.na(tab$n_efectivo), tab$validos, tab$n_efectivo)
  medias <- data.frame(variable = tab$variable, grupo = tab$grupo %||% NA, media = tab$media,
                       ic_inferior = tab$media - vapply(nn, zt, numeric(1)) * tab$error_estandar,
                       ic_superior = tab$media + vapply(nn, zt, numeric(1)) * tab$error_estandar,
                       casos = tab$validos, stringsAsFactors = FALSE)
  if (is.null(op$grupo)) medias$grupo <- NULL
  if (op$orden_medias != "variable") medias <- medias[order(medias$media, decreasing = op$orden_medias == "descendente"), , drop = FALSE]
  rownames(medias) <- NULL
  tablas <- list(tabla("descriptivos", tab), tabla("medias", medias))
  if (!is.null(pw)) {
    tablas <- c(tablas, list(tabla("pesos", resumen_pesos(pw$w, pw$recortados, pw$tope))))
    avisos <- c(avisos, list(aviso("pesos.usados", peso = pw$nombre)))
  }
  list(
    casos = prep$casos,
    opciones = op,
    tablas = tablas,
    graficos = list(grafico("cajas", "cajas", "descriptivos", x = "variable",
                            y = c("minimo", "p25", "mediana", "p75", "maximo")),
                    grafico("medias_variables", "medias_con_intervalo", "medias", x = "variable", y = "media",
                            inferior = "ic_inferior", superior = "ic_superior", panel = if (is.null(op$grupo)) NULL else "grupo")),
    variables_nuevas = list(),
    avisos = avisos,
    interpretacion = list()
  )
}

# Percentiles de SPSS y Minitab (tipo 6) o lineales, los de Excel y pandas
# (tipo 7). Con pocos casos el tipo 6 no extrapola: queda en el mínimo o el
# máximo.
cuantiles <- function(x, probabilidades, cuartiles = "spss") {
  if (!cuartiles %in% c("spss", "lineal")) detener("contrato.valor_invalido", opcion = "cuartiles", valor = cuartiles)
  if (length(x) == 0) return(rep(NA_real_, length(probabilidades)))
  q <- stats::quantile(x, probabilidades, type = if (cuartiles == "lineal") 7 else 6, names = FALSE)
  pmin(pmax(q, min(x)), max(x))
}

describir <- function(x, percentiles, cuartiles = "spss") {
  perdidos <- sum(is.na(x))
  x <- x[!is.na(x)]
  n <- length(x)
  m <- if (n > 0) mean(x) else NA_real_
  de <- if (n > 1) stats::sd(x) else NA_real_
  forma <- asimetria_curtosis(x)
  pc <- cuantiles(x, percentiles, cuartiles)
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
