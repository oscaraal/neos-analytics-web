# Fiabilidad de una escala: alfa de Cronbach.
#
# Una petición es una escala: las variables son sus afirmaciones. Los casos se
# excluyen según lista dentro de la escala, así que cada escala dice con
# cuántos casos trabajó (con la encuesta de MKE5034, 457 en servicio en línea
# y 884 en las demás). Ningún estadístico falla por valores ausentes: el alfa,
# la omega y la tabla de afirmaciones usan los mismos casos.
#
# Alfa de Cronbach (1951): k / (k - 1) * (1 - suma de varianzas / varianza
# del total). Alfa estandarizada: la misma fórmula con la matriz de
# correlaciones. Omega total de McDonald (1999) con un factor de máxima
# verosimilitud: (suma de cargas)^2 / ((suma de cargas)^2 + suma de unicidades).
# Umbrales de Hair et al. (2019): .70 aceptable; de .60 a .70, aceptable en
# estudios exploratorios.

tecnica_fiabilidad <- function(p) {
  op <- combinar_opciones("fiabilidad", p$opciones)
  prep <- preparar_casos(p$datos, p$variables, p$faltantes %||% "lista")
  x <- as.matrix(prep$datos)
  k <- ncol(x)
  n <- nrow(x)
  if (k < 2) detener("fiabilidad.pocas_afirmaciones", afirmaciones = k)
  if (n < 3) detener("datos.pocos_casos", casos = n)
  varianzas <- apply(x, 2, stats::var)
  sin_varianza <- colnames(x)[varianzas == 0]
  if (length(sin_varianza) > 0) detener("fiabilidad.sin_varianza", variables = sin_varianza)

  alfa <- alfa_cronbach(x)
  r <- stats::cor(x)
  alfa_est <- k / (k - 1) * (1 - k / sum(r))
  total <- rowSums(x)

  resumen <- data.frame(
    medida = c("casos", "afirmaciones", "alfa", "alfa_estandarizada",
               "media_escala", "de_escala", "correlacion_media"),
    valor = c(n, k, alfa, alfa_est, mean(total), stats::sd(total),
              mean(r[upper.tri(r)]))
  )

  omega <- NA_real_
  if (isTRUE(op$omega)) {
    omega <- omega_total(r, n)
    resumen <- rbind(resumen, data.frame(medida = "omega", valor = omega))
  }

  # Por afirmación: correlación con el total sin ella y alfa si se elimina.
  afirmaciones <- data.frame(
    variable = colnames(x),
    media = colMeans(x),
    de = sqrt(varianzas),
    correlacion_item_total = vapply(seq_len(k), function(j) stats::cor(x[, j], total - x[, j]), numeric(1)),
    alfa_si_se_elimina = if (k > 2) vapply(seq_len(k), function(j) alfa_cronbach(x[, -j, drop = FALSE]), numeric(1)) else NA_real_,
    row.names = NULL
  )

  avisos <- list()
  negativas <- afirmaciones$variable[afirmaciones$correlacion_item_total < 0]
  if (length(negativas) > 0) avisos <- c(avisos, list(aviso("fiabilidad.correlacion_negativa", variables = negativas)))
  bajas <- afirmaciones$variable[afirmaciones$correlacion_item_total >= 0 &
                                   afirmaciones$correlacion_item_total < op$umbral_item_total]
  if (length(bajas) > 0) avisos <- c(avisos, list(aviso("fiabilidad.item_total_bajo", variables = bajas,
                                                         umbral = op$umbral_item_total)))
  if (k > 2) {
    suben <- afirmaciones$variable[afirmaciones$alfa_si_se_elimina > alfa]
    if (length(suben) > 0) avisos <- c(avisos, list(aviso("fiabilidad.alfa_sube_sin", variables = suben)))
  }
  if (prep$casos$excluidos > 0) {
    avisos <- c(avisos, list(aviso("datos.casos_excluidos", excluidos = prep$casos$excluidos,
                                   total = prep$casos$total)))
  }

  clave <- if (alfa >= .90) "fiabilidad.nivel_excelente" else if (alfa >= .80) "fiabilidad.nivel_buena" else
    if (alfa >= .70) "fiabilidad.nivel_aceptable" else if (alfa >= .60) "fiabilidad.nivel_exploratoria" else
      "fiabilidad.nivel_insuficiente"
  interpretacion <- list(aviso(clave, alfa = round(alfa, 3), afirmaciones = k, casos = n))

  list(
    casos = prep$casos,
    opciones = op,
    tablas = list(tabla("resumen", resumen), tabla("afirmaciones", afirmaciones)),
    graficos = list(),
    variables_nuevas = list(),
    avisos = avisos,
    interpretacion = interpretacion
  )
}

alfa_cronbach <- function(x) {
  k <- ncol(x)
  k / (k - 1) * (1 - sum(apply(x, 2, stats::var)) / stats::var(rowSums(x)))
}

omega_total <- function(r, n) {
  if (ncol(r) < 3) return(NA_real_)
  f <- tryCatch(stats::factanal(covmat = r, factors = 1, n.obs = n), error = function(e) NULL)
  if (is.null(f)) return(NA_real_)
  l <- sum(f$loadings[, 1])
  l^2 / (l^2 + sum(f$uniquenesses))
}
