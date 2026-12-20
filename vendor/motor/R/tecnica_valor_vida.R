# Valor de vida del cliente (CLV) con retención (Gupta y Lehmann, 2003;
# Kumar y Reinartz, 2016).
#
# El margen por periodo es el monto del periodo por el porcentaje de margen.
# Con retención r y tasa de descuento d por periodo, el valor de un cliente es
# el margen por el multiplicador:
#   horizonte infinito: r / (1 + d - r)
#   horizonte de T periodos: suma de (r / (1 + d))^t para t = 1 a T
# Es la fórmula del curso MKE5034 (el cliente paga al final de cada periodo
# que sigue activo).
#
# La retención puede ser una sola tasa para todos (opción retencion con un
# número), una variable con la retención de cada cliente (retencion con el
# nombre de la variable) o la probabilidad de abandono de cada cliente
# (opción abandono, por ejemplo la propensión de la logística): entonces
# r = 1 - p. Devuelve la tabla de multiplicadores por escenario, el resumen
# del valor de los clientes, la concentración por decil y el valor de cada
# cliente como variable nueva.

tecnica_valor_vida <- function(p) {
  op <- combinar_opciones("valor_vida", p$opciones)
  for (o in c("monto", "margen", "descuento")) {
    if (is.null(op[[o]])) detener("contrato.falta_opcion", opcion = o)
  }
  if (!is.numeric(op$margen) || op$margen <= 0 || op$margen > 1) {
    detener("contrato.valor_invalido", opcion = "margen", valor = op$margen)
  }
  if (!is.numeric(op$descuento) || op$descuento < 0) {
    detener("contrato.valor_invalido", opcion = "descuento", valor = op$descuento)
  }
  horizonte <- op$horizonte
  if (!is.null(horizonte) && (!is.numeric(horizonte) || horizonte < 1 || horizonte != round(horizonte))) {
    detener("contrato.valor_invalido", opcion = "horizonte", valor = horizonte)
  }
  if (is.null(op$retencion) == is.null(op$abandono)) detener("valor_vida.retencion_o_abandono")
  constante <- is.numeric(op$retencion)
  variable_r <- if (constante) NULL else op$retencion %||% op$abandono
  prep <- preparar_casos(p$datos, c(op$monto, variable_r), p$faltantes %||% "lista")
  monto <- prep$datos[[op$monto]]
  r <- if (constante) rep(op$retencion, length(monto)) else if (!is.null(op$retencion)) {
    prep$datos[[op$retencion]]
  } else {
    1 - prep$datos[[op$abandono]]
  }
  if (any(r < 0 | r > 1)) {
    detener("valor_vida.retencion_fuera", variable = variable_r %||% "retencion")
  }
  if (is.null(horizonte) && op$descuento == 0 && any(r >= 1)) detener("valor_vida.valor_infinito")

  multiplicar <- function(r) multiplicador_clv(r, op$descuento, horizonte)
  margen <- monto * op$margen
  clv <- margen * multiplicar(r)

  escenarios <- sort(unique(c(unlist(op$escenarios), if (constante) op$retencion)))
  escenarios <- escenarios[escenarios >= 0 & (escenarios < 1 | op$descuento > 0 | !is.null(horizonte))]
  multiplicadores <- data.frame(retencion = escenarios, multiplicador = multiplicar(escenarios),
                                vida_esperada = 1 / (1 - pmin(escenarios, 1 - 1e-12)))
  multiplicadores$vida_esperada[escenarios >= 1] <- NA
  if (!is.null(horizonte)) multiplicadores$vida_esperada <- NULL

  resumen <- data.frame(
    medida = c("casos", "margen_medio", "retencion_media", "multiplicador_medio", "media", "mediana",
               "desviacion_estandar", "minimo", "maximo", "capital_de_clientes"),
    valor = c(length(clv), mean(margen), mean(r), mean(multiplicar(r)), mean(clv), stats::median(clv),
              stats::sd(clv), min(clv), max(clv), sum(clv))
  )
  concentracion <- tabla_concentracion(clv, op$grupos)
  tablas <- list(tabla("multiplicadores", multiplicadores), tabla("resumen", resumen),
                 tabla("concentracion", concentracion))

  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  if (any(monto < 0)) avisos <- c(avisos, list(aviso("valor_vida.montos_negativos", variable = op$monto,
                                                     casos = sum(monto < 0))))
  if (op$descuento == 0) avisos <- c(avisos, list(aviso("valor_vida.sin_descuento")))

  interpretacion <- list(
    aviso("valor_vida.resumen", media = round(mean(clv), 2), mediana = round(stats::median(clv), 2),
          total = round(sum(clv), 2), casos = length(clv)),
    aviso("valor_vida.concentracion", fraccion = concentracion$casos_acumulados[1],
          participacion = concentracion$participacion[1])
  )
  if (constante) {
    interpretacion <- c(interpretacion, list(aviso("valor_vida.multiplicador", retencion = op$retencion,
                                                   descuento = op$descuento,
                                                   multiplicador = round(multiplicar(op$retencion), 2))))
  }
  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    variables_nuevas <- list(list(nombre = op$nombre, filas = prep$filas, valores = unname(clv)))
  }
  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("concentracion", "barras", "concentracion", x = "grupo", y = "participacion"),
                       grafico("multiplicadores", "lineas", "multiplicadores", x = "retencion", y = "multiplicador")),
       variables_nuevas = variables_nuevas, avisos = avisos, interpretacion = interpretacion)
}

multiplicador_clv <- function(r, d, horizonte = NULL) {
  q <- r / (1 + d)
  if (is.null(horizonte)) return(r / (1 + d - r))
  ifelse(abs(1 - q) < 1e-12, horizonte, q * (1 - q^horizonte) / (1 - q))
}

# Grupos de igual tamaño del de mayor valor al de menor (como la tabla de
# ganancias): cuánto del capital de clientes reúne cada grupo.
tabla_concentracion <- function(valor, grupos) {
  n <- length(valor)
  v <- sort(valor, decreasing = TRUE)
  g <- ceiling(seq_len(n) * grupos / n)
  total <- sum(v)
  t <- do.call(rbind, lapply(split(v, g), function(x) {
    data.frame(casos = length(x), valor_total = sum(x), valor_medio = mean(x), valor_minimo = min(x))
  }))
  t <- cbind(grupo = seq_len(nrow(t)), t)
  t$participacion <- t$valor_total / total
  t$participacion_acumulada <- cumsum(t$valor_total) / total
  t$casos_acumulados <- cumsum(t$casos) / n
  rownames(t) <- NULL
  t
}
