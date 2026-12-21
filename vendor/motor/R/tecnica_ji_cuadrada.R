# Ji cuadrada de independencia con tabla de contingencia.
#
# Como Tablas cruzadas de SPSS: frecuencias observadas y esperadas,
# porcentajes por fila y por columna, residuos tipificados corregidos, ji
# cuadrada de Pearson, razón de verosimilitud y, en tablas de 2 x 2, la
# corrección de continuidad de Yates y la prueba exacta de Fisher. Tamaño
# del efecto: V de Cramér (y phi en 2 x 2). Se avisa si más del 20% de las
# celdas tiene una frecuencia esperada menor que 5 (Cochran, 1954).

tecnica_ji_cuadrada <- function(p) {
  op <- combinar_opciones("ji_cuadrada", p$opciones)
  variables <- unlist(p$variables)
  if (length(variables) != 2) detener("ji_cuadrada.dos_variables", variables = length(variables))
  prep <- preparar_casos(p$datos, variables, p$faltantes %||% "lista", numericas = FALSE)
  fv <- prep$datos[[1]]; cv <- prep$datos[[2]]
  obs <- table(factor_ordenado(fv, variables[1], p$datos), factor_ordenado(cv, variables[2], p$datos))
  if (nrow(obs) < 2 || ncol(obs) < 2) detener("ji_cuadrada.una_categoria")
  n <- sum(obs)
  esp <- outer(rowSums(obs), colSums(obs)) / n
  pf <- rowSums(obs) / n; pc <- colSums(obs) / n
  res_aj <- (obs - esp) / sqrt(esp * outer(1 - pf, 1 - pc))
  celdas <- expand.grid(fila = rownames(obs), columna = colnames(obs), stringsAsFactors = FALSE)
  contingencia <- data.frame(
    celdas, observada = as.vector(obs), esperada = as.vector(esp),
    porcentaje_fila = as.vector(obs / rowSums(obs)),
    porcentaje_columna = as.vector(t(t(obs) / colSums(obs))),
    porcentaje_total = as.vector(obs / n), residuo_ajustado = as.vector(res_aj)
  )
  names(contingencia)[1:2] <- variables
  gl <- (nrow(obs) - 1) * (ncol(obs) - 1)
  ji2 <- sum((obs - esp)^2 / esp)
  g2 <- 2 * sum(ifelse(obs > 0, obs * log(obs / esp), 0))
  pruebas <- data.frame(prueba = c("pearson", "razon_verosimilitud"), valor = c(ji2, g2), gl = gl,
                        p = stats::pchisq(c(ji2, g2), gl, lower.tail = FALSE))
  dos_por_dos <- all(dim(obs) == 2)
  if (dos_por_dos) {
    yates <- suppressWarnings(stats::chisq.test(obs, correct = TRUE)$statistic)
    fisher <- stats::fisher.test(obs)$p.value
    pruebas <- rbind(pruebas, data.frame(prueba = c("yates", "fisher_exacta"), valor = c(yates, NA),
                                         gl = c(1, NA), p = c(stats::pchisq(yates, 1, lower.tail = FALSE), fisher)))
  }
  v <- sqrt(ji2 / (n * (min(dim(obs)) - 1)))
  efecto <- data.frame(medida = "v_cramer", valor = v)
  if (dos_por_dos) {
    phi <- (obs[1, 1] * obs[2, 2] - obs[1, 2] * obs[2, 1]) /
      sqrt(prod(rowSums(obs)) * prod(colSums(obs)))
    efecto <- rbind(data.frame(medida = "phi", valor = phi), efecto)
  }
  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  bajas <- mean(esp < 5)
  if (bajas > .20) avisos <- c(avisos, list(aviso("ji_cuadrada.esperadas_bajas", porcentaje = bajas,
                                                  minima = min(esp))))
  p_val <- pruebas$p[1]
  clave <- if (p_val < op$alfa) "ji_cuadrada.asociacion_significativa" else "ji_cuadrada.asociacion_no_significativa"
  destacadas <- contingencia[abs(contingencia$residuo_ajustado) > 1.96, 1:2]
  interpretacion <- list(aviso(clave, fila = variables[1], columna = variables[2], ji2 = round(ji2, 3),
                               gl = gl, p = p_val, v = round(v, 3), tamano = tamano_v(v, min(dim(obs)) - 1)))
  if (p_val < op$alfa && nrow(destacadas) > 0) {
    interpretacion <- c(interpretacion, lapply(seq_len(nrow(destacadas)), function(i) {
      fila <- contingencia[abs(contingencia$residuo_ajustado) > 1.96, ][i, ]
      aviso(if (fila$residuo_ajustado > 0) "ji_cuadrada.celda_mas" else "ji_cuadrada.celda_menos",
            fila = fila[[1]], columna = fila[[2]], residuo = round(fila$residuo_ajustado, 2))
    }))
  }
  tablas <- list(tabla("contingencia", contingencia), tabla("pruebas", pruebas), tabla("efecto", efecto))
  graficos <- list(grafico("barras_agrupadas", "barras_agrupadas", "contingencia", x = variables[1],
                           y = "porcentaje_fila", color = variables[2]))
  # Una sola categoría de las filas en cada grupo de las columnas (el % de
  # "Sí, seguro" por grupo de edad), con su intervalo de Wilson.
  categoria <- unlist(op$categoria)
  if (length(categoria) > 0) {
    categoria <- as.character(categoria[1])
    if (!categoria %in% rownames(obs)) detener("contrato.valor_invalido", opcion = "categoria", valor = categoria)
    x <- obs[categoria, ]; tot <- colSums(obs)
    ic <- t(vapply(seq_along(x), function(j) ic_wilson(x[[j]], tot[[j]], op$confianza), numeric(2)))
    por_grupo <- data.frame(grupo = colnames(obs), proporcion = as.numeric(x / tot), ic_inferior = ic[, 1], ic_superior = ic[, 2],
                            casos = as.numeric(x), total = as.numeric(tot), stringsAsFactors = FALSE)
    tablas <- c(tablas, list(tabla("categoria_por_grupo", por_grupo)))
    destacar <- unlist(op$destacar)
    graficos <- c(graficos, list(grafico("categoria_por_grupo", "medias_con_intervalo", "categoria_por_grupo", x = "grupo",
                                         y = "proporcion", inferior = "ic_inferior", superior = "ic_superior", porcentaje = TRUE,
                                         categoria = categoria, variable = variables[2],
                                         destacar = if (length(destacar)) as.character(destacar[1]) else NULL)))
  }
  list(casos = prep$casos, opciones = op, tablas = tablas, graficos = graficos,
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

# Umbrales de Cohen (1988) para la V de Cramér según los grados de libertad
# de la dimensión menor.
tamano_v <- function(v, gl_menor) {
  w <- v * sqrt(gl_menor)
  if (w < .1) "trivial" else if (w < .3) "pequeno" else if (w < .5) "mediano" else "grande"
}
