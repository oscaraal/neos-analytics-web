# Mapas perceptuales: análisis de correspondencias simple y escalamiento
# multidimensional (Hair et al., 2019; Malhotra, 2020).

# Correspondencias ---------------------------------------------------------
#
# Tabla de contingencia de dos variables de texto. Descomposición en valores
# singulares de los residuos estandarizados; inercia por dimensión con su
# proporción; puntos de fila y columna con normalización simétrica (la de
# SPSS por defecto: coordenadas estándar por la raíz del valor singular),
# masa, inercia y contribuciones.

tecnica_correspondencias <- function(p) {
  op <- combinar_opciones("correspondencias", p$opciones)
  variables <- unlist(p$variables)
  if (length(variables) != 2) detener("ji_cuadrada.dos_variables", variables = length(variables))
  prep <- preparar_casos(p$datos, variables, p$faltantes %||% "lista", numericas = FALSE)
  fv <- prep$datos[[1]]; cv <- prep$datos[[2]]
  nt <- table(factor_ordenado(fv, variables[1], p$datos), factor_ordenado(cv, variables[2], p$datos))
  if (nrow(nt) < 2 || ncol(nt) < 2) detener("ji_cuadrada.una_categoria")
  n <- sum(nt); pm <- nt / n
  rm <- rowSums(pm); cm <- colSums(pm)
  s <- diag(1 / sqrt(rm)) %*% (pm - outer(rm, cm)) %*% diag(1 / sqrt(cm))
  sv <- svd(s)
  kmax <- min(dim(nt)) - 1
  dims <- min(op$dimensiones, kmax)
  d <- sv$d[seq_len(kmax)]
  inercia <- d^2
  ji2 <- n * sum(inercia)
  gl <- (nrow(nt) - 1) * (ncol(nt) - 1)
  resumen <- data.frame(dimension = seq_len(kmax), valor_singular = d, inercia = inercia,
                        proporcion = inercia / sum(inercia), acumulada = cumsum(inercia) / sum(inercia))
  total <- data.frame(medida = c("inercia_total", "ji2", "gl", "p"),
                      valor = c(sum(inercia), ji2, gl, stats::pchisq(ji2, gl, lower.tail = FALSE)))
  potencia <- switch(op$normalizacion, simetrica = 0.5, principal = 1, estandar = 0,
                     detener("contrato.valor_invalido", opcion = "normalizacion", valor = op$normalizacion))
  puntos <- function(u, masa, etiquetas, tipo) {
    est <- u[, seq_len(dims), drop = FALSE] / sqrt(masa)
    princ <- sweep(est, 2, d[seq_len(dims)], "*")
    coord <- sweep(est, 2, d[seq_len(dims)]^potencia, "*")
    inercia_p <- rowSums((u[, seq_len(kmax), drop = FALSE] %*% diag(d, kmax))^2)
    contrib_a_dim <- u[, seq_len(dims), drop = FALSE]^2
    contrib_de_dim <- (princ^2 * masa) / inercia_p
    t <- data.frame(tipo = tipo, categoria = etiquetas, masa = masa, coord, inercia = inercia_p,
                    contrib_a_dim, contrib_de_dim, row.names = NULL)
    names(t) <- c("tipo", "categoria", "masa", paste0("dimension_", seq_len(dims)), "inercia",
                  paste0("contribucion_a_", seq_len(dims)), paste0("calidad_", seq_len(dims)))
    t
  }
  pts <- rbind(puntos(sv$u, rm, rownames(nt), "fila"), puntos(sv$v, cm, colnames(nt), "columna"))
  # El signo de cada dimensión es arbitrario: invertirla refleja el mapa sin
  # cambiar distancias, inercias ni contribuciones.
  for (j in intersect(as.integer(unlist(op$invertir)), seq_len(dims))) {
    pts[[paste0("dimension_", j)]] <- -pts[[paste0("dimension_", j)]]
  }
  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  interpretacion <- list(aviso("correspondencias.dimensiones", dimensiones = dims,
                               explicada = sum(resumen$proporcion[seq_len(dims)])),
                         aviso(if (total$valor[4] < op$alfa) "ji_cuadrada.asociacion_significativa" else
                           "ji_cuadrada.asociacion_no_significativa", fila = variables[1], columna = variables[2],
                           ji2 = round(ji2, 2), gl = gl, p = total$valor[4], v = round(sqrt(sum(inercia) / (min(dim(nt)) - 1)), 2),
                           tamano = tamano_v(sqrt(sum(inercia) / (min(dim(nt)) - 1)), min(dim(nt)) - 1)))
  list(casos = prep$casos, opciones = op,
       tablas = list(tabla("resumen", resumen), tabla("total", total), tabla("puntos", pts)),
       graficos = list(grafico("mapa", "mapa_perceptual", "puntos", x = "dimension_1",
                               y = if (dims > 1) "dimension_2" else NULL, etiqueta = "categoria", color = "tipo")),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

# Escalamiento multidimensional --------------------------------------------
#
# Métrico clásico de Torgerson (cmdscale). La entrada es una de dos:
#   entrada = "disimilitudes": las variables son las columnas de una matriz
#     cuadrada de disimilitudes entre objetos (por ejemplo, marcas), con una
#     fila por objeto en el mismo orden;
#   entrada = "atributos": las variables son atributos y cada fila un objeto;
#     las distancias son euclidianas entre los atributos estandarizados.
# El ajuste se informa con el estrés 1 de Kruskal y la R² entre distancias
# originales y del mapa.

tecnica_mds <- function(p) {
  op <- combinar_opciones("mds", p$opciones)
  variables <- unlist(p$variables)
  prep <- preparar_casos(p$datos, variables, p$faltantes %||% "lista", numericas = TRUE)
  x <- as.matrix(prep$datos)
  base <- obtener_datos(p$datos)
  etiquetas <- if (!is.null(op$etiqueta)) as.character(base[[op$etiqueta]][prep$filas]) else
    if (op$entrada == "disimilitudes") variables else as.character(prep$filas)
  if (op$entrada == "disimilitudes") {
    if (nrow(x) != ncol(x)) detener("mds.matriz_no_cuadrada", filas = nrow(x), columnas = ncol(x))
    dm <- (x + t(x)) / 2
    asim <- max(abs(x - t(x))) > 1e-8
  } else if (op$entrada == "atributos") {
    z <- if (op$estandarizar) scale(x) else x
    dm <- as.matrix(stats::dist(z))
    asim <- FALSE
  } else detener("contrato.valor_invalido", opcion = "entrada", valor = op$entrada)
  k <- nrow(dm)
  if (k < 3) detener("mds.pocos_objetos", objetos = k)
  dims <- min(op$dimensiones, k - 1)
  cm <- stats::cmdscale(stats::as.dist(dm), k = dims, eig = TRUE)
  coord <- cm$points
  dmap <- as.matrix(stats::dist(coord))
  orig <- dm[lower.tri(dm)]; mapa <- dmap[lower.tri(dmap)]
  estres <- sqrt(sum((orig - mapa)^2) / sum(orig^2))
  r2 <- stats::cor(orig, mapa)^2
  ev <- cm$eig[seq_len(k)]
  positivos <- ev[ev > 1e-10]
  dimensiones <- data.frame(dimension = seq_len(dims), valor_propio = ev[seq_len(dims)],
                            proporcion = ev[seq_len(dims)] / sum(positivos))
  objetos <- data.frame(objeto = etiquetas, coord, row.names = NULL)
  names(objetos)[-1] <- paste0("dimension_", seq_len(dims))
  ajuste <- data.frame(medida = c("estres_kruskal", "r2", "objetos"), valor = c(estres, r2, k))
  avisos <- list()
  if (asim) avisos <- c(avisos, list(aviso("mds.matriz_asimetrica")))
  if (any(ev < -1e-8)) avisos <- c(avisos, list(aviso("mds.valores_negativos")))
  clave <- if (estres <= .05) "mds.ajuste_excelente" else if (estres <= .10) "mds.ajuste_buena" else
    if (estres <= .20) "mds.ajuste_regular" else "mds.ajuste_mala"
  interpretacion <- list(aviso(clave, estres = round(estres, 3), r2 = round(r2, 3),
                               dimensiones = dims))
  if (op$entrada == "atributos") {
    # Vectores de atributos para el mapa: correlación de cada atributo con
    # las dimensiones.
    vec <- data.frame(atributo = variables, stats::cor(x, coord), row.names = NULL)
    names(vec)[-1] <- paste0("dimension_", seq_len(dims))
    tablas_extra <- list(tabla("atributos", vec))
  } else tablas_extra <- list()
  list(casos = prep$casos, opciones = op,
       tablas = c(list(tabla("ajuste", ajuste), tabla("dimensiones", dimensiones), tabla("objetos", objetos)),
                  tablas_extra),
       graficos = list(grafico("mapa", "mapa_perceptual", "objetos", x = "dimension_1",
                               y = if (dims > 1) "dimension_2" else NULL, etiqueta = "objeto",
                               vectores = if (op$entrada == "atributos") "atributos" else NULL)),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}
