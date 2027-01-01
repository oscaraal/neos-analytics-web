# Análisis de texto: el método del Cuaderno 2 de MKE5034 (tema 3.3,
# monitoreo y análisis de medios sociales).
#
# Tres técnicas sobre una o varias variables de texto, que se unen con un
# espacio (por ejemplo título y texto de una reseña):
#   texto_frecuencias   palabras más frecuentes, en total o por grupo.
#   texto_tono          tono con un diccionario de palabras positivas y
#                       negativas, y su acuerdo con una codificación manual.
#   texto_clasificador  clasificador que aprende de los textos codificados a
#                       mano: TF-IDF de palabras y pares de palabras con
#                       regresión logística con penalización L2, validado con
#                       validación cruzada estratificada. El vocabulario se
#                       aprende de nuevo en cada pliegue solo con los textos de
#                       entrenamiento (como la tubería de scikit-learn).
#
# Todas normalizan antes: minúsculas, sin acentos, sin marcas como [EMPRESA],
# solo letras, números y espacios.

normalizar_texto <- function(x) {
  x <- enc2utf8(as.character(x))
  x[is.na(x)] <- ""
  x <- chartr(paste0(LETRAS_CON_ACENTO, "ABCDEFGHIJKLMNOPQRSTUVWXYZ"),
              paste0(LETRAS_BASE, "abcdefghijklmnopqrstuvwxyz"), x)
  x <- gsub("[\u0300-\u036f]", "", x, perl = TRUE)   # marcas sueltas (NFD)
  x <- gsub("\\[[a-z_]+\\]", " ", x, perl = TRUE)
  x <- gsub("[^a-z0-9 ]", " ", x, useBytes = TRUE)
  x <- gsub(" +", " ", x, useBytes = TRUE)
  trimws(x)
}

# Une las variables de texto pedidas, con los ausentes como texto vacío.
preparar_textos <- function(p) {
  variables <- unlist(p$variables)
  if (length(variables) == 0) detener("datos.sin_variables")
  df <- obtener_datos(p$datos)
  faltan <- setdiff(variables, names(df))
  if (length(faltan) > 0) detener("datos.variable_no_existe", variables = faltan)
  partes <- lapply(variables, function(v) { x <- as.character(df[[v]]); x[is.na(x)] <- ""; x })
  texto <- normalizar_texto(do.call(paste, c(partes, sep = " ")))
  list(df = df, texto = texto,
       casos = list(total = nrow(df), usados = nrow(df), excluidos = 0L, tratamiento = "texto_vacio"))
}

palabras_de <- function(texto) strsplit(texto, " ", fixed = TRUE)

# ---------------------------------------------------------------------------
# Frecuencias

tecnica_texto_frecuencias <- function(p) {
  op <- combinar_opciones("texto_frecuencias", p$opciones)
  prep <- preparar_textos(p)
  vacias <- unlist(op$vacias %||% LISTAS_TEXTO$vacias)
  grupos <- grupos_de_texto(prep$df, op$grupo, op$grupos)
  filas <- list(); casos <- list()
  for (g in names(grupos)) {
    palabras <- unlist(palabras_de(prep$texto[grupos[[g]]]))
    palabras <- palabras[!palabras %in% vacias & nchar(palabras) >= op$minimo_letras]
    t <- contar_palabras(palabras)
    t <- utils::head(t, op$palabras)
    if (nrow(t) > 0) filas[[g]] <- data.frame(grupo = g, orden = seq_len(nrow(t)), t, stringsAsFactors = FALSE)
    casos[[g]] <- data.frame(grupo = g, textos = length(grupos[[g]]), palabras = length(palabras),
                             palabras_distintas = length(unique(palabras)))
  }
  frecuencias <- do.call(rbind, filas)
  if (is.null(frecuencias)) frecuencias <- data.frame(grupo = character(0), orden = integer(0),
                                                      palabra = character(0), veces = integer(0))
  rownames(frecuencias) <- NULL
  resumen <- do.call(rbind, casos); rownames(resumen) <- NULL
  avisos <- list()
  if (nrow(prep$df) < 300) avisos <- c(avisos, list(aviso("texto.pocos_textos", textos = nrow(prep$df))))
  casos <- prep$casos
  casos$usados <- length(unique(unlist(grupos)))
  casos$excluidos <- casos$total - casos$usados
  if (casos$excluidos > 0 && !is.null(op$grupos)) {
    avisos <- c(avisos, list(aviso("texto.fuera_de_grupos", excluidos = casos$excluidos, total = casos$total)))
  }
  list(casos = casos, opciones = op,
       tablas = list(tabla("frecuencias", frecuencias), tabla("resumen", resumen)),
       graficos = list(grafico("frecuencias", "barras", "frecuencias", x = "palabra", y = "veces", grupo = "grupo")),
       variables_nuevas = list(), avisos = avisos, interpretacion = list())
}

# Cuenta y ordena de más a menos frecuente; los empates quedan en el orden en
# que aparece cada palabra por primera vez (como Counter.most_common).
contar_palabras <- function(palabras) {
  if (length(palabras) == 0) return(data.frame(palabra = character(0), veces = integer(0)))
  u <- unique(palabras)
  veces <- tabulate(match(palabras, u), length(u))
  o <- order(-veces, seq_along(u))
  data.frame(palabra = u[o], veces = veces[o], stringsAsFactors = FALSE)
}

# Sin grupo, un solo grupo con todos. Con grupo, uno por valor de la variable,
# o los que define la opción grupos: list(nombre = valores).
grupos_de_texto <- function(df, grupo, grupos) {
  if (is.null(grupo)) return(list(todos = seq_len(nrow(df))))
  if (!grupo %in% names(df)) detener("datos.variable_no_existe", variables = grupo)
  x <- df[[grupo]]
  if (is.null(grupos)) {
    valores <- sort(unique(x[!is.na(x)]), method = "radix")
    return(stats::setNames(lapply(valores, function(v) which(mismo_texto(x, v))), as.character(valores)))
  }
  lapply(grupos, function(vals) which(Reduce(`|`, lapply(unlist(vals), function(v) mismo_texto(x, v)))))
}

# ---------------------------------------------------------------------------
# Tono con diccionario

tecnica_texto_tono <- function(p) {
  op <- combinar_opciones("texto_tono", p$opciones)
  prep <- preparar_textos(p)
  positivas <- unlist(op$positivas %||% LISTAS_TEXTO$positivas)
  negativas <- unlist(op$negativas %||% LISTAS_TEXTO$negativas)
  et <- op$etiquetas
  palabras <- palabras_de(prep$texto)
  puntos <- vapply(palabras, function(w) sum(w %in% positivas) - sum(w %in% negativas), numeric(1))
  tono <- ifelse(puntos > 0, et$positivo, ifelse(puntos < 0, et$negativo, et$neutro))
  niveles <- c(et$positivo, et$neutro, et$negativo)
  distribucion <- data.frame(tono = niveles, casos = vapply(niveles, function(n) sum(tono == n), numeric(1)))
  distribucion$porcentaje <- distribucion$casos / length(tono)
  tablas <- list(tabla("distribucion", distribucion))
  interpretacion <- list()
  avisos <- list()
  if (!is.null(op$referencia)) {
    if (!op$referencia %in% names(prep$df)) detener("datos.variable_no_existe", variables = op$referencia)
    ref <- as.character(prep$df[[op$referencia]])
    con <- !is.na(ref)
    if (sum(con) == 0) detener("texto.sin_codificacion", variable = op$referencia)
    ac <- tablas_acuerdo(ref[con], tono[con], c(niveles, setdiff(sort(unique(ref[con]), method = "radix"), niveles)))
    tablas <- c(tablas, list(tabla("acuerdo", ac$acuerdo), tabla("confusion", ac$confusion, de_datos = seq(2, ncol(ac$confusion) - 1)),
                             tabla("por_clase", ac$por_clase)))
    interpretacion <- c(interpretacion, list(
      aviso("texto.acuerdo_diccionario", acuerdo = ac$acierto, casos = sum(con), kappa = ac$kappa),
      aviso("texto.clase_mas_dificil", clase = ac$dificil$clase, aciertos = ac$dificil$aciertos,
            casos = ac$dificil$casos)))
  } else {
    avisos <- c(avisos, list(aviso("texto.sin_validar")))
  }
  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    variables_nuevas <- list(list(nombre = op$nombre, filas = seq_along(tono), valores = unname(tono)),
                             list(nombre = paste0(op$nombre, "_puntos"), filas = seq_along(tono),
                                  valores = unname(puntos)))
  }
  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("distribucion", "barras", "distribucion", x = "tono", y = "porcentaje")),
       variables_nuevas = variables_nuevas, avisos = avisos, interpretacion = interpretacion)
}

# Acuerdo entre la codificación manual y la automática: porcentaje, kappa de
# Cohen, matriz de confusión y aciertos por clase.
tablas_acuerdo <- function(observado, pronosticado, niveles) {
  niveles <- unique(c(niveles, sort(unique(pronosticado), method = "radix")))
  m <- table(factor(observado, levels = niveles), factor(pronosticado, levels = niveles))
  n <- sum(m)
  po <- sum(diag(m)) / n
  pe <- sum(rowSums(m) * colSums(m)) / n^2
  kappa <- (po - pe) / (1 - pe)
  confusion <- data.frame(observado = niveles, matrix(as.vector(m), nrow = length(niveles),
                                                       dimnames = list(NULL, niveles)),
                          total = as.vector(rowSums(m)), check.names = FALSE, stringsAsFactors = FALSE)
  por_clase <- data.frame(clase = niveles, casos = as.vector(rowSums(m)), aciertos = as.vector(diag(m)),
                          sensibilidad = as.vector(diag(m) / rowSums(m)),
                          precision = as.vector(diag(m) / colSums(m)), stringsAsFactors = FALSE)
  por_clase$f1 <- 2 * por_clase$precision * por_clase$sensibilidad / (por_clase$precision + por_clase$sensibilidad)
  validas <- por_clase[por_clase$casos > 0, ]
  dificil <- validas[order(validas$sensibilidad, -validas$casos), ][1, ]
  acuerdo <- data.frame(medida = c("casos", "coincidencias", "acuerdo", "kappa"),
                        valor = c(n, sum(diag(m)), po, kappa))
  list(acuerdo = acuerdo, confusion = confusion, por_clase = por_clase, acierto = po, kappa = kappa,
       dificil = dificil)
}

# ---------------------------------------------------------------------------
# Clasificador

tecnica_texto_clasificador <- function(p) {
  op <- combinar_opciones("texto_clasificador", p$opciones)
  if (is.null(op$etiqueta)) detener("contrato.falta_opcion", opcion = "etiqueta")
  prep <- preparar_textos(p)
  if (!op$etiqueta %in% names(prep$df)) detener("datos.variable_no_existe", variables = op$etiqueta)
  if (!is.numeric(op$c) || op$c <= 0) detener("contrato.valor_invalido", opcion = "c", valor = op$c)
  ngramas <- as.integer(unlist(op$ngramas))
  etiqueta <- as.character(prep$df[[op$etiqueta]])
  con <- which(!is.na(etiqueta))
  y <- etiqueta[con]
  clases <- sort(unique(y), method = "radix")
  if (length(clases) < 2) detener("texto.una_sola_clase", variable = op$etiqueta)
  terminos <- terminos_texto(prep$texto, ngramas)
  pliegue <- pliegues_estratificados(y, op$pliegues)
  if (min(table(y)) < op$pliegues) {
    avisos_clase <- list(aviso("texto.clase_pequena", minimo = min(table(y)), pliegues = op$pliegues))
  } else {
    avisos_clase <- list()
  }
  pred_cv <- character(length(y))
  for (k in seq_len(op$pliegues)) {
    prueba <- which(pliegue == k)
    if (length(prueba) == 0) next
    entrena <- which(pliegue != k)
    modelo <- ajustar_clasificador(terminos[con[entrena]], y[entrena], op)
    pred_cv[prueba] <- predecir_clasificador(modelo, terminos[con[prueba]])$clase
  }
  ac <- tablas_acuerdo(y, pred_cv, clases)
  final <- ajustar_clasificador(terminos[con], y, op)
  todas <- predecir_clasificador(final, terminos)
  distribucion <- data.frame(clase = clases, casos = vapply(clases, function(cl) sum(todas$clase == cl), numeric(1)))
  distribucion$porcentaje <- distribucion$casos / length(todas$clase)
  validacion <- data.frame(medida = c("codificados", "pliegues", "aciertos", "acierto", "kappa", "vocabulario"),
                           valor = c(length(y), op$pliegues, sum(pred_cv == y), ac$acierto, ac$kappa,
                                     length(final$vocabulario)))
  tablas <- list(tabla("validacion", validacion), tabla("confusion", ac$confusion, de_datos = seq(2, ncol(ac$confusion) - 1)), tabla("por_clase", ac$por_clase),
                 tabla("distribucion", distribucion), tabla("terminos", terminos_principales(final, op$terminos)))
  avisos <- avisos_clase
  if (!final$convergio) avisos <- c(avisos, list(aviso("texto.no_convergio")))
  if (nrow(prep$df) < 300) avisos <- c(avisos, list(aviso("texto.pocos_textos", textos = nrow(prep$df))))
  interpretacion <- list(
    aviso("texto.acierto_clasificador", acierto = ac$acierto, aciertos = sum(pred_cv == y), casos = length(y),
          pliegues = op$pliegues, kappa = ac$kappa),
    aviso("texto.clase_mas_dificil", clase = ac$dificil$clase, aciertos = ac$dificil$aciertos,
          casos = ac$dificil$casos))
  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    variables_nuevas <- list(list(nombre = paste0(op$etiqueta, "_pronosticado"), filas = seq_along(todas$clase),
                                  valores = todas$clase))
  }
  list(casos = list(total = nrow(prep$df), usados = length(y), excluidos = nrow(prep$df) - length(y),
                    tratamiento = "sin_codificar_fuera"),
       opciones = op, tablas = tablas,
       graficos = list(grafico("distribucion", "barras", "distribucion", x = "clase", y = "porcentaje")),
       variables_nuevas = variables_nuevas, avisos = avisos, interpretacion = interpretacion)
}

# Palabras de dos o más caracteres y n-gramas formados con ellas.
terminos_texto <- function(texto, ngramas) {
  lapply(palabras_de(texto), function(t) {
    t <- t[nchar(t) >= 2]
    out <- character(0)
    for (n in seq(ngramas[1], ngramas[length(ngramas)])) {
      if (length(t) < n) next
      out <- c(out, if (n == 1) t else do.call(paste, lapply(seq_len(n), function(j) t[j:(length(t) - n + j)])))
    }
    out
  })
}

# Pliegues estratificados en el orden de los datos, como StratifiedKFold de
# scikit-learn sin barajar: las clases se numeran por orden de aparición y
# los casos de cada clase se reparten en bloques consecutivos.
pliegues_estratificados <- function(y, k) {
  clase <- match(y, unique(y))
  orden <- sort(clase)
  asignacion <- t(vapply(seq_len(k), function(i) tabulate(orden[seq(i, length(orden), by = k)], max(clase)),
                         numeric(max(clase))))
  if (max(clase) == 1) asignacion <- matrix(asignacion, ncol = 1)
  pliegue <- integer(length(y))
  for (cl in seq_len(max(clase))) pliegue[clase == cl] <- rep(seq_len(k), asignacion[, cl])
  pliegue
}

# Matriz TF-IDF dispersa (i, j, v): idf suavizado ln((1 + n) / (1 + df)) + 1,
# tf sublineal 1 + ln(tf) y filas de norma 1.
matriz_tfidf <- function(terminos, vocabulario, idf, sublineal) {
  doc <- rep(seq_along(terminos), lengths(terminos))
  j <- match(unlist(terminos), vocabulario)
  ok <- !is.na(j)
  clave <- (doc[ok] - 1) * length(vocabulario) + j[ok]
  r <- rle(sort(clave, method = "radix"))
  i <- (r$values - 1) %/% length(vocabulario) + 1
  jj <- (r$values - 1) %% length(vocabulario) + 1
  tf <- if (sublineal) 1 + log(r$lengths) else r$lengths
  v <- tf * idf[jj]
  norma <- sqrt(tapply(v^2, i, sum))
  v <- as.vector(v / norma[as.character(i)])
  list(i = i, j = jj, v = v, n = length(terminos), p = length(vocabulario))
}

x_por <- function(X, W) {
  S <- matrix(0, X$n, ncol(W))
  if (length(X$v) == 0) return(S)
  r <- rowsum(X$v * W[X$j, , drop = FALSE], X$i)
  S[as.integer(rownames(r)), ] <- r
  S
}

xt_por <- function(X, R) {
  G <- matrix(0, X$p, ncol(R))
  if (length(X$v) == 0) return(G)
  r <- rowsum(X$v * R[X$i, , drop = FALSE], X$j)
  G[as.integer(rownames(r)), ] <- r
  G
}

# Regresión logística con penalización L2 sobre los coeficientes (no sobre
# las constantes): minimiza C * pérdida logarítmica + ||W||² / 2, como
# LogisticRegression de scikit-learn. Con dos clases, un solo vector; con más,
# la multinomial con un vector por clase.
ajustar_clasificador <- function(terminos, y, op) {
  df <- table(unlist(lapply(terminos, unique)))
  vocabulario <- sort(names(df)[df >= op$minimo_documentos], method = "radix")
  n <- length(terminos)
  idf <- unname(log((1 + n) / (1 + as.vector(df[vocabulario]))) + 1)
  X <- matriz_tfidf(terminos, vocabulario, idf, op$sublineal)
  clases <- sort(unique(y), method = "radix")
  K <- if (length(clases) == 2) 1L else length(clases)
  p <- length(vocabulario)
  Y <- if (K == 1) matrix(as.numeric(y == clases[2]), ncol = 1) else
    sapply(clases, function(cl) as.numeric(y == cl))
  C <- op$c
  separar <- function(th) list(W = matrix(th[seq_len(p * K)], p, K), b = th[p * K + seq_len(K)])
  valor_y_gradiente <- function(th) {
    pr <- separar(th)
    S <- x_por(X, pr$W) + rep(pr$b, each = n)
    if (K == 1) {
      s <- S[, 1]
      perdida <- sum(pmax(s, 0) + log1p(exp(-abs(s))) - Y[, 1] * s)
      R <- matrix(stats::plogis(s) - Y[, 1], ncol = 1)
    } else {
      m <- apply(S, 1, max)
      E <- exp(S - m)
      lse <- m + log(rowSums(E))
      perdida <- sum(lse - rowSums(S * Y))
      R <- E / rowSums(E) - Y
    }
    gW <- C * xt_por(X, R) + pr$W
    list(valor = C * perdida + 0.5 * sum(pr$W^2), gradiente = c(gW, C * colSums(R)))
  }
  cache <- new.env()
  f <- function(th) { cache$vg <- valor_y_gradiente(th); cache$th <- th; cache$vg$valor }
  g <- function(th) { if (!identical(cache$th, th)) f(th); cache$vg$gradiente }
  ajuste <- stats::optim(rep(0, p * K + K), f, g, method = "L-BFGS-B",
                         control = list(maxit = op$iteraciones, factr = 10, pgtol = 0, lmm = 10))
  pr <- separar(ajuste$par)
  list(vocabulario = vocabulario, idf = idf, sublineal = op$sublineal, ngramas = op$ngramas, clases = clases,
       W = pr$W, b = pr$b, convergio = ajuste$convergence == 0)
}

predecir_clasificador <- function(modelo, terminos) {
  X <- matriz_tfidf(terminos, modelo$vocabulario, modelo$idf, modelo$sublineal)
  S <- x_por(X, modelo$W) + rep(modelo$b, each = length(terminos))
  if (ncol(S) == 1) {
    clase <- ifelse(S[, 1] > 0, modelo$clases[2], modelo$clases[1])
  } else {
    clase <- modelo$clases[max.col(S, ties.method = "first")]
  }
  list(clase = clase, puntajes = S)
}

# Los términos con más peso hacia cada clase (con dos clases, los de mayor y
# menor peso).
terminos_principales <- function(modelo, cuantos) {
  W <- modelo$W
  if (ncol(W) == 1) W <- cbind(-W, W)
  do.call(rbind, lapply(seq_along(modelo$clases), function(k) {
    o <- utils::head(order(-W[, k], modelo$vocabulario), cuantos)
    data.frame(clase = modelo$clases[k], orden = seq_along(o), termino = modelo$vocabulario[o], peso = W[o, k],
               stringsAsFactors = FALSE)
  }))
}
