# Análisis clúster por k medias.
#
# Una sola corrida devuelve el codo desde un grupo con su tabla, los grupos
# elegidos y qué dice cada criterio sobre el número de grupos (evidencia de
# JASP, tropiezos 1 a 4). AIC y BIC con las fórmulas de JASP:
#   AIC = SCD + 2 k p        BIC = SCD + ln(n) k p
# donde SCD es la suma de cuadrados dentro de los grupos.

tecnica_kmedias <- function(p) {
  op <- combinar_opciones("kmedias", p$opciones)
  k <- op$grupos
  if (is.null(k)) detener("kmedias.faltan_grupos")
  k <- as.integer(k)
  prep <- preparar_casos(p$datos, p$variables, p$faltantes %||% "lista")
  x <- as.matrix(prep$datos)
  n <- nrow(x)
  pv <- ncol(x)
  if (k < 1 || k >= n) detener("kmedias.grupos_invalidos", grupos = k, casos = n)
  distintos <- nrow(unique(x))
  if (k > distintos) detener("kmedias.pocos_distintos", grupos = k, distintos = distintos)

  z <- estandarizar(x, op$estandarizar)
  d <- if (isTRUE(op$silueta)) stats::dist(z) else NULL

  correr <- function(g) {
    set.seed(op$semilla)
    if (g == 1) {
      centro <- matrix(colMeans(z), nrow = 1)
      scd <- sum(sweep(z, 2, centro)^2)
      return(list(cluster = rep(1L, n), tot.withinss = scd, totss = scd,
                  size = n, centers = centro, ifault = 0L))
    }
    stats::kmeans(z, centers = g, nstart = op$inicios, iter.max = op$iteraciones,
                  algorithm = op$algoritmo)
  }
  silueta <- function(grupo) silueta_media(grupo, d, op$silueta)

  # Codo: de "desde" a "hasta", ampliado si los grupos pedidos caen fuera y
  # recortado a n - 1 grupos cuando hay pocos casos, y al número de
  # combinaciones distintas de valores (kmeans no forma más grupos que eso).
  hasta <- min(max(op$codo$hasta, k), n - 1, distintos)
  rango <- seq.int(min(op$codo$desde, k), hasta)
  avisos_codo <- if (hasta >= op$codo$hasta) list() else if (hasta == distintos && distintos < n - 1)
    list(aviso("kmedias.codo_recortado_distintos", hasta = hasta)) else
    list(aviso("kmedias.codo_recortado", hasta = hasta, casos = n))
  corridas <- lapply(rango, correr)
  scd <- vapply(corridas, function(m) m$tot.withinss, numeric(1))
  sct <- corridas[[1]]$totss
  sil <- vapply(corridas, function(m) silueta(m$cluster), numeric(1))
  codo <- data.frame(
    grupos = rango,
    scd = scd,
    r2 = 1 - scd / sct,
    aic = scd + 2 * rango * pv,
    bic = scd + log(n) * rango * pv,
    silueta = sil
  )
  # Estabilidad por mitades: en cada repetición se parte la base al azar en
  # dos mitades, se agrupa cada una y se compara, con el índice de Rand
  # ajustado, cómo asignan a la segunda mitad los centros de la primera y los
  # de la segunda (cuaderno 4 del curso; más de .65 es aceptable).
  if (op$estabilidad > 0) {
    codo$estabilidad <- vapply(rango, function(g) if (g < 2 || g > floor(n / 2) - 1) NA_real_ else
      estabilidad_mitades(z, g, op$estabilidad, op$semilla, min(op$inicios, 20L), op$iteraciones, op$algoritmo), numeric(1))
  }

  # Qué dice cada criterio.
  sugerido_codo <- NA_integer_
  if (length(rango) >= 3) {
    d2 <- diff(diff(scd))                 # cambio de pendiente en cada punto interior
    sugerido_codo <- rango[which.max(d2) + 1]
  }
  sugerido_bic <- rango[which.min(codo$bic)]
  sugerido_sil <- if (all(is.na(sil))) NA_integer_ else rango[which.max(sil)]
  criterios <- data.frame(
    criterio = c("codo", "bic", "silueta"),
    regla = c("mayor_cambio_de_pendiente", "minimo", "maxima"),
    grupos_sugeridos = c(sugerido_codo, sugerido_bic, sugerido_sil)
  )

  # Grupos elegidos, numerados del más grande al más chico.
  km <- corridas[[match(k, rango)]]
  grupo <- renumerar_por_tamano(km$cluster)
  perfil <- perfil_grupos(x, z, grupo)

  fila_k <- codo[codo$grupos == k, ]
  resumen <- data.frame(
    medida = c("casos", "variables", "grupos", "r2", "aic", "bic", "silueta", "iteraciones"),
    valor = c(n, pv, k, fila_k$r2, fila_k$aic, fila_k$bic, fila_k$silueta,
              if (k == 1) 0 else km$iter)
  )
  if (op$estabilidad > 0) resumen <- rbind(resumen, data.frame(medida = "estabilidad", valor = fila_k$estabilidad))

  # Avisos.
  avisos <- avisos_codo
  sugeridos <- unique(stats::na.omit(criterios$grupos_sugeridos))
  if (length(sugeridos) == 1) {
    avisos <- c(avisos, list(aviso("kmedias.criterios_coinciden", grupos = sugeridos)))
  } else {
    avisos <- c(avisos, list(aviso("kmedias.criterios_discrepan", codo = sugerido_codo,
                                   bic = sugerido_bic, silueta = sugerido_sil)))
  }
  if (sugerido_bic == max(rango)) {
    avisos <- c(avisos, list(aviso("kmedias.bic_en_limite", hasta = max(rango))))
  }
  if (op$estabilidad > 0 && k > 1 && !is.na(fila_k$estabilidad) && fila_k$estabilidad < op$umbral_estabilidad) {
    avisos <- c(avisos, list(aviso("kmedias.inestable", grupos = k, ari = fila_k$estabilidad,
                                   umbral = op$umbral_estabilidad)))
  }
  if (k > 1 && km$ifault != 0) {
    avisos <- c(avisos, list(aviso("kmedias.no_convergio", iteraciones = op$iteraciones)))
  }

  # Interpretación en términos de segmentos.
  interpretacion <- c(list(aviso("kmedias.ajuste", r2 = fila_k$r2)),
                      interpretar_perfiles(perfil, n))

  list(
    casos = prep$casos,
    opciones = op,
    tablas = list(
      tabla("resumen", resumen),
      tabla("codo", codo),
      tabla("criterios", criterios),
      tabla("tamanos", perfil$tamanos),
      tabla("centros_estandarizados", perfil$centros, de_datos = 1 + seq_len(ncol(x))),
      tabla("medias", perfil$medias, de_datos = 1 + seq_len(ncol(x)))
    ),
    graficos = list(
      grafico("codo", "linea", "codo", x = "grupos", y = "scd", marcar = k),
      grafico("silueta", "linea", "codo", x = "grupos", y = "silueta", marcar = k),
      grafico("perfiles", "perfil", "centros_estandarizados", x = "grupo", y = I(colnames(x)))
    ),
    variables_nuevas = list(
      # Como texto: el grupo es una categoría (en regresión entra con ficticias),
      # no un número.
      list(nombre = "grupo_kmedias", filas = prep$filas, valores = as.character(grupo))
    ),
    avisos = avisos,
    interpretacion = interpretacion
  )
}

# Índice de Rand ajustado (Hubert y Arabie, 1985).
rand_ajustado <- function(a, b) {
  t <- table(a, b)
  comb <- function(x) sum(x * (x - 1) / 2)
  n <- sum(t)
  indice <- comb(t); filas <- comb(rowSums(t)); cols <- comb(colSums(t))
  esperado <- filas * cols / (n * (n - 1) / 2)
  maximo <- (filas + cols) / 2
  if (maximo == esperado) return(1)
  (indice - esperado) / (maximo - esperado)
}

estabilidad_mitades <- function(z, g, repeticiones, semilla, inicios, iteraciones, algoritmo) {
  n <- nrow(z)
  vapply(seq_len(repeticiones), function(r) {
    set.seed(semilla + r)
    o <- sample.int(n); a <- o[seq_len(n %/% 2)]; b <- o[-seq_len(n %/% 2)]
    ka <- stats::kmeans(z[a, , drop = FALSE], centers = g, nstart = inicios, iter.max = iteraciones, algorithm = algoritmo)
    kb <- stats::kmeans(z[b, , drop = FALSE], centers = g, nstart = inicios, iter.max = iteraciones, algorithm = algoritmo)
    # Centro más cercano de la primera mitad para cada caso de la segunda.
    d2 <- vapply(seq_len(g), function(j) colSums((t(z[b, , drop = FALSE]) - ka$centers[j, ])^2), numeric(length(b)))
    if (length(b) == 1) d2 <- matrix(d2, nrow = 1)
    rand_ajustado(max.col(-d2, ties.method = "first"), kb$cluster)
  }, numeric(1)) |> mean()
}
