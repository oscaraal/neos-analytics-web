# Análisis clúster jerárquico.
#
# Devuelve el historial de las últimas uniones con su altura (la tabla de
# aglomeración de Hair et al., 2019), el criterio del salto para sugerir el
# número de grupos, la silueta de cada corte y los datos para dibujar el
# dendrograma truncado. Si se piden grupos, los forma, los describe y, como
# recomienda Hair, los compara con k medias con el mismo número de grupos.
#
# Con el método de Ward la altura es la de hclust(method = "ward.D2"), la misma
# que linkage(method = "ward") de scipy.

METODOS_JERARQUICO <- c(ward = "ward.D2", promedio = "average", completo = "complete",
                        simple = "single")

tecnica_jerarquico <- function(p) {
  op <- combinar_opciones("jerarquico", p$opciones)
  metodo <- elegir(METODOS_JERARQUICO, op$metodo, "metodo")
  prep <- preparar_casos(p$datos, p$variables, p$faltantes %||% "lista")
  x <- as.matrix(prep$datos)
  n <- nrow(x)
  z <- estandarizar(x, op$estandarizar)
  ultimas <- as.integer(min(op$ultimas, n - 1))
  if (ultimas < 2) detener("jerarquico.pocos_casos", casos = n)

  d <- stats::dist(z)
  hc <- stats::hclust(d, method = metodo)
  alturas <- hc$height

  # Las últimas uniones. La unión i deja n - i grupos.
  pasos <- seq.int(n - ultimas, n - 1)
  aglomeracion <- data.frame(
    paso = pasos,
    grupos_antes = n - pasos + 1L,
    grupos_despues = n - pasos,
    altura = alturas[pasos],
    razon = alturas[pasos] / alturas[pasos - 1]
  )

  # Criterio del salto: la unión con la mayor razón frente a la anterior. Los
  # grupos sugeridos son los que había antes de esa unión.
  fila_salto <- which.max(aglomeracion$razon)
  sugerido_salto <- aglomeracion$grupos_antes[fila_salto]

  # Silueta de cada corte, de 2 grupos al número de uniones revisadas.
  cortes <- seq.int(2L, ultimas)
  sil <- vapply(cortes, function(k) silueta_media(stats::cutree(hc, k), d, op$silueta), numeric(1))
  siluetas <- data.frame(grupos = cortes, silueta = sil)
  sugerido_sil <- if (all(is.na(sil))) NA_integer_ else cortes[which.max(sil)]

  criterios <- data.frame(
    criterio = c("salto", "silueta"),
    regla = c("mayor_razon_entre_alturas", "maxima"),
    grupos_sugeridos = c(sugerido_salto, sugerido_sil)
  )

  avisos <- list()
  if (!is.na(sugerido_sil) && sugerido_sil == sugerido_salto) {
    avisos <- c(avisos, list(aviso("jerarquico.criterios_coinciden", grupos = sugerido_salto)))
  } else {
    avisos <- c(avisos, list(aviso("jerarquico.criterios_discrepan", salto = sugerido_salto,
                                   silueta = sugerido_sil)))
  }

  tablas <- list(
    tabla("aglomeracion", aglomeracion),
    tabla("siluetas", siluetas),
    tabla("criterios", criterios),
    tabla("dendrograma", dendrograma_truncado(hc, min(30L, n)))
  )
  graficos <- list(
    grafico("dendrograma", "dendrograma", "dendrograma", x = "hoja", y = "altura"),
    grafico("alturas", "linea", "aglomeracion", x = "grupos_despues", y = "altura")
  )
  salida <- list(casos = prep$casos, opciones = op)

  interpretacion <- list(aviso("jerarquico.salto", grupos = sugerido_salto,
                               antes = aglomeracion$altura[fila_salto - 1],
                               despues = aglomeracion$altura[fila_salto]))

  if (!is.null(op$grupos)) {
    k <- as.integer(op$grupos)
    if (k < 2 || k >= n) detener("jerarquico.grupos_invalidos", grupos = k, casos = n)
    grupo <- renumerar_por_tamano(stats::cutree(hc, k))
    perfil <- perfil_grupos(x, z, grupo)
    sil_k <- silueta_media(grupo, d, op$silueta)
    resumen <- data.frame(medida = c("casos", "variables", "grupos", "silueta"),
                          valor = c(n, ncol(x), k, sil_k))
    tablas <- c(tablas, list(
      tabla("resumen", resumen),
      tabla("tamanos", perfil$tamanos),
      tabla("centros_estandarizados", perfil$centros, de_datos = 1 + seq_len(ncol(x))),
      tabla("medias", perfil$medias, de_datos = 1 + seq_len(ncol(x)))
    ))
    graficos <- c(graficos, list(
      grafico("perfiles", "perfil", "centros_estandarizados", x = "grupo", y = I(colnames(x)))
    ))
    salida$variables_nuevas <- list(list(nombre = "grupo_jerarquico", filas = prep$filas,
                                         valores = as.character(grupo)))  # categoría, no número
    interpretacion <- c(interpretacion, interpretar_perfiles(perfil, n))

    if (isTRUE(op$comparar_kmedias)) {
      ok <- opciones_por_defecto("kmedias")
      set.seed(ok$semilla)
      km <- stats::kmeans(z, centers = k, nstart = ok$inicios, iter.max = ok$iteraciones,
                          algorithm = ok$algoritmo)
      acuerdo <- rand_ajustado(grupo, km$cluster)
      tablas <- c(tablas, list(tabla("comparacion_kmedias", data.frame(
        medida = c("rand_ajustado", "silueta_kmedias"),
        valor = c(acuerdo, silueta_media(km$cluster, d, op$silueta))
      ))))
      # Por tramos (Steinley, 2004): .65 o más es un acuerdo aceptable.
      clave <- if (is.na(acuerdo)) NULL else if (acuerdo >= 0.65) "jerarquico.acuerdo_kmedias" else
        if (acuerdo >= 0.3) "jerarquico.acuerdo_kmedias_parcial" else "jerarquico.acuerdo_kmedias_bajo"
      if (!is.null(clave)) avisos <- c(avisos, list(aviso(clave, rand_ajustado = acuerdo)))
    }
  }

  c(salida, list(tablas = tablas, graficos = graficos, avisos = avisos,
                 interpretacion = interpretacion))
}

# Las últimas uniones del árbol, para dibujar el dendrograma con "hojas" grupos
# al pie, como truncate_mode = "lastp" de scipy. Una hoja es un grupo que ya
# existía antes de esas uniones; "izquierda" y "derecha" son "h<n>" (hoja) o
# "u<n>" (unión de esta misma tabla).
dendrograma_truncado <- function(hc, hojas) {
  n <- length(hc$order)
  m <- hc$merge
  primero <- n - hojas + 1L          # primera unión que se dibuja
  tam <- integer(n - 1)
  for (i in seq_len(n - 1)) {
    tam[i] <- sum(vapply(m[i, ], function(j) if (j < 0) 1L else tam[j], integer(1)))
  }
  hoja_id <- integer(0)
  etiqueta <- function(j) {
    if (j > 0 && j >= primero) return(paste0("u", j - primero + 1L))
    clave <- as.character(j)
    if (is.na(hoja_id[clave])) hoja_id[clave] <<- length(hoja_id) + 1L
    paste0("h", hoja_id[clave])
  }
  tamano <- function(j) if (j < 0) 1L else tam[j]
  filas <- seq.int(primero, n - 1)
  data.frame(
    union = paste0("u", filas - primero + 1L),
    izquierda = vapply(m[filas, 1], etiqueta, character(1)),
    derecha = vapply(m[filas, 2], etiqueta, character(1)),
    tamano_izquierda = vapply(m[filas, 1], tamano, integer(1)),
    tamano_derecha = vapply(m[filas, 2], tamano, integer(1)),
    altura = hc$height[filas]
  )
}

# Índice de Rand ajustado de Hubert y Arabie (1985).
rand_ajustado <- function(a, b) {
  t <- table(a, b)
  comb <- function(x) sum(x * (x - 1) / 2)
  suma <- comb(t)
  fa <- comb(rowSums(t))
  fb <- comb(colSums(t))
  total <- comb(sum(t))
  esperado <- fa * fb / total
  (suma - esperado) / ((fa + fb) / 2 - esperado)
}
