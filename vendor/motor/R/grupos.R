# Piezas comunes de las técnicas que forman grupos (k medias y jerárquico).

estandarizar <- function(x, como) {
  switch(
    como,
    de_muestral = {
      de <- apply(x, 2, stats::sd)
      if (any(de == 0)) detener("grupos.variable_constante", variables = colnames(x)[de == 0])
      scale(x, center = TRUE, scale = de)
    },
    ninguna = x,
    detener("contrato.valor_invalido", opcion = "estandarizar", valor = como)
  )
}

# Silueta promedio de Rousseeuw (1987). NA si se apagó o hay un solo grupo.
silueta_media <- function(grupo, d, activa = TRUE) {
  if (!isTRUE(activa) || length(unique(grupo)) < 2) return(NA_real_)
  if (!requireNamespace("cluster", quietly = TRUE)) return(NA_real_)
  mean(cluster::silhouette(as.integer(grupo), d)[, 3])
}

# Numera los grupos del más grande al más chico; en empate, por la etiqueta
# original. Así la numeración no depende de la plataforma.
renumerar_por_tamano <- function(grupo) {
  tam <- tabulate(grupo)
  orden <- order(-tam, seq_along(tam))
  nuevo <- integer(length(orden))
  nuevo[orden] <- seq_along(orden)
  nuevo[grupo]
}

perfil_grupos <- function(x, z, grupo) {
  k <- max(grupo)
  n <- nrow(x)
  tam <- tabulate(grupo, k)
  media_por <- function(m) {
    r <- t(vapply(seq_len(k), function(g) colMeans(m[grupo == g, , drop = FALSE]),
                  numeric(ncol(m))))
    if (ncol(m) == 1) r <- t(r)
    colnames(r) <- colnames(x)
    r
  }
  list(
    tamanos = data.frame(grupo = seq_len(k), casos = tam, proporcion = tam / n),
    centros = data.frame(grupo = seq_len(k), media_por(z), check.names = FALSE),
    medias = data.frame(grupo = seq_len(k), media_por(x), check.names = FALSE),
    centros_matriz = media_por(z)
  )
}

interpretar_perfiles <- function(perfil, n) {
  k <- nrow(perfil$tamanos)
  tam <- perfil$tamanos$casos
  cz <- perfil$centros_matriz
  salida <- list(aviso("grupos.segmentos", grupos = k,
                       mayor = max(tam) / n, menor = min(tam) / n))
  for (g in seq_len(k)) {
    altas <- colnames(cz)[cz[g, ] >= 0.5]
    bajas <- colnames(cz)[cz[g, ] <= -0.5]
    # Sin variables de un lado la frase cambia ("solo por encima", "cerca
    # del promedio en todo") para no dejar una lista vacía.
    # Si ese lado abarca todas las variables, no hay "lo demás" que nombrar.
    todas <- ncol(cz)
    clave <- if (length(altas) && length(bajas)) "grupos.perfil" else
      if (length(altas)) (if (length(altas) == todas) "grupos.perfil_solo_altas_unica" else "grupos.perfil_solo_altas") else
      if (length(bajas)) (if (length(bajas) == todas) "grupos.perfil_solo_bajas_unica" else "grupos.perfil_solo_bajas") else
      "grupos.perfil_promedio"
    salida <- c(salida, list(aviso(clave, grupo = g, casos = tam[g], altas = I(altas), bajas = I(bajas))))
  }
  salida
}
