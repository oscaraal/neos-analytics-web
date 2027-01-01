# Comparar dos agrupaciones ---------------------------------------------
#
# Qué tanto coinciden dos variables de grupo guardadas (K medias contra Ward,
# la solución completa contra la de una mitad): el índice de Rand ajustado
# (Hubert y Arabie, 1985; 1 = misma partición, cerca de 0 = como al azar), el
# índice de Rand sin ajustar y la tabla cruzada de las dos. No importa cómo se
# numeren los grupos en cada una.

tecnica_comparar_agrupaciones <- function(p) {
  op <- combinar_opciones("comparar_agrupaciones", p$opciones)
  v <- unlist(c(p$variables, op$segunda))
  if (length(v) != 2 || v[1] == v[2]) detener("agrupaciones.dos_variables")
  prep <- preparar_casos(p$datos, v, p$faltantes %||% "lista", numericas = FALSE)
  a <- as.character(prep$datos[[v[1]]]); b <- as.character(prep$datos[[v[2]]])
  n <- length(a)
  if (n < 2) detener("datos.sin_casos")
  tab <- table(a, b)
  pares <- function(x) sum(x * (x - 1) / 2)
  suma_celdas <- pares(tab); suma_a <- pares(rowSums(tab)); suma_b <- pares(colSums(tab)); total <- n * (n - 1) / 2
  esperado <- suma_a * suma_b / total
  maximo <- (suma_a + suma_b) / 2
  ari <- if (maximo == esperado) NA_real_ else (suma_celdas - esperado) / (maximo - esperado)
  rand <- (total + 2 * suma_celdas - suma_a - suma_b) / total
  medidas <- data.frame(medida = c("rand_ajustado", "rand", "grupos_primera", "grupos_segunda", "casos"),
                        valor = c(ari, rand, nrow(tab), ncol(tab), n))
  niveles_a <- as.character(niveles_variable(prep$datos[[v[1]]], v[1], p$datos))
  niveles_b <- as.character(niveles_variable(prep$datos[[v[2]]], v[2], p$datos))
  cruzada <- as.data.frame.matrix(tab[niveles_a, niveles_b, drop = FALSE])
  cruzada <- cbind(data.frame(grupo = niveles_a, stringsAsFactors = FALSE), cruzada)
  names(cruzada)[1] <- v[1]
  nivel <- if (is.na(ari)) "agrupaciones.sin_dato" else if (ari >= 0.9) "agrupaciones.casi_igual" else if (ari >= 0.65) "agrupaciones.alta" else
    if (ari >= 0.3) "agrupaciones.moderada" else "agrupaciones.baja"
  list(casos = prep$casos, opciones = op,
       tablas = list(tabla("coincidencia", medidas), tabla("cruzada", cruzada, de_datos = seq_along(cruzada))), graficos = list(),
       variables_nuevas = list(), avisos = list(),
       interpretacion = list(aviso(nivel, a = v[1], b = v[2], ari = ari)))
}
