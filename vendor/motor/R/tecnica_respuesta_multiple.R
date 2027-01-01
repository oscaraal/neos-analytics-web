# Frecuencias de respuesta múltiple (conjunto de dicotomías), como
# "Respuestas múltiples" de SPSS: cada variable es una opción que el
# encuestado marca o no (1/0, Sí/No). Da cuántas veces se marcó cada opción,
# su porcentaje sobre las respuestas y sobre los casos, el promedio de
# opciones marcadas por caso y cuántos casos no marcaron ninguna.
#
# A diferencia de SPSS, los casos que no marcaron ninguna opción cuentan en
# la base del porcentaje de casos (como los cuadernos del curso); con
# sin_marca_en_base = FALSE se excluyen, como SPSS.
#
# Opciones: valor (lo que cuenta como marcado; sin valor se detecta 1, Sí o
# Yes), grupo (porcentajes por grupo), orden ("frecuencia" o "base").

tecnica_respuesta_multiple <- function(p) {
  op <- combinar_opciones("respuesta_multiple", p$opciones)
  variables <- unlist(p$variables)
  if (length(variables) < 2) detener("multiple.pocas_variables")
  prep <- preparar_casos(p$datos, c(variables, op$grupo), p$faltantes %||% "lista", numericas = FALSE)
  d <- prep$datos
  valor <- op$valor %||% valor_marcado(d[variables])
  if (is.null(valor)) detener("multiple.valor_no_detectado", variables = variables)
  marcas <- vapply(variables, function(v) mismo_texto(d[[v]], valor), logical(nrow(d)))
  if (nrow(d) == 1) marcas <- matrix(marcas, nrow = 1, dimnames = list(NULL, variables))
  if (!any(marcas)) detener("multiple.nada_marcado", valor = valor)
  por_caso <- rowSums(marcas)
  base <- if (isTRUE(op$sin_marca_en_base)) rep(TRUE, nrow(d)) else por_caso > 0

  conteo <- function(filas) {
    n <- colSums(marcas[filas, , drop = FALSE])
    list(n = n, respuestas = sum(n), casos = sum(base[filas]))
  }
  todo <- conteo(rep(TRUE, nrow(d)))
  orden <- if (op$orden == "frecuencia") order(-todo$n, seq_along(variables)) else seq_along(variables)
  respuestas <- data.frame(opcion = variables, respuestas = unname(todo$n),
                           porcentaje_respuestas = unname(todo$n) / todo$respuestas,
                           porcentaje_casos = unname(todo$n) / todo$casos, row.names = NULL)[orden, ]
  ninguna <- sum(por_caso == 0)
  resumen <- data.frame(
    medida = c("casos", "casos_sin_marca", "porcentaje_sin_marca", "respuestas", "promedio_marcadas"),
    valor = c(nrow(d), ninguna, ninguna / nrow(d), todo$respuestas, todo$respuestas / todo$casos))
  tablas <- list(tabla("respuestas", respuestas), tabla("resumen", resumen))

  if (!is.null(op$grupo)) {
    g <- d[[op$grupo]]
    niveles <- niveles_variable(g, op$grupo, p$datos)
    por_grupo <- lapply(niveles, function(l) conteo(!is.na(g) & g == l))
    pct <- vapply(por_grupo, function(cg) cg$n / max(cg$casos, 1), numeric(length(variables)))
    if (length(variables) == 1) pct <- matrix(pct, nrow = 1)
    etiquetas <- etiquetas_valores(niveles, op$grupo, p$datos)
    grupos <- data.frame(opcion = variables, pct, check.names = FALSE, row.names = NULL)[orden, ]
    names(grupos) <- c("opcion", etiquetas)
    casos_g <- data.frame(grupo = etiquetas, casos = vapply(por_grupo, `[[`, 0, "casos"),
                          promedio_marcadas = vapply(por_grupo, function(cg) cg$respuestas / max(cg$casos, 1), 0),
                          row.names = NULL)
    tablas <- c(tablas, list(tabla("por_grupo", grupos, de_datos = seq_along(grupos)[-1]), tabla("casos_por_grupo", casos_g)))
  }

  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  if (is.null(op$valor)) avisos <- c(avisos, list(aviso("multiple.valor_detectado", valor = valor)))
  mas <- respuestas[1, ]
  interpretacion <- list(aviso("multiple.resumen", opcion = mas$opcion, porcentaje = mas$porcentaje_casos,
                               promedio = todo$respuestas / todo$casos, ninguna = ninguna / nrow(d)))
  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("barras_multiple", "barras", "respuestas", x = "opcion", y = "porcentaje_casos")),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

# Qué valor cuenta como marcado si no se dice: 1 en variables 0/1, o Sí/Si/Yes
# en variables de texto. NULL si no se reconoce.
valor_marcado <- function(d) {
  valores <- unique(unlist(lapply(d, function(x) as.character(x[!is.na(x)]))))
  if (length(valores) == 0) return(NULL)
  if (all(valores %in% c("0", "1"))) return("1")
  if (all(valores %in% c("TRUE", "FALSE"))) return("TRUE")
  for (s in c("S\u00ed", "Si", "S\u00cd", "SI", "s\u00ed", "si", "Yes", "yes", "YES")) {
    if (any(vapply(valores, function(v) identical(enc2utf8(v), s), logical(1)))) return(s)
  }
  NULL
}
