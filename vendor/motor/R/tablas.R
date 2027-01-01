# Tablas y gráficos en la forma del contrato.
#
# Una tabla es {id, columnas, filas}; cada fila es una lista de valores en el
# orden de las columnas. Un gráfico no lleva datos propios: nombra la tabla que
# lo respalda (requerimiento 4) y la interfaz lo dibuja.

# de_datos: posiciones de las columnas que se llaman como una variable o una
# categoría de la base (las medias de "valor", el grupo "Media"); la interfaz
# las muestra tal cual, sin buscarlas en su diccionario.
tabla <- function(id, df, de_datos = NULL) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  filas <- lapply(seq_len(nrow(df)), function(i) {
    unname(lapply(df, function(col) {
      v <- col[[i]]
      if (length(v) == 1 && is.na(v)) NULL else v
    }))
  })
  c(list(id = id, columnas = names(df), filas = filas), if (length(de_datos)) list(de_datos = as.list(as.integer(de_datos))))
}

grafico <- function(id, tipo, tabla, x, y, ...) {
  c(list(id = id, tipo = tipo, tabla = tabla, x = x, y = y), list(...))
}
