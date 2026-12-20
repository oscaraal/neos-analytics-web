# Datos de la sesión.
#
# Las bases se cargan una vez y las peticiones las nombran; los datos no
# viajan con cada análisis.

.neos <- new.env(parent = emptyenv())
.neos$datos <- list()

#' Carga una base en la sesión del motor.
#' @param nombre Nombre con el que las peticiones se refieren a la base.
#' @param ruta Ruta del archivo.
#' @param formato "csv", "xlsx" o "sav". Si falta, se toma de la extensión.
# Lee un CSV en UTF-8, con o sin BOM, sin depender del idioma del sistema:
# fileEncoding = "UTF-8-BOM" falla con acentos cuando la sesión de R corre en
# el idioma "C" (pasa en contenedores y puede pasar en Windows).
leer_csv <- function(ruta) {
  lineas <- readLines(ruta, encoding = "UTF-8", warn = FALSE)
  if (length(lineas) > 0) lineas[1] <- sub("^\ufeff", "", lineas[1])
  # Excel en configuración regional de coma decimal guarda el CSV con punto y
  # coma: si la primera línea tiene más ";" que ",", se lee así.
  cabecera <- if (length(lineas) > 0) lineas[1] else ""
  cuenta <- function(car) lengths(regmatches(cabecera, gregexpr(car, cabecera, fixed = TRUE)))
  punto_y_coma <- cuenta(";") > cuenta(",")
  # Una celda vacía es un valor ausente también en las variables de texto.
  utils::read.csv(text = lineas, encoding = "UTF-8", check.names = FALSE,
                  stringsAsFactors = FALSE, na.strings = c("", "NA"),
                  sep = if (punto_y_coma) ";" else ",", dec = if (punto_y_coma) "," else ".")
}

cargar_datos <- function(nombre, ruta, formato = NULL) {
  formato <- tolower(formato %||% tools::file_ext(ruta))
  if (!file.exists(ruta)) detener("datos.archivo_no_existe", ruta = basename(ruta))
  df <- switch(
    formato,
    csv = leer_csv(ruta),
    xlsx = ,
    xls = {
      if (!requireNamespace("readxl", quietly = TRUE)) detener("motor.paquete_falta", paquete = "readxl")
      readxl::read_excel(ruta)
    },
    sav = {
      if (!requireNamespace("haven", quietly = TRUE)) detener("motor.paquete_falta", paquete = "haven")
      haven::read_sav(ruta)
    },
    detener("datos.formato_no_soportado", formato = formato)
  )
  df <- as.data.frame(lapply(df, columna_simple), stringsAsFactors = FALSE, check.names = FALSE,
                      optional = TRUE)
  .neos$datos[[nombre]] <- df
  invisible(list(nombre = nombre, filas = nrow(df), columnas = ncol(df)))
}

# Cada columna queda como número o texto de R base. SPSS trae etiquetas de
# valor (haven_labelled) y Excel fechas: se guardan los códigos numéricos y
# las fechas como texto ISO. Las etiquetas de valor aún no se usan.
columna_simple <- function(x) {
  if (inherits(x, c("Date", "POSIXt"))) return(format(x))
  if (is.factor(x) || is.logical(x)) return(as.character(x))
  if (is.numeric(x)) return(as.vector(unclass(x)))
  as.vector(as.character(x))
}

#' Agrega a una base cargada las variables nuevas de un resultado (la
#' propensión de la logística, el grupo del clúster). Cada variable trae las
#' filas de la base a las que corresponde; las demás quedan como faltantes.
#' Si ya existe una variable con ese nombre, se reemplaza.
incorporar_variables <- function(nombre, variables_nuevas) {
  df <- obtener_datos(nombre)
  for (v in variables_nuevas) {
    # Desde JSON un faltante llega como null: se vuelve NA para no correr las filas.
    valores <- unlist(lapply(v$valores, function(x) if (is.null(x)) NA else x))
    columna <- if (is.numeric(valores)) rep(NA_real_, nrow(df)) else rep(NA_character_, nrow(df))
    columna[unlist(v$filas)] <- valores
    df[[v$nombre]] <- columna
  }
  .neos$datos[[nombre]] <- df
  invisible(list(nombre = nombre, filas = nrow(df), columnas = ncol(df)))
}

#' Quita de una base las variables que un análisis había agregado (cuando el
#' usuario apaga "guardar" o quita el análisis). Las que no existen se ignoran.
quitar_variables <- function(nombre, variables) {
  df <- obtener_datos(nombre)
  df <- df[setdiff(names(df), unlist(variables))]
  .neos$datos[[nombre]] <- df
  invisible(list(nombre = nombre, filas = nrow(df), columnas = ncol(df)))
}

#' Para la interfaz: las variables de una base con su tipo, sus valores
#' válidos y, si tiene pocas, sus categorías.
describir_base <- function(nombre, maximo_categorias = 50L) {
  df <- obtener_datos(nombre)
  variables <- lapply(names(df), function(v) {
    x <- df[[v]]
    validos <- x[!is.na(x)]
    distintos <- length(unique(validos))
    list(nombre = v, tipo = if (is.numeric(x)) "numerica" else "texto", validos = length(validos),
         ausentes = sum(is.na(x)), distintos = distintos,
         categorias = if (distintos <= maximo_categorias) as.character(sort(unique(validos))) else list())
  })
  list(nombre = nombre, filas = nrow(df), columnas = ncol(df), variables = variables)
}

#' Para la interfaz: un tramo de filas de la base, por columnas.
vista_datos <- function(nombre, desde = 1L, cuantas = 200L) {
  df <- obtener_datos(nombre)
  desde <- max(1L, as.integer(desde))
  hasta <- min(nrow(df), desde + as.integer(cuantas) - 1L)
  filas <- if (hasta >= desde) desde:hasta else integer(0)
  list(desde = desde, hasta = hasta, total = nrow(df),
       columnas = lapply(df[filas, , drop = FALSE], function(x) if (is.numeric(x)) x else as.character(x)))
}

#' Lista las bases cargadas con su número de filas y columnas.
datos_cargados <- function() {
  lapply(.neos$datos, function(d) list(filas = nrow(d), columnas = ncol(d)))
}

obtener_datos <- function(nombre) {
  if (is.null(nombre) || is.null(.neos$datos[[nombre]])) {
    detener("datos.base_no_cargada", base = nombre %||% "")
  }
  .neos$datos[[nombre]]
}

# Toma las variables pedidas, comprueba que existan y sean numéricas, y aplica
# el tratamiento de faltantes. Devuelve la matriz lista para el análisis y el
# registro de casos que exige el requerimiento 3.
preparar_casos <- function(nombre, variables, faltantes = "lista", numericas = TRUE) {
  df <- obtener_datos(nombre)
  variables <- unlist(variables)
  if (length(variables) == 0) detener("datos.sin_variables")
  faltan <- setdiff(variables, names(df))
  if (length(faltan) > 0) detener("datos.variable_no_existe", variables = faltan)
  x <- df[, variables, drop = FALSE]
  if (numericas) {
    no_num <- variables[!vapply(x, is.numeric, logical(1))]
    if (length(no_num) > 0) detener("datos.variable_no_numerica", variables = no_num)
  }
  total <- nrow(x)
  if (faltantes == "lista") {
    completos <- stats::complete.cases(x)
    x <- x[completos, , drop = FALSE]
  } else if (faltantes == "ninguno") {
    # Uso interno: la técnica trata los faltantes por su cuenta (FIML).
    completos <- rep(TRUE, nrow(x))
  } else {
    detener("datos.tratamiento_no_soportado", tratamiento = faltantes)
  }
  list(
    datos = x,
    filas = which(completos),
    casos = list(
      total = total,
      usados = nrow(x),
      excluidos = total - nrow(x),
      tratamiento = faltantes
    )
  )
}

# Para los análisis que miran una variable a la vez (frecuencias,
# descriptivos): cada variable usa todos sus casos válidos y el resultado dice
# cuántos fueron en cada una.
preparar_por_variable <- function(nombre, variables, numericas = TRUE) {
  df <- obtener_datos(nombre)
  variables <- unlist(variables)
  if (length(variables) == 0) detener("datos.sin_variables")
  faltan <- setdiff(variables, names(df))
  if (length(faltan) > 0) detener("datos.variable_no_existe", variables = faltan)
  x <- df[, variables, drop = FALSE]
  if (numericas) {
    no_num <- variables[!vapply(x, is.numeric, logical(1))]
    if (length(no_num) > 0) detener("datos.variable_no_numerica", variables = no_num)
  }
  validos <- vapply(x, function(v) sum(!is.na(v)), integer(1))
  list(
    datos = x,
    casos = list(
      total = nrow(x),
      usados = max(validos),
      excluidos = nrow(x) - max(validos),
      tratamiento = "por_variable",
      por_variable = as.list(validos)
    )
  )
}

# Compara textos por sus bytes: un valor con acento escrito en una sesión de
# R sin UTF-8 no se marca como UTF-8 y == no lo reconocería.
mismo_texto <- function(x, valor) {
  bytes <- function(s) charToRaw(if (Encoding(s) == "latin1") enc2utf8(s) else s)
  objetivo <- bytes(as.character(valor))
  vapply(as.character(x), function(s) !is.na(s) && identical(bytes(s), objetivo), logical(1), USE.NAMES = FALSE)
}
