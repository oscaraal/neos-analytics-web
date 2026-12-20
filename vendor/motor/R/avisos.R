# Avisos y errores del motor.
#
# El motor nunca devuelve frases. Devuelve claves (por ejemplo
# "datos.variable_no_existe") con sus valores, y la interfaz las cambia por
# frases del archivo de idioma, en español o en inglés.

`%||%` <- function(a, b) if (is.null(a)) b else a

# Un aviso que acompaña a un resultado.
aviso <- function(clave, ...) {
  list(clave = clave, valores = list(...))
}

# Un error que detiene el análisis y se explica al usuario con una clave.
neos_error <- function(clave, ...) {
  structure(
    class = c("neos_error", "error", "condition"),
    list(message = clave, call = NULL, clave = clave, valores = list(...))
  )
}

detener <- function(clave, ...) stop(neos_error(clave, ...))
