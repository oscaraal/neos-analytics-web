# Contrato entre la interfaz y el motor.
#
# Entra una petición (lista o texto JSON) y sale un resultado. Ningún error de
# R llega como mensaje de R: se captura y se devuelve como clave.

VERSION_CONTRATO <- "1.0"
VERSION_MOTOR <- "1.2.0"

tecnicas_disponibles <- function() {
  list(
    kmedias = tecnica_kmedias,
    jerarquico = tecnica_jerarquico,
    fiabilidad = tecnica_fiabilidad,
    factorial = tecnica_factorial,
    frecuencias = tecnica_frecuencias,
    descriptivos = tecnica_descriptivos,
    prueba_t = tecnica_prueba_t,
    ji_cuadrada = tecnica_ji_cuadrada,
    correlacion = tecnica_correlacion,
    anova = tecnica_anova,
    faltantes = tecnica_faltantes,
    extremos = tecnica_extremos,
    normalidad = tecnica_normalidad,
    homocedasticidad = tecnica_homocedasticidad,
    regresion = tecnica_regresion,
    logistica = tecnica_logistica,
    discriminante = tecnica_discriminante,
    correspondencias = tecnica_correspondencias,
    mds = tecnica_mds,
    autocorrelacion = tecnica_autocorrelacion,
    pronostico = tecnica_pronostico,
    pls = tecnica_pls,
    sem = tecnica_sem,
    valor_vida = tecnica_valor_vida,
    texto_frecuencias = tecnica_texto_frecuencias,
    texto_tono = tecnica_texto_tono,
    texto_clasificador = tecnica_texto_clasificador,
    respuesta_multiple = tecnica_respuesta_multiple,
    dispersion = tecnica_dispersion,
    tamano_muestra = tecnica_tamano_muestra,
    proporcion = tecnica_proporcion,
    comparar_agrupaciones = tecnica_comparar_agrupaciones,
    cumplidores = tecnica_cumplidores
  )
}

#' Ejecuta una petición de análisis.
#' @param peticion Lista o texto JSON con contrato, tecnica, datos, variables,
#'   faltantes y opciones.
#' @return Lista con el resultado en la forma del contrato.
ejecutar <- function(peticion) {
  tecnica <- NULL
  resultado <- tryCatch(
    {
      p <- if (is.character(peticion)) {
        jsonlite::fromJSON(peticion, simplifyVector = FALSE)
      } else {
        peticion
      }
      tecnica <- p$tecnica
      validar_peticion(p)
      funcion <- tecnicas_disponibles()[[p$tecnica]]
      .neos$base_activa <- p$datos
      # Filtros que se contradicen dejan la base sin casos: se dice eso y no lo
      # que cada técnica notaría primero.
      if (!is.null(p$datos) && !is.null(filtro_de(p$datos)) && !any(filtro_de(p$datos))) {
        detener("datos.filtro_sin_casos", total = length(filtro_de(p$datos)))
      }
      salida <- funcion(p)
      # Con un filtro puesto, el resultado dice cuántos casos de la base entraron.
      filtro <- if (is.null(p$datos)) NULL else filtro_de(p$datos)
      if (!is.null(filtro) && !all(filtro)) {
        salida$avisos <- c(list(aviso("datos.filtro_activo", incluidos = sum(filtro), total = length(filtro))),
                           salida$avisos)
      }
      c(list(contrato = VERSION_CONTRATO, tecnica = p$tecnica, estado = "ok"), salida)
    },
    neos_error = function(e) {
      list(contrato = VERSION_CONTRATO, tecnica = tecnica, estado = "error",
           avisos = list(list(clave = e$clave, valores = e$valores)))
    },
    error = function(e) {
      list(contrato = VERSION_CONTRATO, tecnica = tecnica, estado = "error",
           avisos = list(aviso("motor.error_interno", detalle = sub("[.[:space:]]+$", "", conditionMessage(e)))))
    }
  )
  resultado$versiones <- versiones()
  resultado
}

#' Igual que ejecutar(), pero recibe y devuelve texto JSON.
ejecutar_json <- function(peticion_json) {
  jsonlite::toJSON(ejecutar(peticion_json), auto_unbox = TRUE, digits = NA,
                   null = "null", na = "null")
}

#' Para la interfaz: corre una función de la sesión (cargar_datos,
#' describir_base, vista_datos, incorporar_variables, quitar_variables) y
#' devuelve JSON. Las que cambian la base devuelven la base descrita. Los
#' errores llegan como claves, igual que en ejecutar().
sesion_json <- function(funcion, ...) {
  permitidas <- c("cargar_datos", "describir_base", "vista_datos", "datos_cargados", "incorporar_variables",
                  "quitar_variables", "aplicar_pasos", "probar_expresion", "quitar_base", "exportar_base", "base_antes")
  salida <- tryCatch({
    if (!funcion %in% permitidas) detener("contrato.peticion_invalida")
    valor <- do.call(funcion, list(...))
    if (funcion %in% c("cargar_datos", "incorporar_variables", "quitar_variables")) {
      valor <- describir_base(list(...)[[1]])
    }
    list(estado = "ok", valor = valor)
  },
  neos_error = function(e) list(estado = "error", avisos = list(list(clave = e$clave, valores = e$valores))),
  error = function(e) list(estado = "error", avisos = list(aviso("motor.error_interno", detalle = sub("[.[:space:]]+$", "", conditionMessage(e))))))
  jsonlite::toJSON(salida, auto_unbox = TRUE, digits = NA, null = "null", na = "null")
}

validar_peticion <- function(p) {
  if (!is.list(p)) detener("contrato.peticion_invalida")
  if (!identical(p$contrato, VERSION_CONTRATO)) {
    detener("contrato.version_no_soportada", recibida = p$contrato %||% "", esperada = VERSION_CONTRATO)
  }
  if (is.null(p$tecnica) || is.null(tecnicas_disponibles()[[p$tecnica]])) {
    detener("contrato.tecnica_desconocida", tecnica = p$tecnica %||% "")
  }
  # El tamaño de muestra se calcula antes de tener datos.
  if (identical(p$tecnica, "tamano_muestra")) return(invisible(TRUE))
  if (is.null(p$datos)) detener("contrato.falta_campo", campo = "datos")
  if (is.null(p$variables)) detener("contrato.falta_campo", campo = "variables")
  invisible(TRUE)
}

versiones <- function() {
  paquetes <- c("jsonlite", "cluster", "psych", "GPArotation", "lavaan")
  instalados <- paquetes[vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
  list(
    contrato = VERSION_CONTRATO,
    motor = VERSION_MOTOR,
    R = paste(R.version$major, R.version$minor, sep = "."),
    plataforma = R.version$platform,
    paquetes = lapply(stats::setNames(instalados, instalados),
                      function(p) as.character(utils::packageVersion(p)))
  )
}
