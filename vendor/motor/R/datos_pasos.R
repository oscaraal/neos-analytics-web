# Manejo de datos: los pasos que el usuario aplica a la base antes de
# analizarla (filtrar casos, calcular y recodificar variables, unir bases,
# imputar faltantes, ordenar y etiquetar categorías).
#
# La base que se abrió queda intacta en .neos$originales. Cada vez que cambia
# la lista de pasos, la base se rehace desde el original aplicándolos en
# orden, igual que JASP rehace sus columnas calculadas; así un proyecto
# guardado da siempre la misma base y los análisis la misma cifra.
#
# El filtro no borra filas: marca cuáles entran a los análisis (las demás se
# ven en gris en la rejilla). obtener_datos() devuelve solo las que entran.

# ---------- Filtro y metadatos ----------

datos_completos <- function(nombre) {
  if (is.null(nombre) || is.null(.neos$datos[[nombre]])) {
    detener("datos.base_no_cargada", base = nombre %||% "")
  }
  .neos$datos[[nombre]]
}

filtro_de <- function(nombre) {
  f <- .neos$filtros[[nombre]]
  df <- .neos$datos[[nombre]]
  if (is.null(f) || is.null(df) || length(f) != nrow(df)) return(NULL)
  f
}

# Metadatos de una variable: orden de sus categorías y etiquetas de valor.
meta_variable <- function(nombre, variable) {
  m <- .neos$meta[[nombre %||% ""]]
  if (is.null(m)) return(NULL)
  m[[variable]]
}

#' Categorías de una variable en el orden que corresponde: el que el usuario
#' fijó, o el de los códigos (SPSS), o el orden natural (números de menor a
#' mayor, textos alfabéticos). Una categoría presente que no está en el orden
#' fijado va al final.
niveles_variable <- function(valores, variable = NULL, base = NULL) {
  presentes <- unique(valores[!is.na(valores)])
  m <- if (!is.null(variable)) meta_variable(base %||% base_activa(), variable) else NULL
  orden <- m$orden
  if (length(orden) == 0) return(orden_natural(presentes))
  orden <- if (is.numeric(presentes)) suppressWarnings(as.numeric(unlist(orden))) else as.character(unlist(orden))
  fijados <- orden[orden %in% presentes]
  c(fijados, orden_natural(setdiff(presentes, fijados)))
}

# Orden natural de unos valores: números de menor a mayor; meses y días de la
# semana (en español o inglés, completos o abreviados) en orden de calendario;
# los demás textos, alfabéticos.
MESES_TEXTO <- list(
  c("ene", "enero", "jan", "january"), c("feb", "febrero", "february"), c("mar", "marzo", "march"),
  c("abr", "abril", "apr", "april"), c("may", "mayo"), c("jun", "junio", "june"), c("jul", "julio", "july"),
  c("ago", "agosto", "aug", "august"), c("sep", "sept", "set", "septiembre", "setiembre", "september"),
  c("oct", "octubre", "october"), c("nov", "noviembre", "november"), c("dic", "diciembre", "dec", "december"))
DIAS_TEXTO <- list(
  c("lun", "lunes", "mon", "monday"), c("mar", "martes", "tue", "tuesday"), c("mie", "mié", "miercoles", "miércoles", "wed", "wednesday"),
  c("jue", "jueves", "thu", "thursday"), c("vie", "viernes", "fri", "friday"), c("sab", "sáb", "sabado", "sábado", "sat", "saturday"),
  c("dom", "domingo", "sun", "sunday"))
orden_natural <- function(x) {
  if (!is.character(x) || length(x) < 2) return(sort(x))
  clave <- sub("\\.$", "", tolower(trimws(x)))
  for (lista in list(MESES_TEXTO, DIAS_TEXTO)) {
    pos <- vapply(clave, function(k) { i <- which(vapply(lista, function(n) k %in% n, logical(1))); if (length(i)) i[1] else NA_integer_ }, integer(1))
    if (!anyNA(pos)) return(x[order(pos)])
  }
  sort(x)
}

#' El texto con que se muestra cada valor: su etiqueta si la tiene.
etiquetas_valores <- function(valores, variable = NULL, base = NULL) {
  texto <- as.character(valores)
  m <- if (!is.null(variable)) meta_variable(base %||% base_activa(), variable) else NULL
  if (length(m$etiquetas) == 0) return(texto)
  codigos <- names(m$etiquetas)
  i <- match(texto, codigos)
  texto[!is.na(i)] <- unlist(m$etiquetas)[i[!is.na(i)]]
  texto
}

# La base del análisis en curso, para que las técnicas encuentren el orden y
# las etiquetas sin pasar el nombre por todas partes.
base_activa <- function() .neos$base_activa %||% ""

# ---------- Expresiones ----------
#
# Las fórmulas del usuario se leen con el lector de R, pero no se evalúan con
# eval(): se recorren y solo se permiten nombres de variables, constantes,
# operadores y las funciones de esta lista. Todo lo demás es un error con clave.

# Las funciones que usan estadísticos de la columna (estandarizar, cuantiles,
# duplicados) los sacan de los casos que pasan el filtro hasta ese paso, como
# si la base ya estuviera depurada: así se encadenan los pasos de una limpieza.
# En un filtro, una comparación con un dato faltante no se cumple (como en
# pandas y en el Seleccionar casos de SPSS con "si"): !(gasto > 5000) deja
# dentro a quien no tiene gasto. Para preguntar por un faltante: es_faltante().
funciones_expresion <- function(df, incluidos = rep(TRUE, nrow(df)), filtro = FALSE) {
  n <- nrow(df)
  dentro <- function(x) x[incluidos]
  cmp <- if (filtro) function(r) { r[is.na(r)] <- FALSE; r } else identity
  por_fila <- function(args, f) {
    m <- do.call(cbind, lapply(args, function(a) if (length(a) == 1) rep(a, n) else a))
    if (!is.numeric(m)) detener("pasos.no_numerica")
    apply(m, 1, f)
  }
  list(
    `+` = function(a, b) if (missing(b)) a else a + b,
    `-` = function(a, b) if (missing(b)) -a else a - b,
    `*` = `*`, `/` = `/`, `^` = `^`, `%%` = `%%`,
    `==` = function(a, b) cmp(comparar(a, b, `==`)), `!=` = function(a, b) cmp(comparar(a, b, `!=`)),
    `<` = function(a, b) cmp(a < b), `<=` = function(a, b) cmp(a <= b),
    `>` = function(a, b) cmp(a > b), `>=` = function(a, b) cmp(a >= b),
    `&` = `&`, `|` = `|`, `!` = `!`, `(` = function(a) a,
    `%in%` = function(a, b) !is.na(a) & as.character(a) %in% as.character(b),
    c = c,
    ln = log, log = function(x, base = exp(1)) log(x, base), log10 = log10, log1p = log1p, exp = exp,
    raiz = sqrt, sqrt = sqrt, abs = abs,
    redondear = function(x, decimales = 0) round(x, decimales), round = function(x, digits = 0) round(x, digits),
    media = function(...) por_fila(list(...), function(r) mean(r)),
    media_validos = function(...) por_fila(list(...), function(r) if (all(is.na(r))) NA_real_ else mean(r, na.rm = TRUE)),
    suma = function(...) por_fila(list(...), function(r) sum(r)),
    suma_validos = function(...) por_fila(list(...), function(r) if (all(is.na(r))) NA_real_ else sum(r, na.rm = TRUE)),
    minimo = function(...) por_fila(list(...), function(r) min(r)),
    maximo = function(...) por_fila(list(...), function(r) max(r)),
    de = function(...) por_fila(list(...), function(r) stats::sd(r)),
    contar_faltantes = function(...) {
      args <- lapply(list(...), function(a) if (length(a) == 1) rep(a, n) else a)
      rowSums(do.call(cbind, lapply(args, is.na)))
    },
    es_faltante = is.na,
    si = function(condicion, si_cumple, si_no) {
      r <- ifelse(condicion, si_cumple, si_no)
      if (length(r) == 1) rep(r, n) else r
    },
    estandarizar = function(x) (x - mean(dentro(x), na.rm = TRUE)) / stats::sd(dentro(x), na.rm = TRUE),
    centrar = function(x) x - mean(dentro(x), na.rm = TRUE),
    grupos_cuantil = function(x, grupos = 4) grupos_cuantil(x, grupos, incluidos),
    cuantil = function(x, p) stats::quantile(dentro(x), p, na.rm = TRUE, names = FALSE),
    ric = function(x) stats::IQR(dentro(x), na.rm = TRUE),
    media_columna = function(x) mean(dentro(x), na.rm = TRUE),
    de_columna = function(x) stats::sd(dentro(x), na.rm = TRUE),
    duplicado = function(...) {
      args <- list(...)
      clave <- if (length(args) == 0) df else as.data.frame(args)
      duplicados_dentro(clave, incluidos)
    },
    duplicado_excepto = function(...) {
      fuera <- unlist(lapply(as.list(substitute(list(...)))[-1], as.character))
      duplicados_dentro(df[setdiff(names(df), fuera)], incluidos)
    },
    # Contestó todo igual entre lo que sí contestó (los vacíos no cuentan, como
    # en la depuración de MKE5034: quien no compró en línea deja vacío ese
    # bloque). Hacen falta al menos dos respuestas.
    linea_recta = function(...) {
      m <- do.call(cbind, list(...))
      apply(m, 1, function(r) { r <- r[!is.na(r)]; length(r) >= 2 && length(unique(r)) == 1 })
    },
    fila = function() seq_len(n),
    rezago = function(x, k = 1) c(rep(NA, k), utils::head(x, -k)),
    diferencia = function(x, k = 1) x - c(rep(NA, k), utils::head(x, -k)),
    numero = function(x) suppressWarnings(as.numeric(x)),
    texto = function(x) as.character(x),
    # Fechas: aceptan texto año-mes-día, día/mes/año... La semana es la ISO
    # 8601 (empieza en lunes; la semana 1 tiene el primer jueves del año).
    anio = function(f) as.integer(format(como_fecha(f), "%Y")),
    mes = function(f) as.integer(format(como_fecha(f), "%m")),
    mes_nombre = function(f) { d <- como_fecha(f); ifelse(is.na(d), NA_character_, sprintf("%02d %s", as.integer(format(d, "%m")), MESES_CORTOS[as.integer(format(d, "%m"))])) },
    trimestre = function(f) (as.integer(format(como_fecha(f), "%m")) - 1L) %/% 3L + 1L,
    semana_del_anio = function(f) as.integer(format(como_fecha(f), "%V")),
    dia_semana = function(f) as.integer(format(como_fecha(f), "%u")),
    dia = function(f) as.integer(format(como_fecha(f), "%d")),
    dias_entre = function(desde, hasta) as.numeric(como_fecha(hasta) - como_fecha(desde))
  )
}

MESES_CORTOS <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")

como_fecha <- function(x) {
  d <- leer_fecha(x)
  if (is.null(d)) detener("pasos.no_es_fecha")
  d
}

# Igualdad entre texto y número sin sorpresas: "1" == 1.
comparar <- function(a, b, op) {
  if (is.character(a) || is.character(b)) op(as.character(a), as.character(b)) else op(a, b)
}

# Un caso es duplicado desde la segunda vez que aparece entre los incluidos.
duplicados_dentro <- function(clave, incluidos) {
  r <- rep(FALSE, nrow(clave))
  r[incluidos] <- duplicated(clave[incluidos, , drop = FALSE])
  r
}

# Grupos de igual tamaño según los cuantiles (1 = el más bajo), con los cortes
# de tipo 7 de R. Los empates en un corte quedan en el grupo de abajo.
grupos_cuantil <- function(x, grupos, incluidos = rep(TRUE, length(x))) {
  grupos <- as.integer(grupos)
  if (is.na(grupos) || grupos < 2) detener("pasos.grupos_invalidos")
  cortes <- unique(stats::quantile(x[incluidos], probs = seq(0, 1, length.out = grupos + 1), na.rm = TRUE, names = FALSE))
  as.integer(cut(x, cortes, include.lowest = TRUE, labels = FALSE))
}

evaluar_expresion <- function(df, texto, incluidos = rep(TRUE, nrow(df)), filtro = FALSE) {
  texto <- as.character(texto %||% "")
  if (!nzchar(trimws(texto))) detener("pasos.expresion_vacia")
  arbol <- tryCatch(parse(text = texto, keep.source = FALSE),
                    error = function(e) detener("pasos.expresion_invalida", expresion = texto))
  if (length(arbol) != 1) detener("pasos.expresion_invalida", expresion = texto)
  funciones <- funciones_expresion(df, incluidos, filtro)
  # P01:P22 dentro de una función son todas las variables de P01 a P22 en el
  # orden de la base.
  rango <- function(e) {
    if (!is.call(e) || !identical(e[[1]], as.name(":")) || !is.name(e[[2]]) || !is.name(e[[3]])) return(NULL)
    a <- match(as.character(e[[2]]), names(df)); b <- match(as.character(e[[3]]), names(df))
    if (is.na(a) || is.na(b)) detener("datos.variable_no_existe", variables = paste(as.character(e[[2]]), as.character(e[[3]]), sep = ":"))
    lapply(names(df)[a:b], as.name)
  }
  evaluar <- function(e) {
    if (is.name(e)) {
      nombre <- as.character(e)
      if (nombre %in% c("TRUE", "FALSE")) return(nombre == "TRUE")
      if (nombre == "NA") return(NA)
      if (!nombre %in% names(df)) detener("datos.variable_no_existe", variables = nombre)
      return(df[[nombre]])
    }
    if (is.numeric(e) || is.character(e) || is.logical(e)) return(e)
    if (is.call(e)) {
      f <- e[[1]]
      if (!is.name(f)) detener("pasos.expresion_invalida", expresion = texto)
      nombre <- as.character(f)
      if (is.null(funciones[[nombre]])) detener("pasos.funcion_desconocida", funcion = nombre)
      argumentos <- as.list(e)[-1]
      argumentos <- unlist(lapply(argumentos, function(a) rango(a) %||% list(a)), recursive = FALSE)
      # duplicado_excepto() recibe nombres, no valores.
      if (nombre == "duplicado_excepto") {
        faltan <- setdiff(vapply(argumentos, as.character, ""), names(df))
        if (length(faltan)) detener("datos.variable_no_existe", variables = faltan)
        return(do.call(funciones[[nombre]], argumentos))
      }
      valores <- lapply(argumentos, evaluar)
      names(valores) <- names(argumentos)
      return(tryCatch(do.call(funciones[[nombre]], valores),
                      neos_error = function(err) stop(err),
                      error = function(err) detener("pasos.expresion_fallo", expresion = texto,
                                                     detalle = sub("[.[:space:]]+$", "", conditionMessage(err)))))
    }
    detener("pasos.expresion_invalida", expresion = texto)
  }
  r <- evaluar(arbol[[1]])
  if (length(r) == 1) r <- rep(r, nrow(df))
  if (length(r) != nrow(df)) detener("pasos.expresion_invalida", expresion = texto)
  if (is.factor(r)) r <- as.character(r)
  r[is.nan(r) | (is.numeric(r) & is.infinite(r))] <- NA
  r
}

nombre_variable_valido <- function(nombre) {
  nombre <- trimws(as.character(nombre %||% ""))
  if (!nzchar(nombre)) detener("pasos.falta_nombre")
  nombre
}

# ---------- Pasos ----------

# Cambia los valores de una variable según las reglas {de, a, faltante}.
recodificar_valores <- function(x, reglas, resto, filtro) {
  de <- vapply(reglas, function(r) as.character(r$de %||% ""), character(1))
  # Un valor nuevo marcado como faltante, o escrito como NA, deja el dato
  # faltante (no la categoría de texto "NA").
  a <- lapply(reglas, function(r) {
    if (isTRUE(r$faltante)) return(NULL)
    if (is.character(r$a) && length(r$a) == 1 && toupper(trimws(r$a)) %in% c("NA", "<NA>")) return(NULL)
    r$a
  })
  texto_x <- as.character(x)
  nuevo <- as.list(if (identical(resto, "faltante")) rep(NA, length(x)) else x)
  cambiados <- 0L
  for (k in seq_along(de)) {
    i <- which(!is.na(texto_x) & mismo_texto(texto_x, de[k]))
    if (length(i) == 0) next
    valor <- a[[k]]
    vacio <- is.null(valor) || (is.character(valor) && !nzchar(trimws(valor)))
    for (j in i) nuevo[[j]] <- if (vacio) NA else valor
    # Se cuentan solo los casos que pasan los filtros (los que se analizan).
    cambiados <- cambiados + sum(filtro[i])
  }
  plano <- unlist(lapply(nuevo, function(v) if (is.null(v) || (length(v) == 1 && is.na(v))) NA else as.character(v)))
  numeros <- suppressWarnings(as.numeric(plano))
  list(valores = if (all(is.na(plano) | !is.na(numeros))) numeros else plano, cambiados = cambiados)
}

aplicar_paso <- function(nombre, paso) {
  df <- .neos$datos[[nombre]]
  filtro <- filtro_de(nombre) %||% rep(TRUE, nrow(df))
  tipo <- paso$tipo %||% ""
  resumen <- list()
  if (tipo == "filtro") {
    cumple <- evaluar_expresion(df, paso$expresion, filtro, filtro = TRUE)
    if (!is.logical(cumple)) detener("pasos.filtro_no_logico")
    cumple[is.na(cumple)] <- FALSE
    nuevo <- filtro & cumple
    .neos$filtros[[nombre]] <- nuevo
    resumen <- list(antes = sum(filtro), despues = sum(nuevo), total = nrow(df))
  } else if (tipo == "calcular") {
    destino <- nombre_variable_valido(paso$nombre)
    valores <- evaluar_expresion(df, paso$expresion, filtro)
    if (is.logical(valores)) valores <- as.numeric(valores)
    df[[destino]] <- valores
    # Como en Recodificar, se cuentan solo los casos que pasan los filtros.
    resumen <- list(variable = destino, validos = sum(!is.na(valores) & filtro), ausentes = sum(is.na(valores) & filtro))
  } else if (tipo == "recodificar") {
    # Una variable, con el nombre de destino escrito, o varias con las mismas
    # reglas: cada una se guarda con su nombre más el sufijo (sin sufijo, se
    # reemplaza).
    varias <- unlist(paso$variables)
    origenes <- if (length(varias) > 0) unique(varias) else paso$variable %||% detener("pasos.falta_variable")
    faltan <- setdiff(origenes, names(df))
    if (length(faltan) > 0) detener("datos.variable_no_existe", variables = faltan)
    destinos <- if (length(varias) > 0) paste0(origenes, trimws(paso$sufijo %||% "_r")) else paso$nombre %||% origenes
    destinos <- vapply(destinos, nombre_variable_valido, character(1), USE.NAMES = FALSE)
    cambiados <- 0L
    for (i in seq_along(origenes)) {
      r <- recodificar_valores(df[[origenes[i]]], paso$reglas %||% list(), paso$resto %||% "igual", filtro)
      df[[destinos[i]]] <- r$valores
      cambiados <- cambiados + r$cambiados
    }
    resumen <- list(variable = if (length(destinos) == 1) destinos else as.list(destinos), cambiados = cambiados)
  } else if (tipo == "imputar") {
    variables <- unlist(paso$variables)
    if (length(variables) == 0) detener("datos.sin_variables")
    faltan <- setdiff(variables, names(df))
    if (length(faltan) > 0) detener("datos.variable_no_existe", variables = faltan)
    metodo <- paso$metodo %||% "mediana"
    imputados <- 0L
    for (v in variables) {
      x <- df[[v]]
      if (!is.numeric(x) && metodo != "moda") detener("datos.variable_no_numerica", variables = v)
      # El valor sale de los casos que pasan el filtro hasta este paso.
      base_x <- x[filtro & !is.na(x)]
      if (length(base_x) == 0) next
      valor <- switch(metodo,
                      mediana = stats::median(base_x),
                      media = mean(base_x),
                      moda = { tab <- table(base_x); m <- names(tab)[which.max(tab)]; if (is.numeric(x)) as.numeric(m) else m },
                      detener("pasos.metodo_desconocido", metodo = metodo))
      falta <- is.na(x) & filtro
      imputados <- imputados + sum(falta)
      x[falta] <- valor
      df[[v]] <- x
    }
    resumen <- list(imputados = imputados)
  } else if (tipo == "unir") {
    otra <- .neos$datos[[paso$base %||% ""]] %||% detener("datos.base_no_cargada", base = paso$base %||% "")
    forma <- paso$forma %||% "variables"
    if (forma == "casos") {
      # Agregar casos: las variables se emparejan por nombre; las que solo están
      # en una base quedan como faltantes en la otra.
      for (v in setdiff(names(otra), names(df))) df[[v]] <- if (is.numeric(otra[[v]])) NA_real_ else NA_character_
      for (v in setdiff(names(df), names(otra))) otra[[v]] <- if (is.numeric(df[[v]])) NA_real_ else NA_character_
      otra <- otra[names(df)]
      # Una columna vacía en una base (por ejemplo, la dependiente de los casos
      # que se quieren pronosticar) toma el tipo de la otra; si los tipos
      # siguen sin coincidir, ambas quedan como texto.
      todo_na <- function(x) all(is.na(x))
      for (v in names(df)) if (is.numeric(df[[v]]) != is.numeric(otra[[v]])) {
        if (todo_na(otra[[v]])) otra[[v]] <- if (is.numeric(df[[v]])) rep(NA_real_, nrow(otra)) else rep(NA_character_, nrow(otra))
        else if (todo_na(df[[v]])) df[[v]] <- if (is.numeric(otra[[v]])) rep(NA_real_, nrow(df)) else rep(NA_character_, nrow(df))
        else { df[[v]] <- as.character(df[[v]]); otra[[v]] <- as.character(otra[[v]]) }
      }
      agregados <- nrow(otra)
      df <- rbind(df, otra)
      filtro <- c(filtro, rep(TRUE, agregados))
      .neos$filtros[[nombre]] <- filtro
      resumen <- list(agregados = agregados, total = nrow(df))
    } else {
      clave <- unlist(paso$clave)
      clave_otra <- unlist(paso$clave_otra %||% paso$clave)
      if (length(clave) == 0 || length(clave) != length(clave_otra)) detener("pasos.falta_clave")
      faltan <- setdiff(clave, names(df))
      if (length(faltan) > 0) detener("datos.variable_no_existe", variables = faltan)
      faltan <- setdiff(clave_otra, names(otra))
      if (length(faltan) > 0) detener("datos.variable_no_existe", variables = faltan)
      llave <- function(d, vs) do.call(paste, c(lapply(vs, function(v) as.character(d[[v]])), sep = "\r"))
      ko <- llave(otra, clave_otra)
      if (anyDuplicated(ko[!is.na(ko)])) detener("pasos.clave_repetida", variables = paste(clave_otra, collapse = ", "))
      i <- match(llave(df, clave), ko)
      nuevas <- setdiff(names(otra), clave_otra)
      for (v in nuevas) {
        destino <- if (v %in% names(df)) paste0(v, "_2") else v
        df[[destino]] <- otra[[v]][i]
      }
      if (identical(forma, "interna")) {
        cumple <- !is.na(i)
        .neos$filtros[[nombre]] <- filtro & cumple
      }
      resumen <- list(emparejados = sum(!is.na(i)), sin_pareja = sum(is.na(i)), variables = length(nuevas))
    }
  } else if (tipo == "categorias") {
    v <- paso$variable %||% detener("pasos.falta_variable")
    if (!v %in% names(df)) detener("datos.variable_no_existe", variables = v)
    m <- .neos$meta[[nombre]] %||% list()
    actual <- m[[v]] %||% list()
    if (!is.null(paso$orden)) actual$orden <- unlist(paso$orden)
    if (!is.null(paso$etiquetas)) {
      etiquetas <- paso$etiquetas
      etiquetas <- etiquetas[vapply(etiquetas, function(e) !is.null(e) && nzchar(as.character(e)), logical(1))]
      actual$etiquetas <- if (length(etiquetas)) lapply(etiquetas, as.character) else NULL
    }
    # Etiqueta de la variable: la usan los títulos, los ejes y las tablas.
    if (!is.null(paso$etiqueta_variable)) {
      e <- trimws(as.character(paso$etiqueta_variable))
      actual$etiqueta_variable <- if (length(e) == 1 && nzchar(e)) e else NULL
    }
    m[[v]] <- actual
    .neos$meta[[nombre]] <- m
    resumen <- list(variable = v)
  } else if (tipo == "agregar") {
    r <- agregar_casos(df[filtro, , drop = FALSE], paso, .neos$meta[[nombre]])
    df <- r$datos
    .neos$filtros[[nombre]] <- NULL
    m <- .neos$meta[[nombre]] %||% list()
    .neos$meta[[nombre]] <- m[intersect(names(m), r$conservar)]
    resumen <- list(antes = sum(filtro), despues = nrow(df), variables = ncol(df),
                    incompletos = r$incompletos)
  } else if (tipo == "quitar_variable") {
    v <- unlist(paso$variables)
    df <- df[setdiff(names(df), v)]
    resumen <- list(quitadas = length(v))
  } else {
    detener("pasos.tipo_desconocido", tipo = tipo)
  }
  .neos$datos[[nombre]] <- df
  resumen
}

#' Rehace la base desde el original y le aplica los pasos en orden. Si un paso
#' falla, la base queda con los anteriores y el resultado dice cuál falló y por qué.
aplicar_pasos <- function(nombre, pasos = list()) {
  original <- .neos$originales[[nombre]] %||% detener("datos.base_no_cargada", base = nombre)
  .neos$datos[[nombre]] <- original$datos
  .neos$filtros[[nombre]] <- NULL
  .neos$meta[[nombre]] <- original$meta
  if (is.data.frame(pasos)) pasos <- lapply(seq_len(nrow(pasos)), function(i) as.list(pasos[i, , drop = FALSE]))
  estados <- list()
  for (k in seq_along(pasos)) {
    r <- tryCatch(list(estado = "ok", resumen = aplicar_paso(nombre, pasos[[k]])),
                  neos_error = function(e) list(estado = "error", avisos = list(list(clave = e$clave, valores = e$valores))),
                  error = function(e) list(estado = "error", avisos = list(aviso("motor.error_interno",
                                                                               detalle = sub("[.[:space:]]+$", "", conditionMessage(e))))))
    estados[[k]] <- r
    if (r$estado != "ok") break
  }
  list(base = describir_base(nombre), pasos = estados)
}

#' Describe la base como queda con los pasos dados, sin tocar la base de
#' trabajo: para editar un paso con las variables que había antes de él.
base_antes <- function(nombre, pasos = list()) {
  tmp <- paste0(nombre, "__antes")
  .neos$originales[[tmp]] <- .neos$originales[[nombre]] %||% detener("datos.base_no_cargada", base = nombre)
  on.exit(quitar_base(tmp))
  r <- aplicar_pasos(tmp, pasos)
  r$base$nombre <- nombre
  r$base
}

#' Prueba una expresión sin aplicarla: cuántos casos cumplen (filtro) o los
#' primeros valores (variable calculada). Para la vista previa del formulario.
probar_expresion <- function(nombre, expresion, tipo = "calcular") {
  df <- datos_completos(nombre)
  filtro <- filtro_de(nombre) %||% rep(TRUE, nrow(df))
  r <- evaluar_expresion(df, expresion, filtro, filtro = identical(tipo, "filtro"))
  if (identical(tipo, "filtro")) {
    if (!is.logical(r)) detener("pasos.filtro_no_logico")
    return(list(cumplen = sum(r & filtro, na.rm = TRUE), total = sum(filtro)))
  }
  list(validos = sum(!is.na(r)), ausentes = sum(is.na(r)), numerica = is.numeric(r) || is.logical(r),
       primeros = utils::head(as.character(r), 5))
}

#' Quita una base auxiliar (la que se abrió para unirla y ya no se usa).
quitar_base <- function(nombre) {
  .neos$datos[[nombre]] <- NULL
  .neos$originales[[nombre]] <- NULL
  .neos$filtros[[nombre]] <- NULL
  .neos$meta[[nombre]] <- NULL
  invisible(list(nombre = nombre))
}

#' Factor con las categorías en su orden y, si las hay, con sus etiquetas.
factor_ordenado <- function(x, variable = NULL, base = NULL) {
  niveles <- niveles_variable(x, variable, base)
  factor(x, levels = niveles, labels = etiquetas_valores(niveles, variable, base))
}

# ---------- Agregar casos ----------
#
# De muchas filas por unidad a una fila por unidad: por grupo (de
# transacciones a clientes) y por periodo de una fecha (de días a semanas o
# meses), con los resúmenes pedidos (conteo, suma, media, mínimo, máximo,
# primera y última, días desde la última). Solo entran los casos que pasan el
# filtro; la base que queda reemplaza a la anterior.

FUNCIONES_AGREGAR <- c("conteo", "suma", "media", "mediana", "minimo", "maximo", "de", "primero", "ultimo",
                       "distintos", "moda", "dias_desde_ultima")

# Lee fechas de texto en el formato que más valores reconozca (año-mes-día,
# día/mes/año...). Devuelve NULL si no parecen fechas.
leer_fecha <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  texto <- trimws(as.character(x))
  formatos <- c("%Y-%m-%d", "%d/%m/%Y", "%Y/%m/%d", "%d-%m-%Y", "%m/%d/%Y", "%Y-%m-%d %H:%M:%S", "%Y-%m-%dT%H:%M:%S", "%d/%m/%Y %H:%M")
  mejor <- NULL; aciertos <- 0
  for (f in formatos) {
    d <- as.Date(texto, format = f)
    k <- sum(!is.na(d))
    if (k > aciertos) { mejor <- d; aciertos <- k }
  }
  if (aciertos == 0 || aciertos < 0.9 * sum(!is.na(x) & nzchar(texto))) return(NULL)
  mejor
}

clave_periodo <- function(d, periodo) {
  switch(periodo,
         dia = format(d, "%Y-%m-%d"),
         # Semana: el lunes con que empieza (ISO 8601).
         semana = format(d - (as.integer(format(d, "%u")) - 1L), "%Y-%m-%d"),
         mes = format(d, "%Y-%m"),
         trimestre = paste0(format(d, "%Y"), "-T", (as.integer(format(d, "%m")) - 1L) %/% 3L + 1L),
         anio = format(d, "%Y"),
         detener("pasos.periodo_desconocido", periodo = periodo))
}

agregar_casos <- function(df, paso, meta = NULL) {
  grupos <- unlist(paso$grupos)
  fecha <- paso$fecha %||% NULL
  if (identical(fecha, "")) fecha <- NULL
  periodo <- paso$periodo %||% "mes"
  if (length(grupos) == 0 && is.null(fecha)) detener("pasos.agregar_sin_grupos")
  faltan <- setdiff(c(grupos, fecha), names(df))
  if (length(faltan) > 0) detener("datos.variable_no_existe", variables = faltan)
  fechas <- NULL
  if (!is.null(fecha)) {
    fechas <- leer_fecha(df[[fecha]])
    if (is.null(fechas)) detener("pasos.fecha_no_reconocida", variable = fecha)
  }
  claves <- lapply(grupos, function(v) df[[v]])
  names(claves) <- grupos
  nombre_periodo <- NULL
  if (!is.null(fecha)) {
    nombre_periodo <- paste0(fecha, "_", periodo)
    claves[[nombre_periodo]] <- clave_periodo(fechas, periodo)
  }
  # Fuera los casos sin valor en alguna clave.
  completos <- Reduce(`&`, lapply(claves, function(k) !is.na(k)))
  df <- df[completos, , drop = FALSE]
  claves <- lapply(claves, function(k) k[completos])
  if (!is.null(fechas)) fechas <- fechas[completos]
  # Orden de los casos dentro de cada grupo: por la fecha si la hay.
  orden <- if (!is.null(fechas)) order(fechas) else seq_len(nrow(df))
  llave <- do.call(paste, c(lapply(claves, as.character), sep = "\r"))
  unicas <- unique(llave[do.call(order, unname(claves))])
  g <- factor(llave, levels = unicas)
  salida <- data.frame(lapply(claves, function(k) k[match(unicas, llave)]), check.names = FALSE, stringsAsFactors = FALSE)
  if (!isFALSE(paso$conteo)) salida[[paso$nombre_conteo %||% "casos"]] <- as.vector(table(g))
  fecha_final <- if (!is.null(fechas)) max(fechas, na.rm = TRUE) else NULL
  for (r in paso$resumenes %||% list()) {
    v <- r$variable %||% detener("pasos.falta_variable")
    if (!v %in% names(df)) detener("datos.variable_no_existe", variables = v)
    f <- r$funcion %||% "suma"
    if (!f %in% FUNCIONES_AGREGAR) detener("pasos.funcion_agregar", funcion = f)
    destino <- nombre_variable_valido(if (is.null(r$nombre) || !nzchar(trimws(r$nombre))) paste0(v, "_", f) else r$nombre)
    x <- df[[v]]
    como_fecha <- if (f %in% c("minimo", "maximo", "dias_desde_ultima") && !is.numeric(x)) leer_fecha(x) else NULL
    if (f == "dias_desde_ultima" && is.null(como_fecha)) detener("pasos.fecha_no_reconocida", variable = v)
    numerica <- f %in% c("suma", "media", "mediana", "de") || (f %in% c("minimo", "maximo") && is.null(como_fecha))
    if (numerica && !is.numeric(x)) detener("datos.variable_no_numerica", variables = v)
    partes <- split(seq_along(x), g)
    valores <- lapply(partes, function(i) {
      xi <- x[i]; ok <- !is.na(xi)
      if (f == "conteo") return(sum(ok))
      if (!any(ok)) return(NA)
      switch(f,
             suma = sum(xi[ok]), media = mean(xi[ok]), mediana = stats::median(xi[ok]),
             de = if (sum(ok) > 1) stats::sd(xi[ok]) else NA,
             minimo = if (is.null(como_fecha)) min(xi[ok]) else format(min(como_fecha[i], na.rm = TRUE)),
             maximo = if (is.null(como_fecha)) max(xi[ok]) else format(max(como_fecha[i], na.rm = TRUE)),
             primero = { j <- i[order(match(i, orden))]; xx <- x[j]; xx[!is.na(xx)][1] },
             ultimo = { j <- i[order(match(i, orden))]; xx <- x[j]; utils::tail(xx[!is.na(xx)], 1) },
             distintos = length(unique(xi[ok])),
             moda = { tab <- table(xi[ok]); m <- names(tab)[which.max(tab)]; if (is.numeric(x)) as.numeric(m) else m },
             # Recencia: días entre la última fecha del grupo y la más reciente
             # de toda la base (o la de corte que se dé).
             dias_desde_ultima = {
               corte <- if (!is.null(r$corte) && nzchar(r$corte)) leer_fecha(r$corte) else max(como_fecha, na.rm = TRUE)
               as.numeric(corte - max(como_fecha[i], na.rm = TRUE))
             })
    })
    valores <- unlist(lapply(valores, function(z) if (is.null(z) || length(z) == 0) NA else z))
    if (f %in% c("primero", "ultimo", "moda") && !is.numeric(x)) valores <- as.character(valores)
    salida[[destino]] <- unname(valores)
  }
  rownames(salida) <- NULL
  # Periodos incompletos: el primero o el último con menos días con datos que
  # la mediana de los periodos (una semana que empieza en jueves).
  incompletos <- character(0)
  if (!is.null(fecha) && periodo != "dia") {
    dias <- tapply(format(fechas, "%Y-%m-%d"), claves[[nombre_periodo]], function(d) length(unique(d)))
    tipico <- stats::median(dias)
    extremos <- unique(c(min(names(dias)), max(names(dias))))
    incompletos <- extremos[dias[extremos] < tipico]
  }
  list(datos = salida, conservar = grupos, incompletos = as.list(incompletos))
}
