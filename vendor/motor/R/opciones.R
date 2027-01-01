# Valores por defecto de cada técnica, en un solo lugar (principio 2).
#
# Siguen el procedimiento de Hair et al. (2019) y de Malhotra (2020). Si la
# petición no trae una opción, se usa la de aquí, y el resultado devuelve las
# opciones con que se calculó.

OPCIONES <- list(
  kmedias = list(
    grupos = NULL,                # obligatorio
    estandarizar = "de_muestral", # "de_muestral" o "ninguna"
    algoritmo = "Hartigan-Wong",
    inicios = 100L,
    iteraciones = 50L,
    semilla = 25L,
    codo = list(desde = 1L, hasta = 10L),
    silueta = TRUE,
    estabilidad = 0L,             # repeticiones de la estabilidad por mitades (0: no se calcula)
    umbral_estabilidad = 0.65     # índice de Rand ajustado aceptable (cuaderno 4)
  ),
  jerarquico = list(
    grupos = NULL,                # opcional: si se da, se forman los grupos
    metodo = "ward",              # "ward", "promedio", "completo" o "simple"
    estandarizar = "de_muestral",
    ultimas = 10L,                # uniones finales que se revisan
    silueta = TRUE,
    comparar_kmedias = TRUE
  ),
  fiabilidad = list(
    omega = FALSE,                # alfa por defecto (requerimiento); omega opcional
    umbral_item_total = 0.30      # Hair et al. (2019)
  ),
  factorial = list(
    factores = NULL,              # NULL: los que sugiere el análisis paralelo
    matriz = "pearson",           # "pearson" o "policorica"
    metodo = "maxima_verosimilitud", # o "ejes_principales", "minimos_residuos"
    rotacion = "promax",          # o "oblimin", "varimax", "ninguna"
    replicas = 100L,              # análisis paralelo
    semilla = 25L,
    umbral_kmo = 0.60,
    umbral_carga = 0.40,
    umbral_cruzada = 0.30,
    guardar = FALSE,              # agregar las puntuaciones factoriales a la base
    puntuaciones = "regresion",   # o "bartlett"
    nombre_puntuaciones = "factor" # las variables se llaman factor_F1, factor_F2...
  ),
  frecuencias = list(
    maximo_categorias = 50L,      # más categorías: se pide agrupar o usar descriptivos
    intervalo = "ninguno",        # "ninguno", "wilson" o "wald": IC de cada proporción
    confianza = 0.95,
    peso = NULL,                  # variable de peso de los casos
    tope_pesos = NULL,            # recortar pesos mayores que tope × el promedio
    orden = "variable",           # "variable", "descendente" o "ascendente" (por frecuencia)
    horizontal = FALSE            # barras horizontales en el gráfico
  ),
  respuesta_multiple = list(
    valor = NULL,                 # lo que cuenta como marcado; sin valor: 1, Sí o Yes
    grupo = NULL,                 # porcentajes de casos por grupo
    orden = "frecuencia",         # "frecuencia" (de más a menos) o "base" (orden de las variables)
    sin_marca_en_base = TRUE      # los casos sin ninguna marca cuentan en el % de casos
  ),
  descriptivos = list(
    grupo = NULL,                 # variable para separar los descriptivos por grupo
    percentiles = c(0.25, 0.75),
    peso = NULL,                  # variable de peso de los casos
    tope_pesos = NULL,
    confianza = 0.95,             # intervalo de las medias del gráfico
    orden_medias = "variable",    # "variable", "descendente" o "ascendente"
    cuartiles = "spss"            # "spss" (tipo 6: SPSS y Minitab) o "lineal" (tipo 7: Excel y pandas)
  ),
  prueba_t = list(
    tipo = "independientes",      # "una_muestra", "independientes" o "relacionadas"
    grupo = NULL,                 # independientes: variable de grupo
    niveles = NULL,               # independientes: los dos valores a comparar
    invertir = FALSE,             # independientes: restar segundo − primero
    valor_prueba = 0,             # una muestra
    confianza = 0.95,
    alfa_levene = 0.05
  ),
  ji_cuadrada = list(
    alfa = 0.05,
    categoria = NULL,             # una categoría de las filas: su % en cada grupo de las columnas, con IC
    confianza = 0.95,
    destacar = NULL               # grupo de las columnas que va en color (los demás en gris)
  ),
  anova = list(
    grupo = NULL,                 # variable que forma los grupos (obligatoria)
    grupo_2 = NULL,               # segundo factor: ANOVA de dos factores con interacción
    suma_cuadrados = "III",       # dos factores: "III" (SPSS) o "II" (anova_lm con typ = 2)
    confianza = 0.95,
    alfa = 0.05,
    alfa_levene = 0.05
  ),
  faltantes = list(
    umbral_variable = 0.10,       # Hair et al. (2019): menos de 10% suele poder ignorarse
    umbral_caso = 0.50,
    little = TRUE,
    alfa = 0.05
  ),
  extremos = list(
    umbral_z = NULL,              # NULL: 2.5 con 80 casos o menos, 4 con más (Hair et al., 2019)
    regla = "z",                  # "z" (puntuaciones z) o "ric" (rango intercuartílico de Tukey)
    ric_k = 1.5,                  # 1.5 (extremos) o 3 (muy extremos)
    cuartiles = "lineal",         # regla ric: "lineal" (Excel y pandas) o "spss" (los de Descriptivos)
    escala = "original",          # "original" o "logaritmo"
    alfa_mahalanobis = 0.001,
    identificador = NULL          # variable que nombra cada caso (por ejemplo, el folio)
  ),
  tamano_muestra = list(
    pregunta = "proporcion",      # "proporcion", "media", "dos_medias" o "dos_proporciones"
    calcular = "n",               # "n" (casos necesarios) o "efecto" (margen o efecto mínimo con n dado)
    confianza = 0.95,
    potencia = 0.80,
    proporcion = 0.5,             # proporción supuesta (o la del grupo de control)
    proporcion_2 = NULL,          # dos_proporciones: la proporción del otro grupo
    margen = NULL,                # margen de error (proporción: 0.05 = 5 puntos)
    desviacion = NULL,            # desviación estándar supuesta
    diferencia = NULL,            # diferencia de medias que se quiere detectar
    casos = NULL,                 # tamaño dado (por grupo en dos grupos)
    poblacion = NULL              # tamaño de la población, para la corrección finita
  ),
  proporcion = list(
    categoria = NULL,             # la categoría que se cuenta (0/1: el 1)
    valor_prueba = 0.5,
    lado = "dos",                 # "dos", "mayor" o "menor"
    confianza = 0.95
  ),
  comparar_agrupaciones = list(
    segunda = NULL                # la segunda variable de grupo
  ),
  cumplidores = list(
    asignacion = NULL,            # 0/1: a quién se le asignó la acción (el sorteo)
    recibio = NULL,               # 0/1: quién la recibió de verdad
    confianza = 0.95
  ),
  dispersion = list(
    grupo = NULL,                 # variable que colorea los puntos
    recta = "una",                # "ninguna", "una" (todos los casos) o "por_grupo"
    eje_x = NULL
  ),
  normalidad = list(
    umbral_z = 2.58               # asimetría y curtosis, al .01
  ),
  homocedasticidad = list(
    grupo = NULL,
    alfa = 0.05,
    alfa_box = 0.01               # la M de Box es muy sensible (Hair et al., 2019, pp. 400 y 489)
  ),
  regresion = list(
    dependiente = NULL,           # obligatoria
    referencia = list(),          # categoría de referencia por predictora de texto
    confianza = 0.95,
    alfa = 0.05,
    umbral_vif = 10,              # Hair et al. (2019)
    umbral_residuo = 3,           # diagnósticos por caso de SPSS
    casos_por_predictora = 15,    # Hair et al. (2019): 15 a 20 casos por predictora
    identificador = NULL,
    pronosticar = NULL,           # lista de valores de las predictoras
    pronosticar_faltantes = FALSE, # pronostica los casos de la base sin valor en la dependiente
    metodo = "introducir",        # introducir, pasos_sucesivos, hacia_adelante, hacia_atras (SPSS)
    p_entrada = 0.05,             # criterios de SPSS para la selección de predictoras
    p_salida = 0.10,
    guardar = FALSE,              # devuelve pronósticos y residuos como variables nuevas
    prueba = 0L,                  # últimos casos fuera de la estimación, para medir el error de pronóstico
    bloque_2 = NULL,              # predictoras que entran en un segundo bloque
    interacciones = NULL,         # lista de pares de predictoras
    cuadrados = FALSE,            # agrega los cuadrados de las predictoras numéricas
    errores = "clasicos"          # o "hc3", robustos a la heterocedasticidad
  ),
  logistica = list(
    dependiente = NULL,           # obligatoria, con dos valores
    evento = NULL,                # NULL: el valor mayor, como SPSS
    referencia = list(),
    corte = 0.5,
    confianza = 0.95,
    alfa = 0.05,
    grupos_hl = 10L,
    grupos_ganancias = 10L,
    eventos_por_predictora = 10,  # regla de Peduzzi et al. (1996)
    guardar = FALSE,              # devuelve la probabilidad como variable nueva
    muestra = NULL                # list(variable, estimacion): estima con esos casos y valida con los demás
  ),
  discriminante = list(
    grupo = NULL,                 # obligatoria
    previas = "iguales",          # como SPSS; o "tamanos"
    alfa = 0.05,
    alfa_box = 0.01,              # Hair et al. (2019, p. 489)
    umbral_carga = 0.40,          # Hair et al. (2019), matriz de estructura
    casos_por_grupo = 20,         # Hair et al. (2019)
    guardar = FALSE,
    muestra = NULL,               # list(variable, estimacion), como en la logística
    retencion = 0,                # o proporción retenida al azar por grupo
    semilla = 25L
  ),
  correspondencias = list(
    dimensiones = 2L,
    invertir = NULL,              # dimensiones que cambian de signo en el mapa (1, 2)
    normalizacion = "simetrica",  # la de SPSS; o "principal", "estandar"
    alfa = 0.05
  ),
  mds = list(
    entrada = "disimilitudes",    # o "atributos"
    dimensiones = 2L,
    estandarizar = TRUE,          # con entrada "atributos"
    etiqueta = NULL               # variable que nombra cada objeto
  ),
  autocorrelacion = list(
    rezagos = NULL,               # NULL: n/4 hasta 24, como Minitab
    estacionalidad = NULL
  ),
  pronostico = list(
    metodo = "suavizacion_simple",
    horizonte = 4L,
    longitud = 3L,                # promedio móvil
    alfa = NULL,                  # NULL: el que minimiza el MSD
    gamma = NULL,
    delta = NULL,
    estacionalidad = NULL,        # periodos por ciclo (12 meses, 4 trimestres)
    tipo_estacional = "multiplicativo",
    combinar = NULL,              # lista de {metodo, peso}
    comparar = NULL,              # otros métodos que se miden en la misma ventana y prueba
    comparar_longitudes = NULL,   # más promedios móviles en la comparación
    comparar_alfas = NULL,        # más suavizaciones simples, con esas alfas
    origenes = 1L,                # torneo: cuántas veces se repite la prueba, cada vez más atrás
    intervalos = FALSE,           # intervalos de predicción por periodo y del total
    confianza = 0.95,
    juicio = NULL,                # lista de {periodo, porcentaje, motivo}
    escenarios = FALSE,           # regresión: pesimista, base y optimista
    escenario_desviaciones = 1,
    escenario_variables = NULL,   # covariables que se mueven; NULL: todas las que no son 0/1
    origenes_paso = 1L,           # torneo: periodos que retrocede cada origen
    inicio = "minitab",           # valores iniciales: minitab o primer_valor (el libro, pandas ewm)
    evaluar_desde = NULL,         # ventana de evaluación (periodos); NULL: toda la serie
    evaluar_hasta = NULL,
    prueba = 0L,                  # últimos periodos que se guardan para la prueba fuera de la muestra
    excluir_periodos = NULL,      # descomposición: atípicos fuera de los índices; en la regresión, con su ficticia
    estacion_por = "periodo",     # regresión: ficticias por "periodo" del ciclo o por "mes" de una fecha
    fecha = NULL,                 # variable con la fecha de cada periodo (para estacion_por = "mes")
    covariables = NULL,           # regresión: variables de la base (promociones, calendario)
    descomposicion = "clasica",   # o "calendario": mes o periodo y un factor por covariable 0/1
    transformacion = "ninguna",   # regresión: "log" ajusta el logaritmo y regresa a unidades
    errores_regresion = "independientes",  # o "autorregresivos": errores AR(1), máxima verosimilitud
    tramos = NULL,                # regresión: periodos donde cambia la pendiente de la tendencia
    arrastre = FALSE,             # regresión: publicidad con arrastre (adstock), hasta tres grupos
    arrastre_primero = NULL,      # variables de gasto que se suman en cada grupo
    arrastre_segundo = NULL,
    arrastre_tercero = NULL,
    arrastre_saturacion = NULL,   # escala de log(1 + acervo / escala); NULL: sin saturación
    arrastre_tasas = NULL,        # una por grupo; NULL: las de menor suma de residuos al cuadrado
    guardar = FALSE               # agregar a la base el pronóstico y el error de cada periodo
  ),
  pls = list(
    constructos = NULL,           # obligatorio
    trayectorias = NULL,          # obligatorio
    bootstrap = 5000L,            # muestras (decisión de Óscar, 2026-12-20: 5,000 es el estándar)
    semilla = 25L,
    confianza = 0.95,
    tolerancia = 1e-7,
    iteraciones = 300L,
    umbral_carga = 0.708,         # Hair et al. (2022)
    umbral_htmt = 0.90,
    consistente = FALSE,          # PLSc (Dijkstra y Henseler, 2015)
    intervalo = "percentil",      # "percentil" o "bca" (agrega los BCa; pide el jackknife: n estimaciones más)
    guardar = FALSE,             # puntuaciones de los constructos como variables nuevas
    predict = FALSE,              # PLSpredict (Shmueli et al., 2019)
    pliegues = 10L,
    repeticiones = 10L
  ),
  sem = list(
    constructos = NULL,           # obligatorio, como en el PLS-SEM
    trayectorias = NULL,          # obligatorio
    estimador = "maxima_verosimilitud",
    confianza = 0.95,
    alfa = 0.05,
    umbral_carga = 0.50,
    umbral_htmt = 0.90,
    umbral_im = 3.84,             # índice de modificación con p < .05 (1 gl)
    indices_modificacion = 10L
  ),
  valor_vida = list(
    monto = NULL,                 # obligatorio: variable con el monto por periodo
    margen = NULL,                # obligatorio: proporción de margen (0.35 = 35%)
    descuento = NULL,             # obligatorio: tasa de descuento por periodo
    retencion = NULL,             # una tasa para todos o una variable con la de cada cliente
    abandono = NULL,              # o una variable con la probabilidad de abandono (r = 1 - p)
    horizonte = NULL,             # periodos; sin horizonte, la fórmula de vida infinita
    escenarios = c(0.5, 0.6, 0.7, 0.8, 0.85, 0.9, 0.95),
    grupos = 10L,                 # deciles de concentración
    guardar = TRUE,               # devuelve el valor de cada cliente como variable nueva
    nombre = "valor_vida"
  ),
  texto_frecuencias = list(
    vacias = NULL,                # sin lista: las palabras vacías del Cuaderno 2 (decisión de Óscar, 2026-12-20)
    minimo_letras = 3L,           # como el cuaderno: palabras de más de dos letras
    palabras = 15L,
    grupo = NULL,                 # variable para comparar grupos
    grupos = NULL                 # list(nombre = valores) para juntar valores del grupo
  ),
  texto_tono = list(
    positivas = NULL,             # sin lista: las del Cuaderno 2, editables
    negativas = NULL,
    etiquetas = list(positivo = "Positivo", negativo = "Negativo", neutro = "Neutro"),
    referencia = NULL,            # variable con la codificación manual
    guardar = TRUE,
    nombre = "tono_diccionario"
  ),
  texto_clasificador = list(
    etiqueta = NULL,              # obligatorio: variable con la codificación manual
    ngramas = c(1L, 2L),          # palabras y pares de palabras
    minimo_documentos = 2L,       # un término entra si aparece en al menos 2 textos
    sublineal = TRUE,             # tf = 1 + ln(tf)
    c = 5,                        # inverso de la penalización L2, como en el cuaderno
    pliegues = 5L,
    iteraciones = 3000L,
    terminos = 10L,               # términos con más peso por clase
    guardar = TRUE
  ),
  correlacion = list(
    metodo = "pearson",           # o "spearman"
    confianza = 0.95,
    alfa = 0.05
  )
)

#' Devuelve los valores por defecto de una técnica.
opciones_por_defecto <- function(tecnica) {
  OPCIONES[[tecnica]] %||% detener("contrato.tecnica_desconocida", tecnica = tecnica)
}

combinar_opciones <- function(tecnica, pedidas) {
  base <- opciones_por_defecto(tecnica)
  pedidas <- pedidas %||% list()
  desconocidas <- setdiff(names(pedidas), names(base))
  if (length(desconocidas) > 0) {
    detener("contrato.opcion_desconocida", tecnica = tecnica, opciones = desconocidas)
  }
  # Un arreglo JSON llega como lista (fromJSON con simplifyVector = FALSE): si
  # es una lista sin nombres de valores sueltos, se vuelve vector, como el
  # valor de fábrica (percentiles = c(.25, .75), por ejemplo).
  pedidas <- lapply(pedidas, function(v) {
    sueltos <- is.list(v) && length(v) > 0 && is.null(names(v)) &&
      all(vapply(v, function(x) is.atomic(x) && length(x) == 1, logical(1)))
    if (sueltos) unlist(v) else v
  })
  utils::modifyList(base, pedidas, keep.null = TRUE)
}

# Traduce el nombre de una opción al valor que usa R, o detiene con una clave
# si el nombre no existe (con [[ ]] un nombre desconocido daría un error de R).
elegir <- function(tabla, valor, opcion) {
  if (!is.character(valor) || length(valor) != 1 || !valor %in% names(tabla)) {
    detener("contrato.valor_invalido", opcion = opcion, valor = paste(valor, collapse = ","))
  }
  tabla[[valor]]
}
