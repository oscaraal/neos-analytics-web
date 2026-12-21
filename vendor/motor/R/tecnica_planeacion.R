# Tamaño de muestra, margen de error y efecto mínimo detectable ---------
#
# Para antes de levantar los datos (no usa la base). Cuatro preguntas:
#   proporcion: casos para estimar una proporción con un margen dado, o el
#     margen que da un tamaño (con corrección por población finita si se da
#     la población).
#   media: casos para estimar una media con un margen dado, o el margen.
#   dos_medias: casos por grupo para detectar una diferencia de medias (dos
#     colas), n = 2 (z_a/2 + z_b)^2 s^2 / d^2, o la diferencia mínima que
#     detecta un tamaño dado.
#   dos_proporciones: casos por grupo para detectar la diferencia entre dos
#     proporciones, o la diferencia mínima con un tamaño dado.
# La z se calcula con qnorm (1.960 y 0.842), no redondeada.

tecnica_tamano_muestra <- function(p) {
  op <- combinar_opciones("tamano_muestra", p$opciones)
  conf <- as.numeric(op$confianza); pot <- as.numeric(op$potencia)
  if (is.na(conf) || conf <= 0 || conf >= 1) detener("contrato.valor_invalido", opcion = "confianza", valor = op$confianza)
  if (is.na(pot) || pot <= 0 || pot >= 1) detener("contrato.valor_invalido", opcion = "potencia", valor = op$potencia)
  za <- stats::qnorm(1 - (1 - conf) / 2); zb <- stats::qnorm(pot)
  num <- function(nombre) {
    v <- op[[nombre]]
    if (is.null(v) || (length(v) == 1 && is.na(v))) detener("planeacion.falta_dato", dato = nombre)
    as.numeric(v)
  }
  calcular_n <- identical(op$calcular, "n")
  if (!op$calcular %in% c("n", "efecto")) detener("contrato.valor_invalido", opcion = "calcular", valor = op$calcular)
  N <- if (is.null(op$poblacion)) NA_real_ else as.numeric(op$poblacion)
  finita <- function(n0) if (is.na(N)) n0 else n0 / (1 + (n0 - 1) / N)
  # Margen con un tamaño dado y población finita: se infla por (N - n) / (N - 1).
  fpc <- function(n) if (is.na(N)) 1 else sqrt((N - n) / (N - 1))
  filas <- list(); interpretacion <- list()
  agregar <- function(medida, valor) filas[[length(filas) + 1]] <<- data.frame(medida = medida, valor = valor)
  switch(op$pregunta,
    proporcion = {
      pr <- num("proporcion")
      if (calcular_n) {
        e <- num("margen")
        n0 <- za^2 * pr * (1 - pr) / e^2
        n <- ceiling(finita(n0) - 1e-9)
        agregar("casos_necesarios", n)
        if (!is.na(N)) agregar("casos_sin_correccion", ceiling(n0 - 1e-9))
        interpretacion <- list(aviso("planeacion.proporcion_n", n = n, margen = e * 100, confianza = conf * 100, proporcion = pr * 100))
      } else {
        n <- num("casos")
        e <- za * sqrt(pr * (1 - pr) / n) * fpc(n)
        agregar("margen_error", e)
        interpretacion <- list(aviso("planeacion.proporcion_margen", n = n, margen = round(e * 100, 2), confianza = conf * 100))
      }
      agregar("proporcion_supuesta", pr)
    },
    media = {
      s <- num("desviacion")
      if (calcular_n) {
        e <- num("margen")
        n0 <- (za * s / e)^2
        n <- ceiling(finita(n0) - 1e-9)
        agregar("casos_necesarios", n)
        interpretacion <- list(aviso("planeacion.media_n", n = n, margen = e, confianza = conf * 100))
      } else {
        n <- num("casos")
        e <- za * s / sqrt(n) * fpc(n)
        agregar("margen_error_media", e)
        interpretacion <- list(aviso("planeacion.media_margen", n = n, margen = round(e, 3), confianza = conf * 100))
      }
      agregar("desviacion_supuesta", s)
    },
    dos_medias = {
      s <- num("desviacion")
      if (calcular_n) {
        d <- num("diferencia")
        n <- ceiling(2 * (za + zb)^2 * s^2 / d^2 - 1e-9)
        agregar("casos_por_grupo", n); agregar("casos_totales", 2 * n)
        agregar("d_cohen", d / s)
        interpretacion <- list(aviso("planeacion.dos_medias_n", n = n, total = 2 * n, diferencia = d, potencia = pot * 100))
      } else {
        n <- num("casos")
        d <- (za + zb) * s * sqrt(2 / n)
        agregar("efecto_minimo", d); agregar("d_cohen", d / s)
        interpretacion <- list(aviso("planeacion.dos_medias_efecto", n = n, diferencia = round(d, 3), potencia = pot * 100))
      }
      agregar("desviacion_supuesta", s)
    },
    dos_proporciones = {
      p1 <- num("proporcion")
      if (calcular_n) {
        p2 <- num("proporcion_2")
        n <- ceiling((za + zb)^2 * (p1 * (1 - p1) + p2 * (1 - p2)) / (p1 - p2)^2 - 1e-9)
        agregar("casos_por_grupo", n); agregar("casos_totales", 2 * n)
        agregar("diferencia_proporciones", p2 - p1)
        interpretacion <- list(aviso("planeacion.dos_proporciones_n", n = n, total = 2 * n, p1 = p1 * 100, p2 = p2 * 100, potencia = pot * 100))
      } else {
        n <- num("casos")
        # La diferencia mínima (hacia arriba) con n por grupo: se busca p2.
        f <- function(p2) (za + zb)^2 * (p1 * (1 - p1) + p2 * (1 - p2)) / (p2 - p1)^2 - n
        p2 <- tryCatch(stats::uniroot(f, c(p1 + 1e-6, 1 - 1e-9))$root, error = function(e) NA_real_)
        agregar("efecto_minimo_proporcion", p2 - p1); agregar("proporcion_detectable", p2)
        interpretacion <- list(aviso("planeacion.dos_proporciones_efecto", n = n, p1 = p1 * 100,
                                     p2 = round(p2 * 100, 1), puntos = round((p2 - p1) * 100, 1), potencia = pot * 100))
      }
    },
    detener("contrato.valor_invalido", opcion = "pregunta", valor = op$pregunta)
  )
  agregar("confianza", conf)
  if (op$pregunta %in% c("dos_medias", "dos_proporciones")) agregar("potencia", pot)
  agregar("z_confianza", za)
  if (op$pregunta %in% c("dos_medias", "dos_proporciones")) agregar("z_potencia", zb)
  if (!is.na(N)) agregar("poblacion", N)
  list(casos = list(total = 0, usados = 0, excluidos = 0, tratamiento = "ninguno"), opciones = op,
       tablas = list(tabla("planeacion", do.call(rbind, filas))), graficos = list(),
       variables_nuevas = list(), avisos = list(), interpretacion = interpretacion)
}
