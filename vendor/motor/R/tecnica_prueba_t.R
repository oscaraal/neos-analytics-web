# Pruebas t: una muestra, muestras independientes y muestras relacionadas.
#
# Con muestras independientes (decisión de Óscar, 19 dic 2026) se muestran la
# prueba de Levene, la t de Student y la de Welch, y se destaca la que
# corresponde según Levene, como en SPSS. Levene se calcula con la media
# (la de SPSS). Cada variable dependiente se analiza con sus propios casos
# válidos, también como SPSS ("análisis por análisis").
# Tamaño del efecto: d de Cohen con la desviación estándar combinada
# (independientes), con la de la muestra (una muestra) o con la de las
# diferencias (relacionadas).

tecnica_prueba_t <- function(p) {
  op <- combinar_opciones("prueba_t", p$opciones)
  tipo <- op$tipo
  if (!tipo %in% c("una_muestra", "independientes", "relacionadas")) {
    detener("contrato.valor_invalido", opcion = "tipo", valor = tipo)
  }
  conf <- op$confianza
  base <- obtener_datos(p$datos)
  variables <- unlist(p$variables)
  if (length(variables) == 0) detener("datos.sin_variables")
  faltan <- setdiff(c(variables, op$grupo), names(base))
  if (length(faltan) > 0) detener("datos.variable_no_existe", variables = faltan)
  no_num <- variables[!vapply(base[variables], is.numeric, logical(1))]
  if (length(no_num) > 0) detener("datos.variable_no_numerica", variables = no_num)

  avisos <- list()
  # Sin variación no hay t: el denominador es cero. La variable se queda en
  # la tabla con sus descriptivos y la inferencia en blanco, con un aviso.
  sin_variacion <- character(0)
  if (tipo == "una_muestra") {
    filas <- lapply(variables, function(v) {
      x <- base[[v]][!is.na(base[[v]])]
      n <- length(x)
      if (n < 2) detener("datos.pocos_casos", casos = n)
      m <- mean(x); de <- stats::sd(x); ee <- de / sqrt(n)
      t <- dividir(m - op$valor_prueba, ee)
      q <- stats::qt(1 - (1 - conf) / 2, n - 1)
      data.frame(variable = v, casos = n, media = m, de = de, error_estandar = ee,
                 valor_prueba = op$valor_prueba, t = t, gl = n - 1,
                 p = 2 * stats::pt(-abs(t), n - 1), diferencia = m - op$valor_prueba,
                 ic_inferior = m - op$valor_prueba - q * ee, ic_superior = m - op$valor_prueba + q * ee,
                 d_cohen = dividir(m - op$valor_prueba, de),
                 ic_media_inferior = m - q * ee, ic_media_superior = m + q * ee)
    })
    pruebas <- do.call(rbind, filas)
    sin_variacion <- pruebas$variable[is.na(pruebas$t)]
    tablas <- list(tabla("prueba", pruebas))
    casos <- casos_por_variable(base, variables)
    interpretacion <- lapply(seq_len(nrow(pruebas)), function(i) interpretar_t(pruebas[i, ], 1 - conf))
  } else if (tipo == "independientes") {
    if (is.null(op$grupo)) detener("contrato.falta_opcion", opcion = "grupo")
    g <- base[[op$grupo]]
    niveles <- if (!is.null(op$niveles)) unlist(op$niveles) else niveles_variable(g, op$grupo, p$datos)
    if (length(niveles) != 2) detener("prueba_t.grupo_no_dicotomico", grupo = op$grupo, niveles = length(niveles))
    if (isTRUE(op$invertir)) niveles <- rev(niveles)
    # La diferencia es primero − segundo: se dice en qué sentido se restó.
    nombres <- etiquetas_valores(niveles, op$grupo, p$datos)
    avisos <- c(avisos, list(aviso(if (isTRUE(op$invertir)) "prueba_t.sentido_invertido" else "prueba_t.sentido",
                                    primero = nombres[1], segundo = nombres[2])))
    sin_grupo <- sum(is.na(g))
    if (sin_grupo > 0) avisos <- c(avisos, list(aviso("datos.sin_grupo", casos = sin_grupo, grupo = op$grupo)))
    desc <- list(); lev <- list(); pr <- list(); interpretacion <- list()
    for (v in variables) {
      usar <- !is.na(base[[v]]) & !is.na(g) & g %in% niveles
      x1 <- base[[v]][usar & g == niveles[1]]
      x2 <- base[[v]][usar & g == niveles[2]]
      n1 <- length(x1); n2 <- length(x2)
      if (n1 < 2 || n2 < 2) detener("datos.pocos_casos", casos = min(n1, n2))
      desc[[v]] <- data.frame(variable = v, grupo = etiquetas_valores(niveles, op$grupo, p$datos), casos = c(n1, n2),
                              media = c(mean(x1), mean(x2)), de = c(stats::sd(x1), stats::sd(x2)),
                              error_estandar = c(stats::sd(x1) / sqrt(n1), stats::sd(x2) / sqrt(n2)))
      desc[[v]] <- intervalo_media(desc[[v]], conf)
      dif <- mean(x1) - mean(x2)
      v1 <- stats::var(x1); v2 <- stats::var(x2)
      sp2 <- ((n1 - 1) * v1 + (n2 - 1) * v2) / (n1 + n2 - 2)
      if (sp2 == 0) {
        # Los dos grupos son constantes: no hay prueba que hacer.
        sin_variacion <- c(sin_variacion, v)
        lev[[v]] <- data.frame(variable = v, f = NA_real_, gl1 = 1L, gl2 = n1 + n2 - 2L, p = NA_real_)
        pr[[v]] <- data.frame(variable = v, prueba = c("student", "welch"), t = NA_real_, gl = c(n1 + n2 - 2, NA_real_),
                              p = NA_real_, diferencia = dif, ee_diferencia = 0, ic_inferior = NA_real_,
                              ic_superior = NA_real_, destacada = c(TRUE, FALSE), d_cohen = NA_real_)
        next
      }
      l <- levene(c(x1, x2), rep(1:2, c(n1, n2)))
      lev[[v]] <- data.frame(variable = v, f = l$f, gl1 = l$gl1, gl2 = l$gl2, p = l$p)
      ee_s <- sqrt(sp2 * (1 / n1 + 1 / n2)); gl_s <- n1 + n2 - 2
      ee_w <- sqrt(v1 / n1 + v2 / n2)
      gl_w <- ee_w^4 / ((v1 / n1)^2 / (n1 - 1) + (v2 / n2)^2 / (n2 - 1))
      iguales <- l$p >= op$alfa_levene
      fila <- function(prueba, ee, gl, destacada) {
        t <- dif / ee; q <- stats::qt(1 - (1 - conf) / 2, gl)
        data.frame(variable = v, prueba = prueba, t = t, gl = gl, p = 2 * stats::pt(-abs(t), gl),
                   diferencia = dif, ee_diferencia = ee, ic_inferior = dif - q * ee,
                   ic_superior = dif + q * ee, destacada = destacada)
      }
      pr[[v]] <- rbind(fila("student", ee_s, gl_s, iguales), fila("welch", ee_w, gl_w, !iguales))
      pr[[v]]$d_cohen <- dif / sqrt(sp2)
      avisos <- c(avisos, list(aviso(if (iguales) "prueba_t.levene_iguales" else "prueba_t.levene_distintas",
                                     variable = v, p = l$p)))
      elegida <- pr[[v]][pr[[v]]$destacada, ]
      interpretacion <- c(interpretacion, list(interpretar_t(elegida, 1 - conf, grupos = as.character(niveles))))
    }
    tablas <- list(tabla("grupos", do.call(rbind, desc)), tabla("levene", do.call(rbind, lev)),
                   tabla("prueba", do.call(rbind, pr)))
    casos <- casos_por_variable(base[!is.na(g) & g %in% niveles, , drop = FALSE], variables, total = nrow(base))
  } else {
    if (length(variables) != 2) detener("prueba_t.par_incompleto", variables = length(variables))
    usar <- stats::complete.cases(base[variables])
    x1 <- base[[variables[1]]][usar]; x2 <- base[[variables[2]]][usar]
    n <- length(x1)
    if (n < 2) detener("datos.pocos_casos", casos = n)
    d <- x1 - x2
    m <- mean(d); de <- stats::sd(d); ee <- de / sqrt(n)
    t <- dividir(m, ee); q <- stats::qt(1 - (1 - conf) / 2, n - 1)
    if (is.na(t)) sin_variacion <- paste(variables, collapse = " - ")
    desc <- data.frame(variable = variables, casos = n, media = c(mean(x1), mean(x2)),
                       de = c(stats::sd(x1), stats::sd(x2)),
                       error_estandar = c(stats::sd(x1), stats::sd(x2)) / sqrt(n))
    desc <- intervalo_media(desc, conf)
    prueba <- data.frame(par = paste(variables, collapse = " - "), casos = n,
                         correlacion = if (stats::sd(x1) > 0 && stats::sd(x2) > 0) stats::cor(x1, x2) else NA_real_,
                         p_correlacion = if (stats::sd(x1) > 0 && stats::sd(x2) > 0) stats::cor.test(x1, x2)$p.value else NA_real_,
                         diferencia = m, de_diferencia = de, ee_diferencia = ee,
                         ic_inferior = m - q * ee, ic_superior = m + q * ee,
                         t = t, gl = n - 1, p = 2 * stats::pt(-abs(t), n - 1), d_cohen = dividir(m, de))
    tablas <- list(tabla("variables", desc), tabla("prueba", prueba))
    casos <- list(total = nrow(base), usados = n, excluidos = nrow(base) - n, tratamiento = "lista")
    if (casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                             excluidos = casos$excluidos, total = casos$total)))
    interpretacion <- list(interpretar_t(cbind(prueba, variable = prueba$par), 1 - conf))
  }
  if (length(sin_variacion) > 0) {
    avisos <- c(avisos, list(aviso("prueba_t.sin_variacion", variables = sin_variacion)))
  }
  interpretacion <- Filter(Negate(is.null), interpretacion)
  list(casos = casos, opciones = op, tablas = tablas,
       graficos = list(grafico("medias", "medias_con_intervalo", if (tipo == "independientes") "grupos" else
         if (tipo == "relacionadas") "variables" else "prueba", x = if (tipo == "independientes") "grupo" else "variable",
         y = "media", inferior = if (tipo == "una_muestra") "ic_media_inferior" else "ic_inferior",
         superior = if (tipo == "una_muestra") "ic_media_superior" else "ic_superior",
         panel = if (tipo == "independientes") "variable" else NULL,
         referencia = if (tipo == "una_muestra") op$valor_prueba else NULL)),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

interpretar_t <- function(f, alfa, grupos = NULL) {
  if (is.na(f$p)) return(NULL)
  clave <- if (f$p < alfa) "prueba_t.diferencia_significativa" else "prueba_t.diferencia_no_significativa"
  aviso(clave, variable = f$variable, t = round(f$t, 2), gl = round(f$gl, 2), p = f$p,
        d = round(f$d_cohen, 2), tamano = tamano_d(f$d_cohen))
}

# Cociente que vale NA cuando el denominador es cero (variable constante).
dividir <- function(a, b) if (is.na(b) || b == 0) NA_real_ else a / b

# Umbrales de Cohen (1988).
tamano_d <- function(d) {
  a <- abs(d)
  if (is.na(a)) NA_character_ else if (a < .2) "trivial" else if (a < .5) "pequeno" else
    if (a < .8) "mediano" else "grande"
}

# Prueba de Levene con la media, la que reporta SPSS.
levene <- function(y, g) {
  g <- factor(g)
  z <- abs(y - stats::ave(y, g))
  a <- stats::anova(stats::lm(z ~ g))
  list(f = a[["F value"]][1], gl1 = a$Df[1], gl2 = a$Df[2], p = a[["Pr(>F)"]][1])
}

casos_por_variable <- function(base, variables, total = nrow(base)) {
  validos <- vapply(variables, function(v) sum(!is.na(base[[v]])), integer(1))
  list(total = total, usados = max(validos), excluidos = total - max(validos),
       tratamiento = "por_variable", por_variable = as.list(validos))
}

# Intervalo de confianza de cada media (t con n - 1 gl), para la tabla de
# descriptivos y el gráfico de medias.
intervalo_media <- function(d, conf) {
  q <- stats::qt(1 - (1 - conf) / 2, d$casos - 1)
  d$ic_inferior <- d$media - q * d$error_estandar
  d$ic_superior <- d$media + q * d$error_estandar
  d
}
