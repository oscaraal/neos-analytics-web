# ANOVA de un factor.
#
# Descriptivos por grupo, prueba de Levene (con la media, como SPSS), tabla
# de ANOVA, F de Welch, tamaño del efecto (eta y omega cuadradas) y
# comparaciones post hoc de Tukey (Tukey-Kramer con grupos de distinto
# tamaño) y de Games-Howell. Como en la prueba t, Levene decide cuál de las
# dos se destaca, y las dos quedan a la vista.

tecnica_anova <- function(p) {
  op <- combinar_opciones("anova", p$opciones)
  if (is.null(op$grupo)) detener("contrato.falta_opcion", opcion = "grupo")
  if (!is.null(op$grupo_2)) return(anova_dos_factores(p, op))
  variables <- unlist(p$variables)
  if (length(variables) != 1) detener("anova.una_dependiente", variables = length(variables))
  prep <- preparar_casos(p$datos, c(variables, op$grupo), p$faltantes %||% "lista", numericas = FALSE)
  y <- prep$datos[[1]]
  if (!is.numeric(y)) detener("datos.variable_no_numerica", variables = variables)
  g <- droplevels(factor_ordenado(prep$datos[[2]], op$grupo, p$datos))
  k <- nlevels(g); n <- length(y)
  if (k < 2) detener("anova.pocos_grupos", grupos = k)
  ns <- as.vector(table(g))
  if (any(ns < 2)) detener("anova.grupo_pequeno", grupos = levels(g)[ns < 2])
  if (stats::sd(y) == 0) detener("anova.sin_variacion", variable = variables)
  medias <- tapply(y, g, mean); des <- tapply(y, g, stats::sd)
  if (all(des == 0)) detener("anova.sin_variacion_dentro", variable = variables, grupo = op$grupo)
  q_t <- stats::qt(1 - (1 - op$confianza) / 2, ns - 1)
  grupos <- data.frame(grupo = levels(g), casos = ns, media = as.vector(medias), de = as.vector(des),
                       error_estandar = as.vector(des / sqrt(ns)),
                       ic_inferior = as.vector(medias - q_t * des / sqrt(ns)),
                       ic_superior = as.vector(medias + q_t * des / sqrt(ns)))
  l <- levene(y, g)
  sc_entre <- sum(ns * (medias - mean(y))^2); sc_dentro <- sum((y - stats::ave(y, g))^2)
  gl_e <- k - 1; gl_d <- n - k
  cm_e <- sc_entre / gl_e; cm_d <- sc_dentro / gl_d
  f <- cm_e / cm_d
  anova <- data.frame(fuente = c("entre_grupos", "dentro_de_grupos", "total"),
                      suma_cuadrados = c(sc_entre, sc_dentro, sc_entre + sc_dentro),
                      gl = c(gl_e, gl_d, n - 1), cuadrado_medio = c(cm_e, cm_d, NA),
                      f = c(f, NA, NA), p = c(stats::pf(f, gl_e, gl_d, lower.tail = FALSE), NA, NA))
  w <- stats::oneway.test(y ~ g, var.equal = FALSE)
  welch <- data.frame(prueba = "welch", f = unname(w$statistic), gl1 = unname(w$parameter[1]),
                      gl2 = unname(w$parameter[2]), p = w$p.value)
  efecto <- data.frame(medida = c("eta_cuadrada", "omega_cuadrada"),
                       valor = c(sc_entre / (sc_entre + sc_dentro),
                                 (sc_entre - gl_e * cm_d) / (sc_entre + sc_dentro + cm_d)))
  iguales <- l$p >= op$alfa_levene
  pares <- utils::combn(k, 2, simplify = FALSE)
  post <- do.call(rbind, lapply(pares, function(ij) {
    i <- ij[1]; j <- ij[2]
    dif <- medias[[i]] - medias[[j]]
    ee_t <- sqrt(cm_d / 2 * (1 / ns[i] + 1 / ns[j]))
    vi <- des[[i]]^2 / ns[i]; vj <- des[[j]]^2 / ns[j]
    ee_g <- sqrt((vi + vj) / 2)
    gl_g <- (vi + vj)^2 / (vi^2 / (ns[i] - 1) + vj^2 / (ns[j] - 1))
    q_tk <- stats::qtukey(op$confianza, k, gl_d) * ee_t
    q_gh <- stats::qtukey(op$confianza, k, gl_g) * ee_g
    data.frame(prueba = c("tukey", "games_howell"), grupo_1 = levels(g)[i], grupo_2 = levels(g)[j],
               diferencia = dif, error_estandar = c(ee_t, ee_g) * sqrt(2),
               p = c(stats::ptukey(abs(dif) / ee_t, k, gl_d, lower.tail = FALSE),
                     stats::ptukey(abs(dif) / ee_g, k, gl_g, lower.tail = FALSE)),
               ic_inferior = dif - c(q_tk, q_gh), ic_superior = dif + c(q_tk, q_gh),
               destacada = c(iguales, !iguales))
  }))
  post <- post[order(post$prueba != "tukey"), ]
  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  avisos <- c(avisos, list(aviso(if (iguales) "anova.levene_iguales" else "anova.levene_distintas", p = l$p)))
  p_ref <- if (iguales) anova$p[1] else welch$p
  eta <- efecto$valor[1]
  interpretacion <- list(aviso(if (p_ref < op$alfa) "anova.diferencia_significativa" else "anova.diferencia_no_significativa",
                               variable = variables, grupo = op$grupo, prueba = if (iguales) "f" else "welch",
                               p = p_ref, eta = round(eta, 3), tamano = tamano_eta(eta)))
  if (p_ref < op$alfa) {
    sig <- post[post$destacada & post$p < op$alfa, ]
    interpretacion <- c(interpretacion, lapply(seq_len(nrow(sig)), function(i) {
      aviso("anova.par_distinto", mayor = if (sig$diferencia[i] > 0) sig$grupo_1[i] else sig$grupo_2[i],
            menor = if (sig$diferencia[i] > 0) sig$grupo_2[i] else sig$grupo_1[i],
            diferencia = round(abs(sig$diferencia[i]), 3), prueba = sig$prueba[i])
    }))
  }
  list(casos = prep$casos, opciones = op,
       tablas = list(tabla("grupos", grupos),
                     tabla("levene", data.frame(f = l$f, gl1 = l$gl1, gl2 = l$gl2, p = l$p)),
                     tabla("anova", anova), tabla("welch", welch), tabla("efecto", efecto),
                     tabla("post_hoc", post)),
       graficos = list(grafico("medias", "medias_con_intervalo", "grupos", x = "grupo", y = "media",
                               inferior = "ic_inferior", superior = "ic_superior")),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

# Umbrales de Cohen (1988) para eta cuadrada.
tamano_eta <- function(e) if (e < .01) "trivial" else if (e < .06) "pequeno" else if (e < .14) "mediano" else "grande"

# ANOVA de dos factores con interacción. Sumas de cuadrados tipo III (las de
# SPSS, con contrastes de suma) o tipo II. Con celdas del mismo tamaño las dos
# coinciden; la interacción es siempre la misma.
anova_dos_factores <- function(p, op) {
  variables <- unlist(p$variables)
  if (length(variables) != 1) detener("anova.una_dependiente", variables = length(variables))
  if (op$grupo == op$grupo_2) detener("anova.factores_iguales", grupo = op$grupo)
  if (!op$suma_cuadrados %in% c("II", "III")) detener("contrato.valor_invalido", opcion = "suma_cuadrados", valor = op$suma_cuadrados)
  prep <- preparar_casos(p$datos, c(variables, op$grupo, op$grupo_2), p$faltantes %||% "lista", numericas = FALSE)
  y <- prep$datos[[1]]
  if (!is.numeric(y)) detener("datos.variable_no_numerica", variables = variables)
  a <- droplevels(factor_ordenado(prep$datos[[2]], op$grupo, p$datos))
  b <- droplevels(factor_ordenado(prep$datos[[3]], op$grupo_2, p$datos))
  if (nlevels(a) < 2 || nlevels(b) < 2) detener("anova.pocos_grupos", grupos = min(nlevels(a), nlevels(b)))
  ns <- table(a, b)
  if (any(ns < 2)) {
    i <- which(ns < 2, arr.ind = TRUE)
    detener("anova.celda_pequena", celdas = paste(levels(a)[i[, 1]], levels(b)[i[, 2]], sep = " \u00d7 "))
  }
  if (stats::sd(y) == 0) detener("anova.sin_variacion", variable = variables)
  xa <- stats::model.matrix(~a, contrasts.arg = list(a = "contr.sum"))[, -1, drop = FALSE]
  xb <- stats::model.matrix(~b, contrasts.arg = list(b = "contr.sum"))[, -1, drop = FALSE]
  xab <- do.call(cbind, lapply(seq_len(ncol(xb)), function(j) xa * xb[, j]))
  sc <- function(...) sum(stats::lm.fit(cbind(1, ...), y)$residuals^2)
  completo <- sc(xa, xb, xab)
  if (completo <= 1e-12 * sum((y - mean(y))^2)) detener("anova.sin_variacion_dentro", variable = variables, grupo = op$grupo)
  sin_ab <- sc(xa, xb)
  sumas <- if (op$suma_cuadrados == "III") c(sc(xb, xab) - completo, sc(xa, xab) - completo) else c(sc(xb) - sin_ab, sc(xa) - sin_ab)
  sumas <- c(sumas, sin_ab - completo)
  gl <- c(ncol(xa), ncol(xb), ncol(xab)); gl_e <- length(y) - nlevels(a) * nlevels(b)
  cm_e <- completo / gl_e
  f <- sumas / gl / cm_e
  p_f <- stats::pf(f, gl, gl_e, lower.tail = FALSE)
  eta <- sumas / (sumas + completo)
  interaccion <- paste(op$grupo, op$grupo_2, sep = " \u00d7 ")
  anova <- data.frame(fuente = c(op$grupo, op$grupo_2, interaccion, "residuo", "total"),
                      suma_cuadrados = c(sumas, completo, sum((y - mean(y))^2)), gl = c(gl, gl_e, length(y) - 1),
                      cuadrado_medio = c(sumas / gl, cm_e, NA), f = c(f, NA, NA), p = c(p_f, NA, NA), eta_parcial = c(eta, NA, NA))
  celda <- expand.grid(segundo = levels(b), grupo = levels(a), stringsAsFactors = FALSE)
  resumen <- do.call(rbind, lapply(seq_len(nrow(celda)), function(i) {
    v <- y[a == celda$grupo[i] & b == celda$segundo[i]]
    ee <- stats::sd(v) / sqrt(length(v)); q <- stats::qt(1 - (1 - op$confianza) / 2, length(v) - 1)
    data.frame(casos = length(v), media = mean(v), de = stats::sd(v), error_estandar = ee, ic_inferior = mean(v) - q * ee, ic_superior = mean(v) + q * ee)
  }))
  l <- levene(y, interaction(a, b, drop = TRUE))
  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  if (isTRUE(l$p < op$alfa_levene)) avisos <- c(avisos, list(aviso("anova.levene_celdas", p = l$p)))
  hay <- p_f[3] < op$alfa
  interpretacion <- c(
    list(aviso(if (hay) "anova.interaccion" else "anova.sin_interaccion", grupo = op$grupo, grupo_2 = op$grupo_2, variable = variables,
               f = round(f[3], 2), gl1 = gl[3], gl2 = gl_e, p = p_f[3], eta = round(eta[3], 3))),
    lapply(1:2, function(i) aviso(if (p_f[i] < op$alfa) "anova.efecto_principal" else "anova.sin_efecto_principal",
                                  grupo = c(op$grupo, op$grupo_2)[i], variable = variables, f = round(f[i], 2), gl1 = gl[i],
                                  gl2 = gl_e, p = p_f[i], eta = round(eta[i], 3))))
  list(casos = prep$casos, opciones = op,
       tablas = list(tabla("celdas", data.frame(grupo = celda$grupo, segundo = celda$segundo, resumen)),
                     tabla("levene", data.frame(f = l$f, gl1 = l$gl1, gl2 = l$gl2, p = l$p)), tabla("anova_dos", anova)),
       graficos = list(grafico("interaccion", "interaccion", "celdas", x = "segundo", y = "media", color = "grupo",
                               inferior = "ic_inferior", superior = "ic_superior", variable = variables,
                               eje_x = op$grupo_2, nombre_color = op$grupo)),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}
