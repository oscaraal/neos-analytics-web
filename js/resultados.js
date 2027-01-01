// Resultados en formato APA: tablas con líneas horizontales, nota de casos,
// avisos e interpretación traducidos desde las claves del motor.
import { t, local, numero, entero, valorP, porcentaje, mensaje, rotulo, esVariable } from './i18n.js';
import { el } from './util.js';
import { DIBUJOS } from './graficos.js';

const ENTEROS = new Set(['validos', 'perdidos', 'frecuencia', 'n', 'casos', 'gl', 'gl1', 'gl2', 'gl_ji2', 'grupos', 'eventos',
  'fila', 'extremos', 'patron', 'patrones', 'variables_perdidas', 'afirmaciones', 'factores_sugeridos', 'objetos',
  'aciertos', 'respuestas', 'coincidencias', 'codificados', 'pliegues', 'vocabulario', 'veces', 'textos', 'palabras', 'palabras_distintas']);
// Símbolos estadísticos que APA escribe en cursiva.
const CURSIVAS = /^(p|F|M|W|D|z|t|r|n|N|gl|gl1|gl2|df|df1|df2|χ²|D²|R²)$/;

// Columnas en la escala de la variable (mínimo, mediana, percentiles): llevan
// decimales aunque todos sus valores sean enteros, para que la fila sea pareja.
// Lo mismo los estadísticos (EE, intervalos, t, F, tolerancia, VIF...).
const ESCALA = /^(minimo|maximo|mediana|moda|media|de|p\d+|valor_prueba|diferencia|suma|error_estandar|ee_\w+|ic_\w+|ip_\w+|tolerancia|vif|asimetria|curtosis|z_\w+|estadistico|t|f|d_cohen|b|beta|r|rho|w|d|ks|lilliefors|shapiro\w*)$/;
// Columnas que son proporciones y se escriben como porcentaje.
const PORCENTAJES = /^(porcentaje|tasa$|captura|varianza$|varianza_comun$|proporcion$|acumulada$|acierto|azar|sensibilidad|especificidad|precision$|retencion|participacion|casos_acumulados$|acuerdo$|margen_error$|proporcion_supuesta|proporcion_detectable|proporcion_recibio|diferencia_proporciones|efecto_minimo_proporcion|confianza$|potencia$|ajuste_juicio$)/;

// Columnas que no pasan de 1 (correlaciones, R², alfa, KMO...): APA las
// escribe sin cero inicial (.670). Solo si de verdad ningún valor pasa de 1.
const ACOTADOS = /^(r|rho|rho_a|r_\w+|r2|r2_\w+|alfa|alfa_cronbach|alfa_si_se_elimina|alfa_estandarizado|alfa_estandarizada|kmo|kmo_\w+|silueta|kappa|kappa_\w+|htmt|v_cramer|phi|eta|eta2|eta_cuadrada|omega|omega_\w+|omega2|tau|ari|rand_ajustado|correlacion|correlacion_\w+|fiabilidad_compuesta|rho_c|ave|auc|auc_\w+|f1|eta_parcial|q2_predict|estabilidad|silueta|silueta_\w+|autocorrelacion|autocorrelacion_parcial|gamma|delta|cumplimiento|lambda_wilks|estres|cfi|tli|rmsea|srmr|comunalidad|unicidad|carga|masa|inercia|valor_singular|cambio_r2|shapiro_w|lilliefors_d|probabilidad_media|probabilidad_minima|tolerancia|r1_residuos)$/;
const acotado = (columna, numeros) => ACOTADOS.test(columna) && numeros.length > 0 && numeros.every(v => Math.abs(v) <= 1);

function formatoDe(columna, valores) {
  if (valores.some(v => typeof v === 'boolean')) return 'logico';
  if (ENTEROS.has(columna)) return 'entero';
  if (PORCENTAJES.test(columna)) return 'porcentaje';
  if (columna === 'p' || columna === 'valor_p' || /^p_/.test(columna) || /_p$/.test(columna)) return 'p';
  if (valores.some(v => typeof v === 'string')) return 'texto';
  // Una columna en la que todo es entero (conteos, valores de una escala) se
  // escribe sin decimales.
  const numeros = valores.filter(v => typeof v === 'number');
  if (acotado(columna, numeros)) return 'acotado';
  if (!ESCALA.test(columna) && numeros.length > 0 && numeros.every(v => Number.isInteger(v))) return 'entero';
  return 'numero';
}

// En las tablas de dos columnas (medida, valor) cada fila tiene su formato:
// los grados de libertad y los casos son enteros, la p va como p y los
// aciertos como porcentaje.
function formatoMedida(medida, valor) {
  if (typeof valor !== 'number') return 'texto';
  if ((medida === 'poblacion' || medida === 'desviacion_supuesta') && Number.isInteger(valor)) return 'entero';
  if (ENTEROS.has(medida) || /^casos/.test(medida) || medida === 'variables' || medida === 'iteraciones' || medida === 'longitud' || medida === 'periodos' || /(^|_)gl\d?$/.test(medida) || /^(verdaderos|falsos)_/.test(medida)) return 'entero';
  if (PORCENTAJES.test(medida)) return 'porcentaje';
  if (medida === 'p' || /_p$/.test(medida) || /^p_/.test(medida)) return 'p';
  if (acotado(medida, [valor])) return 'acotado';
  // Un estadístico que vale justo 0 (el límite de un intervalo) lleva decimales.
  return 'numero';
}

// Columna con los datos de una variable de la base: los decimales que traen
// sus valores (hasta 3), sin adivinar por su nombre: una variable "t" o "p"
// no es un estadístico.
function formatoDato(valores) {
  const numeros = valores.filter(v => typeof v === 'number');
  if (numeros.length === 0) return 'texto';
  const decimales = Math.max(...numeros.map(v => (String(+v.toFixed(3)).split('.')[1] || '').length));
  return { decimales };
}

function formatear(valor, formato) {
  if (valor === null || valor === undefined) return '';
  if (formato?.decimales !== undefined) return typeof valor === 'number' ? numero(valor, formato.decimales) : String(valor);
  switch (formato) {
    case 'entero': return Number.isInteger(valor) ? entero(valor) : numero(valor, 2);
    case 'logico': return valor === true ? t('tabla.si') : '';
    case 'porcentaje': return porcentaje(valor);
    case 'p': return valorP(valor);
    case 'acotado': return numero(valor, 3).replace(/^(−?)0\./, '$1.');
    case 'texto': return String(valor);
    default: return typeof valor === 'number' ? numero(valor, 3) : String(valor);
  }
}

export function tituloColumna(id, propios = {}) {
  if (propios[id]) return local(propios[id]);
  const p = /^p(\d+)$/.exec(id);
  if (p) return t('col.percentil', { n: p[1] });
  const fn = /^(funcion|dimension|contribucion_a|calidad)_(\d+)$/.exec(id);
  if (fn) return t(`col.${fn[1]}_n`, { n: fn[2] });
  const texto = t(`col.${id}`);
  return texto === `col.${id}` ? rotulo(id) : texto;
}

// Columnas que se ocultan porque su casilla está desmarcada.
function columnasOcultas(spec, vista, presentacion, columnas) {
  const ocultas = new Set();
  if (!presentacion.mostrar_segun) return ocultas;
  const campo = (spec.secciones || []).flatMap(s => s.campos).find(c => c.id === presentacion.mostrar_segun);
  if (!campo) return ocultas;
  const marcadas = new Set(vista[campo.id] || []);
  for (const o of campo.opciones) {
    if (marcadas.has(o.valor)) continue;
    const gobernadas = o.columnas_patron
      ? columnas.filter(c => new RegExp(o.columnas_patron).test(c))
      : (o.columnas || [o.valor]);
    gobernadas.forEach(c => ocultas.add(c));
  }
  return ocultas;
}

function encabezado(texto) {
  return CURSIVAS.test(texto) ? el('i', {}, texto) : texto;
}

// Valores de texto que vienen del motor como códigos (student, welch,
// entre_grupos): se traducen con valor.<código> si existe.
const COLUMNAS_DE_CODIGOS = new Set(['medida', 'parametro', 'prueba', 'criterio', 'estadistico', 'fuente', 'muestra']);
function traducirValor(v, propios = {}, columna = null) {
  if (typeof v !== 'string') return v;
  if (propios[v]) return local(propios[v]);
  // El nombre de una variable de la base no pasa por el diccionario de la
  // interfaz (una variable "confianza" no es "Nivel de confianza").
  if (esVariable(v) && !COLUMNAS_DE_CODIGOS.has(columna)) return rotulo(v);
  // "estacion:2" → valor.estacion_n con n = 2.
  const conNumero = /^([a-z_]+):(.+)$/.exec(v);
  if (conNumero && t(`valor.${conNumero[1]}_n`) !== `valor.${conNumero[1]}_n`) return t(`valor.${conNumero[1]}_n`, { n: conNumero[2].replace(/^0\./, '.') });
  const texto = t(`valor.${v}`);
  return texto === `valor.${v}` ? rotulo(v) : texto;
}

function dibujarTabla({ titulo, columnas, filas, ocultas, repetidos = [], total = false, nota, propios = {}, vacia, traducir = [], destacar, enBlanco, valores = {}, sinDato = null, todoPorcentaje = false, conNo = [], acotadas = [], porcentajes = [], deLaBase = new Set(), deDatos = new Set(), literales = new Set(), perdidosEnValor = false }) {
  if (filas.length === 0) {
    return el('div', { class: 'tabla-apa' }, titulo ? el('div', { class: 'tabla-titulo' }, titulo) : null,
      el('p', { class: 'tabla-vacia' }, vacia || t('tabla.vacia')));
  }
  if (destacar) ocultas = new Set([...ocultas, destacar]);
  const iDestacar = destacar ? columnas.indexOf(destacar) : -1;
  const visibles = columnas.map((c, i) => ({ c, i })).filter(({ c }) => !ocultas.has(c));
  // Tablas de dos columnas (medida o parámetro, valor): formato por fila.
  const iMedida = columnas.indexOf('medida') >= 0 ? columnas.indexOf('medida') : columnas.indexOf('parametro');
  const iEstimacion = columnas.indexOf('estimacion');
  // todo_porcentaje: tablas cuyas columnas numéricas son todas proporciones
  // aunque se llamen como los grupos (respuesta múltiple por grupo).
  const formatos = visibles.map(({ c, i }) => {
    const col = filas.map(fila => fila[i]);
    if (deLaBase.has(i)) return formatoDato(col);
    const f = porcentajes.includes(c) && !deDatos.has(i) ? 'porcentaje' : (acotadas.includes(c) || acotadas.includes('*')) && col.every(v => typeof v !== 'number' || Math.abs(v) <= 1) && col.some(v => typeof v === 'number') ? 'acotado' : formatoDe(deDatos.has(i) ? '' : c, col);
    return todoPorcentaje && f !== 'texto' ? 'porcentaje' : f;
  });
  const cabeza = el('tr', {}, visibles.map(({ c }, k) => el('th', { class: formatos[k] === 'texto' ? 'texto' : '', title: c }, deLaBase.has(visibles[k].i) || deDatos.has(visibles[k].i) ? rotulo(c) : encabezado(tituloColumna(c, propios)))));
  const cuerpo = el('tbody');
  let anterior = null;
  filas.forEach(f => {
    const clave = repetidos.map(c => f[columnas.indexOf(c)]).join('\u0001');
    const nuevoBloque = repetidos.length > 0 && clave !== anterior;
    const clases = [nuevoBloque && anterior !== null ? 'inicio-bloque' : '', iDestacar >= 0 && f[iDestacar] === true ? 'destacada' : ''].join(' ').trim();
    const tr = el('tr', { class: clases || null });
    visibles.forEach(({ c, i }, k) => {
      let v = traducir.includes(c) && !literales.has(f[i]) ? traducirValor(f[i], valores, c) : rotulo(f[i]);
      const porFila = !deDatos.has(i) && ['valor', 'prueba', 'estimacion'].includes(c) && iMedida >= 0;
      let formato = porFila ? formatoMedida(f[iMedida], v) : formatos[k];
      // EE e intervalo de una fila acotada (proporción que cumplió) van igual que su estimación.
      if (!porFila && iMedida >= 0 && iEstimacion >= 0 && typeof v === 'number' && Math.abs(v) <= 1 && /^(error_estandar|ic_inferior|ic_superior|ic_wald_\w+|ic_wilson_\w+)$/.test(c) && formatoMedida(f[iMedida], f[iEstimacion]) === 'acotado') formato = 'acotado';
      let texto = formatear(v, formato);
      // con_no: columnas lógicas que dicen "No" en vez de quedar en blanco.
      if (v === false && conNo.includes(c)) texto = t('tabla.no');
      if (repetidos.includes(c) && !nuevoBloque) texto = '';
      if (enBlanco && enBlanco(c, v)) texto = '';
      // En Frecuencias, el renglón sin valor es el de los datos perdidos.
      if (perdidosEnValor && c === 'valor' && !porFila && (v === null || v === undefined)) texto = t('tabla.perdidos');
      else if (sinDato && (v === null || v === undefined) && formatos[k] !== 'texto') texto = sinDato;
      tr.append(el('td', { class: formatos[k] === 'texto' || (perdidosEnValor && c === 'valor' && !porFila) ? 'texto' : (formatos[k] === 'logico' ? 'logico' : '') }, texto));
    });
    anterior = clave;
    cuerpo.append(tr);
  });
  if (total) {
    const suma = i => filas.reduce((a, f) => a + (typeof f[i] === 'number' ? f[i] : 0), 0);
    const tr = el('tr', { class: 'total' });
    visibles.forEach(({ c, i }, k) => {
      let texto = '';
      if (k === 0) texto = t('tabla.total');
      else if (c === 'frecuencia') texto = entero(suma(i));
      else if (c === 'frecuencia_ponderada') { const s = suma(i); texto = Number.isInteger(Math.round(s * 1e9) / 1e9) ? entero(Math.round(s)) : numero(s, 3); }
      else if (c === 'porcentaje' || c === 'porcentaje_valido') texto = porcentaje(suma(i));
      tr.append(el('td', { class: k === 0 ? 'texto' : '' }, texto));
    });
    cuerpo.append(tr);
  }
  return el('div', { class: 'tabla-apa' },
    titulo ? el('div', { class: 'tabla-titulo' }, titulo) : null,
    el('table', {}, el('thead', {}, cabeza), cuerpo),
    nota ? el('div', { class: 'nota' }, nota) : null);
}

// Tabla de contingencia: el motor la manda larga (una fila por celda); aquí
// se arma cruzada, con las cifras que el usuario marcó en cada celda.
function dibujarCruzada(tb, p, vista, nota) {
  const [cFila, cColumna] = tb.columnas;
  const iF = 0, iC = 1;
  const filasV = [...new Set(tb.filas.map(f => f[iF]))];
  const columnasV = [...new Set(tb.filas.map(f => f[iC]))];
  const cifras = (vista[p.cruzada.mostrar_segun] || ['observada']);
  const idx = c => tb.columnas.indexOf(c);
  const celda = (fv, cv) => tb.filas.find(f => f[iF] === fv && f[iC] === cv);
  const obs = idx('observada');
  const totalFila = fv => tb.filas.filter(f => f[iF] === fv).reduce((a, f) => a + f[obs], 0);
  const totalColumna = cv => tb.filas.filter(f => f[iC] === cv).reduce((a, f) => a + f[obs], 0);
  const granTotal = tb.filas.reduce((a, f) => a + f[obs], 0);
  const cabeza1 = el('tr', {}, el('th', { class: 'texto' }, cFila), el('th', { class: 'texto' }, ''),
    el('th', { colspan: columnasV.length, class: 'centrado' }, cColumna), el('th', {}, ''));
  const cabeza2 = el('tr', {}, el('th', {}, ''), el('th', {}, ''), columnasV.map(cv => el('th', {}, String(cv))), el('th', {}, t('tabla.total')));
  const cuerpo = el('tbody');
  const formato = c => (c === 'observada' ? 'entero' : /^porcentaje/.test(c) ? 'porcentaje' : 'numero');
  const filasConTotal = [...filasV, null];
  filasConTotal.forEach(fv => {
    const lista = fv === null ? ['observada'] : cifras;
    lista.forEach((c, k) => {
      const tr = el('tr', { class: [k === 0 ? 'inicio-bloque' : '', fv === null ? 'total' : ''].join(' ').trim() || null });
      tr.append(el('td', { class: 'texto' }, k === 0 ? (fv === null ? t('tabla.total') : String(fv)) : ''),
        el('td', { class: 'texto subetiqueta' }, t(`col.${c}`)));
      for (const cv of columnasV) {
        const valor = fv === null ? totalColumna(cv) : celda(fv, cv)?.[idx(c)];
        tr.append(el('td', {}, formatear(valor, formato(c))));
      }
      tr.append(el('td', {}, c === 'observada' ? entero(fv === null ? granTotal : totalFila(fv)) : ''));
      cuerpo.append(tr);
    });
  });
  return el('div', { class: 'tabla-apa' }, el('div', { class: 'tabla-titulo' }, local(p.titulo)),
    el('table', {}, el('thead', {}, cabeza1, cabeza2), cuerpo), nota ? el('div', { class: 'nota' }, nota) : null);
}

function notaCasos(casos) {
  if (!casos) return null;
  if (casos.tratamiento === 'por_variable') return t('nota.por_variable', { total: entero(casos.total) });
  if (casos.tratamiento === 'pares') return t('nota.pares', { total: entero(casos.total) });
  return t('nota.casos', { usados: entero(casos.usados), total: entero(casos.total) });
}

function bloqueMensajes(lista, clase, titulo) {
  if (!lista || lista.length === 0) return null;
  return el('div', { class: clase }, el('h3', {}, titulo), el('ul', {}, lista.map(a => el('li', {}, mensaje(a)))));
}

// Texto de una nota del formulario, con los valores de la petición:
// {opcion:corte} pone el punto de corte elegido.
function notaConOpciones(texto, peticion) {
  if (!texto) return texto;
  return texto.replace(/\{opcion:([a-z_]+)\}/g, (_, o) => {
    const v = peticion?.opciones?.[o];
    return typeof v === 'number' ? (Number.isInteger(v) ? entero(v) : String(+v.toFixed(4))) : String(v ?? '');
  });
}

// Nota que depende de una opción: nota_segun = { opcion, valores: { valor: texto } }.
function notaSegunOpcion(ns, opciones, vista = {}) {
  if (!ns) return null;
  // solo_si: [casillas, [valores]]: la nota sale si alguna de esas casillas
  // está marcada (la del método de percentiles, si se muestran percentiles).
  if (ns.solo_si && !(vista[ns.solo_si[0]] || []).some(x => ns.solo_si[1].includes(x))) return null;
  const v = opciones?.[ns.opcion];
  return v === undefined || v === null ? null : local(ns.valores?.[v]) || null;
}

// Categoría de referencia de cada predictora de texto: la elegida o la
// primera en orden, que es la que usa el motor.
function notaReferencias(peticion, base) {
  if (!peticion || !base) return null;
  const porNombre = new Map(base.variables.map(v => [v.nombre, v]));
  const partes = [...(peticion.variables || []), ...(peticion.opciones?.bloque_2 || [])].map(n => porNombre.get(n)).filter(v => v && v.tipo === 'texto')
    .map(v => `${v.nombre} = ${peticion.opciones?.referencia?.[v.nombre] ?? v.categorias[0]}`);
  return partes.length ? t('nota.referencias', { lista: partes.join('; ') }) : null;
}

// Coeficientes: "zona: Residencial" en vez del nombre pegado del motor.
function terminosLegibles(tb) {
  const iT = tb.columnas.indexOf('termino'), iV = tb.columnas.indexOf('variable'), iC = tb.columnas.indexOf('categoria');
  if (iT < 0 || iV < 0 || iC < 0) return tb.filas;
  return tb.filas.map(f => {
    if (f[iC] === null || f[iC] === undefined) return f;
    const g = [...f];
    g[iT] = `${f[iV]}: ${f[iC]}`;
    return g;
  });
}

// Cargas pequeñas en blanco, como "suprimir coeficientes pequeños" de SPSS:
// suprimir = { si: [casillas, valor], patron, opcion } con el umbral elegido.
function celdasEnBlanco(p, vista, peticion, defecto) {
  if (!p.suprimir || !tablaVisible({ mostrar_si: p.suprimir.si }, vista)) return null;
  const umbral = peticion?.opciones?.[p.suprimir.opcion] ?? defecto;
  const patron = new RegExp(p.suprimir.patron);
  return (c, v) => patron.test(c) && typeof v === 'number' && Math.abs(v) < umbral;
}

// unir = { columnas: [desde, hacia], nombre, separador }: dos columnas en
// una ("SERV → SAT").
function unirColumnas(tb, u) {
  const idx = u.columnas.map(c => tb.columnas.indexOf(c));
  if (idx.some(i => i < 0)) return;
  tb.filas = tb.filas.map(f => [idx.map(i => f[i]).join(u.separador ?? ' → '), ...f.filter((_, i) => !idx.includes(i))]);
  tb.columnas = [u.nombre, ...tb.columnas.filter((_, i) => !idx.includes(i))];
}

// Matriz con la primera columna de nombres: se deja en blanco lo que queda
// arriba de la diagonal (Fornell-Larcker).
function soloTrianguloInferior(tb) {
  tb.filas = tb.filas.map((f, r) => f.map((v, j) => (j > r + 1 ? null : v)));
}

// ¿La tabla se ve? mostrar_si: [casillas, valor] la liga a una casilla.
function tablaVisible(p, vista) {
  if (!p.mostrar_si) return true;
  const [campo, valor] = p.mostrar_si;
  return (vista[campo] || []).includes(valor);
}

// Dibuja el resultado completo de un análisis. El contexto trae la petición
// y la base, para las notas que dependen de lo elegido.
export function dibujarResultado(resultado, spec, vista, contexto = {}) {
  const nodos = [];
  if (resultado.estado === 'interrumpido') return [el('p', { class: 'pendiente' }, t('resultados.interrumpido'))];
  if (resultado.estado !== 'ok') {
    nodos.push(bloqueMensajes(resultado.avisos, 'avisos error', t('aviso.titulo')));
    return nodos.filter(Boolean);
  }
  const presentacion = spec.resultados || {};
  const tablas = new Map((resultado.tablas || []).map(tb => [tb.id, { ...tb, columnas: [].concat(tb.columnas) }]));
  const tablasOriginales = new Map((resultado.tablas || []).map(tb => [tb.id, { ...tb, columnas: [].concat(tb.columnas) }]));
  const nota = notaCasos(resultado.casos);
  let notaPuesta = false;
  const orden = Object.keys(presentacion.tablas || {});
  const enOrden = [...tablas.values()].sort((a, b) =>
    (orden.indexOf(a.id) + 1 || 999) - (orden.indexOf(b.id) + 1 || 999));
  for (const tb of enOrden) {
    let p = presentacion.tablas?.[tb.id] || {};
    if (p.ocultar || !tablaVisible(p, vista)) continue;
    if (p.unir) unirColumnas(tb, p.unir);
    if (p.triangular) soloTrianguloInferior(tb);
    const ocultas = columnasOcultas(spec, vista, p, tb.columnas);
    (p.ocultar_columnas || []).forEach(c => ocultas.add(c));
    // segun_opcion: con cierto valor de una opción (Spearman) cambian los
    // títulos de columna, el título y la nota de la tabla, o se ocultan
    // columnas (el intervalo de r). distinto_de: la regla vale para
    // cualquier otro valor (grupos de ganancias que no son deciles ni
    // quintiles).
    let columnasPropias = p.columnas;
    // columnas_de_opcion: el título de la columna es la variable elegida en
    // esa opción (los factores del ANOVA).
    for (const [c, opcion] of Object.entries(p.columnas_de_opcion || {})) {
      const nombre = contexto.peticion?.opciones?.[opcion];
      if (nombre) columnasPropias = { ...(columnasPropias || {}), [c]: { es: rotulo(nombre), en: rotulo(nombre) } };
    }
    // con_predictoras: entre el caso y su pronóstico van las predictoras.
    // de_datos: columnas que el motor nombró como las variables, los grupos o
    // los constructos del usuario (posiciones, desde 1). Su título no se
    // traduce ni decide el formato de sus cifras.
    const deDatos = new Set([].concat(tb.de_datos ?? []).map(i => i - 1));
    const literales = new Set((p.nombres_de_opcion || []).map(o => contexto.peticion?.opciones?.[o]).filter(Boolean));
    const predictoras = new Set([...(contexto.peticion?.variables || []), ...(contexto.peticion?.opciones?.bloque_2 || [])]);
    const hasta = p.con_predictoras ? tb.columnas.indexOf('pronostico') : -1;
    const deLaBase = new Set(tb.columnas.map((c, i) => i).filter(i => i < hasta && predictoras.has(tb.columnas[i])));
    for (const regla of p.segun_opcion || []) {
      const v = contexto.peticion?.opciones?.[regla.opcion];
      if (regla.distinto_de ? regla.distinto_de.includes(v) : v !== regla.valor) continue;
      (regla.ocultar_columnas || []).forEach(c => ocultas.add(c));
      if (regla.columnas) columnasPropias = { ...(columnasPropias || {}), ...regla.columnas };
      // "nota": null quita la nota de la tabla.
      if ('titulo' in regla) p = { ...p, titulo: regla.titulo };
      if ('nota' in regla) p = { ...p, nota: regla.nota };
    }
    if (p.terminos) {
      tb.filas = terminosLegibles(tb);
      ocultas.add('variable');
      ocultas.add('categoria');
    }
    if (p.cruzada) {
      nodos.push(dibujarCruzada(tb, p, vista, notaPuesta ? null : nota));
    } else if (p.dividir_por) {
      const i = tb.columnas.indexOf(p.dividir_por);
      const grupos = [...new Set(tb.filas.map(f => f[i]))];
      ocultas.add(p.dividir_por);
      grupos.forEach((g, k) => nodos.push(dibujarTabla({
        titulo: local(p.titulo).replace('{grupo}', traducirValor(g, p.valores)), columnas: tb.columnas, deDatos, literales, perdidosEnValor: !!p.perdidos_en_valor,
        filas: tb.filas.filter(f => f[i] === g), ocultas, total: p.total, propios: columnasPropias, porcentajes: p.porcentajes || [], acotadas: p.acotadas || [],
        nota: k === grupos.length - 1 ? [notaPuesta ? null : nota, notaConOpciones(local(p.nota), contexto.peticion) || null, notaSegunOpcion(p.nota_segun, resultado.opciones, vista)].filter(Boolean).join(' ') || null : null
      })));
    } else {
      const suprimidas = celdasEnBlanco(p, vista, contexto.peticion, resultado.opciones?.[p.suprimir?.opcion]);
      // sin_dato: lo que se escribe en una celda que no se puede calcular
      // (por ejemplo, la precisión de una clase a la que no se asignó ningún
      // texto), con su nota solo si aparece.
      const iTexto = tb.columnas.map((c, j) => tb.filas.some(f => typeof f[j] === 'string'));
      const conHueco = p.sin_dato && tb.filas.some(f => f.some((v, j) => (v === null || v === undefined) && !iTexto[j] && !ocultas.has(tb.columnas[j])));
      const notas = [notaPuesta || p.sin_nota_casos ? null : nota, notaConOpciones(local(p.nota), contexto.peticion) || null,
        suprimidas ? notaConOpciones(local(p.suprimir.nota), contexto.peticion) : null,
        conHueco ? local(p.sin_dato.nota) : null,
        p.nota_referencias ? notaReferencias(contexto.peticion, contexto.base) : null,
        notaSegunOpcion(p.nota_segun, resultado.opciones, vista)].filter(Boolean).join(' ');
      nodos.push(dibujarTabla({
        titulo: notaConOpciones(local(p.titulo_segun?.valores?.[contexto.peticion?.opciones?.[p.titulo_segun.opcion]] ?? p.titulo), contexto.peticion) || tituloColumna(tb.id), columnas: tb.columnas, filas: tb.filas, ocultas,
        repetidos: (p.repetidos || []).filter(c => tb.columnas.includes(c) && tb.columnas.includes('grupo')),
        nota: notas || null, propios: columnasPropias, vacia: local(p.vacia) || null,
        traducir: p.traducir || [], destacar: p.destacar, valores: p.valores,
        enBlanco: suprimidas, sinDato: p.sin_dato ? '—' : null, todoPorcentaje: !!p.todo_porcentaje, conNo: p.con_no || [], acotadas: p.acotadas || [], porcentajes: p.porcentajes || [], deLaBase, deDatos, literales
      }));
      if (p.sin_nota_casos) continue;
    }
    notaPuesta = true;
  }
  // Los gráficos leen las tablas que se unieron o recortaron tal como llegaron.
  const paraGraficos = new Map([...tablas].map(([id, tb]) => {
    const p = presentacion.tablas?.[id] || {};
    return [id, p.unir || p.triangular ? tablasOriginales.get(id) : tb];
  }));
  const graficos = [];
  for (const g of resultado.graficos || []) {
    const p = presentacion.graficos?.[g.id] || {};
    if (p.mostrar_segun && !(vista[p.mostrar_segun] || []).includes(g.id)) continue;
    const dibujo = DIBUJOS[g.tipo];
    const tabla = paraGraficos.get(g.tabla);
    if (!dibujo || !tabla) continue;
    // La presentación puede completar el gráfico (agregar: { futuro: 'pronosticos' }).
    let datos = p.agregar ? { ...g, ...p.agregar } : g;
    // Un gráfico puede seguir lo elegido en la tabla (la tabla cruzada con el
    // porcentaje de la columna grafica ese porcentaje, con los ejes cambiados).
    const alt = p.alternativa;
    if (alt && (vista[alt.si[0]] || []).includes(alt.si[1])) {
      datos = { ...datos, y: alt.y };
      if (alt.intercambiar) datos = { ...datos, x: datos.color, color: datos.x };
    }
    const nodo = dibujo(datos, tabla, paraGraficos, contexto);
    if (nodo) graficos.push(nodo);
  }
  // El diagrama del modelo va antes que las tablas, como en SmartPLS.
  if (presentacion.graficos_arriba) nodos.unshift(...graficos); else nodos.push(...graficos);
  nodos.push(bloqueMensajes(resultado.avisos, 'avisos', t('aviso.titulo')));
  nodos.push(bloqueMensajes(resultado.interpretacion, 'interpretacion', t('interpretacion.titulo')));
  if (resultado.versiones) {
    nodos.push(el('div', { class: 'version' }, t('nota.version', { motor: resultado.versiones.motor, r: resultado.versiones.R })));
  }
  return nodos.filter(Boolean);
}
