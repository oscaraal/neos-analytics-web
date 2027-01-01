// NEOS Analytics: estado de la ventana y coordinación entre paneles.
import { Motor } from './motor.js';
import { cambiarIdioma, idiomaGuardado, idiomaActual, t, entero, mensaje, ponerRotulos } from './i18n.js';
import { el, avisoFlotante, retrasar } from './util.js';
import { leerArchivo, dibujarBienvenida, activarSoltar, Rejilla } from './datos.js';
import { cargarFormulario, estadoInicial, armarPeticion, loQueFalta, Formulario } from './formularios.js';
import { dibujarResultado } from './resultados.js';
import { iconoCinta } from './iconos.js';
import { EditorPaso, barraPasos } from './pasos.js';
import { abrirReporte, plataforma } from './reporte.js';
import { menuExportar, ponerAcciones, exportarResultadosWord } from './exportar.js';

const $ = id => document.getElementById(id);
const NOMBRE_BASE = 'base';

const app = {
  motor: null,
  motorListo: null,
  base: null,          // descripción de la base (describir_base)
  archivo: null,       // { nombre, bytes } del archivo abierto, para el proyecto
  menu: null,
  analisis: [],        // { id, tecnica, spec, estado, resultado, turno, nodo }
  activo: null,
  siguienteId: 1,
  pasos: [],           // pasos de datos (pasos.js), en orden
  estadosPasos: [],    // lo que dejó cada paso al aplicarse
  auxiliares: {},      // bases abiertas para unirlas: nombre -> { archivo, bytes }
  siguienteAuxiliar: 1
};

// ---------- Arranque ----------

async function iniciar() {
  await cambiarIdioma(idiomaGuardado());
  app.menu = await fetch(new URL('../tecnicas/menu.json', import.meta.url)).then(r => r.json());
  traducirEstaticos();
  dibujarCinta();
  dibujarPanelDatos();
  dibujarResultados();
  conectarEventos();
  app.motor = new Motor({ alAvanzar: clave => estadoMotor(t(clave), clave === 'arranque.listo' ? 'listo' : 'cargando', clave) });
  app.motorListo = app.motor.iniciar().then(() => {
    if (!window.crossOriginIsolated) estadoMotor(t('arranque.aislamiento'), 'listo', 'arranque.aislamiento');
  }).catch(e => {
    estadoMotor(t('arranque.error', { detalle: e.message }), 'error');
    throw e;
  });
  app.guardarProyecto = guardarProyecto;
  window.neos = app; // para las pruebas automáticas y la consola
}

let claveEstadoMotor = 'arranque.r';
function estadoMotor(texto, clase, clave) {
  if (clave) claveEstadoMotor = clave;
  const nodo = $('estado-motor');
  nodo.textContent = texto;
  nodo.className = clase;
  nodo.dataset.estado = clase;
}

// Mientras algún análisis calcula, la barra de abajo lo dice (un bootstrap
// largo puede tardar más de un minuto y el resultado anterior sigue a la vista).
function avisarOcupado() {
  if (!['arranque.listo', 'arranque.aislamiento'].includes(claveEstadoMotor)) return;
  const ocupado = app.analisis.some(x => x.calculando);
  estadoMotor(ocupado ? t('resultados.calculando') : t(claveEstadoMotor), ocupado ? 'cargando' : 'listo');
}

function traducirEstaticos() {
  document.querySelectorAll('[data-t]').forEach(n => { n.textContent = t(n.dataset.t); });
  document.querySelectorAll('[data-idioma]').forEach(b => b.setAttribute('aria-pressed', String(b.dataset.idioma === idiomaActual())));
  document.querySelector('nav.archivo').setAttribute('aria-label', t('nav.archivo'));
  $('menu-tecnicas').setAttribute('aria-label', t('nav.analisis'));
  $('btn-guardar-proyecto').disabled = !app.base;
  $('btn-cerrar-proyecto').disabled = !app.base;
  $('btn-ver-datos').disabled = !app.base;
  $('btn-exportar').disabled = !app.base;
  const soloDatos = document.querySelector('.area').classList.contains('solo-datos');
  $('btn-ver-datos').textContent = t(soloDatos ? 'archivo.ver_resultados' : 'archivo.ver_datos');
  $('btn-ver-datos').setAttribute('aria-pressed', String(soloDatos));
  $('btn-salir').hidden = plataforma().tipo !== 'escritorio';
  $('estado-base').textContent = app.base
    ? t(app.base.incluidas < app.base.filas ? 'base.resumen_filtro' : 'base.resumen',
      { nombre: app.archivo.nombre, filas: entero(app.base.filas), columnas: app.base.columnas, incluidas: entero(app.base.incluidas) })
    : t('base.ninguna');
  const estado = $('estado-motor').dataset.estado;
  if (estado && estado !== 'error') estadoMotor(t(claveEstadoMotor), estado);
}

// ---------- Cinta de análisis ----------

function dibujarCinta() {
  const cinta = $('menu-tecnicas');
  cinta.replaceChildren();
  const disponibles = new Set(app.menu.formularios);
  // Cada grupo mezcla técnicas y pasos de datos ("paso:x"); "-" es una línea.
  for (const grupo of app.menu.grupos) {
    const activo = grupo.tecnicas.some(x => x.startsWith('paso:') || disponibles.has(x));
    const boton = el('button', { class: 'cinta-boton' + (activo ? '' : ' inactivo'), type: 'button', 'aria-haspopup': 'menu', 'aria-expanded': 'false', 'data-grupo': grupo.id },
      iconoCinta(grupo.icono), t(`grupo.${grupo.id}`));
    const menu = el('div', { class: 'cinta-menu', role: 'menu', hidden: true });
    for (const entrada of grupo.tecnicas) {
      if (entrada === '-') { menu.append(el('hr', { class: 'menu-separador' })); continue; }
      if (entrada.startsWith('paso:')) {
        const tipo = entrada.slice(5);
        const item = el('button', { type: 'button', role: 'menuitem', 'data-paso': tipo }, el('span', {}, t('paso.tipo.' + tipo)));
        item.addEventListener('click', () => { cerrarMenus(); editarPaso(tipo, null); });
        menu.append(item);
        continue;
      }
      const lista = disponibles.has(entrada);
      const item = el('button', { type: 'button', role: 'menuitem', disabled: !lista, 'data-tecnica': entrada },
        el('span', {}, t(`tecnica.${entrada}`)), lista ? null : el('span', { class: 'etiqueta-proxima' }, t('menu.proximamente')));
      item.addEventListener('click', () => { cerrarMenus(); nuevoAnalisis(entrada); });
      menu.append(item);
    }
    boton.addEventListener('click', e => {
      e.stopPropagation();
      const abierto = !menu.hidden;
      cerrarMenus();
      if (!abierto) {
        menu.hidden = false; boton.setAttribute('aria-expanded', 'true');
        // Si el menú se sale por la derecha de la ventana, se abre hacia la izquierda.
        menu.classList.remove('a-la-izquierda');
        if (menu.getBoundingClientRect().right > document.documentElement.clientWidth - 4) menu.classList.add('a-la-izquierda');
      }
    });
    cinta.append(el('div', { class: 'cinta-grupo' }, boton, menu));
  }
}

function cerrarMenus() {
  document.querySelectorAll('.cinta-menu').forEach(m => { m.hidden = true; });
  document.querySelectorAll('.cinta-boton, .menu-barra > button, .submenu > button').forEach(b => b.setAttribute('aria-expanded', 'false'));
}

// Menús de la barra superior (Ejemplos, Exportar): se arman al abrirlos.
function menuBarra(boton, menu, armar) {
  boton.addEventListener('click', async e => {
    e.stopPropagation();
    const abierto = !menu.hidden;
    cerrarMenus();
    if (abierto) return;
    menu.replaceChildren(...await armar());
    menu.hidden = false;
    boton.setAttribute('aria-expanded', 'true');
  });
}

function itemMenu(texto, alPulsar, atributos = {}) {
  const item = el('button', { type: 'button', role: 'menuitem', ...atributos }, el('span', {}, texto));
  item.addEventListener('click', () => { cerrarMenus(); alPulsar(); });
  return item;
}

// ---------- Bases de ejemplo ----------
// Bases simuladas de las materias, incluidas en el programa (ejemplos/).

async function armarEjemplos() {
  app.ejemplos = app.ejemplos || await fetch(new URL('../ejemplos/indice.json', import.meta.url)).then(r => r.json()).catch(() => ({ bases: [] }));
  const nodos = [];
  let grupo = null;
  for (const b of app.ejemplos.bases) {
    if (b.materia !== grupo) { grupo = b.materia; nodos.push(el('div', { class: 'grupo-menu' }, b.materia)); }
    const titulo = b.titulo[idiomaActual()] || b.titulo.es;
    nodos.push(itemMenu(titulo, () => abrirEjemplo(b), { 'data-ejemplo': b.archivo, title: b.descripcion?.[idiomaActual()] || b.descripcion?.es || '' }));
  }
  if (!nodos.length) nodos.push(el('div', { class: 'grupo-menu' }, t('ejemplos.ninguno')));
  return nodos;
}

async function abrirEjemplo(b) {
  const r = await fetch(new URL(`../ejemplos/${b.archivo}`, import.meta.url));
  if (!r.ok) { avisoFlotante(t('datos.error_lectura', { detalle: b.archivo }), 5000); return; }
  await abrirDatos(new File([await r.arrayBuffer()], b.archivo));
}

// ---------- Ver datos, cerrar proyecto, salir ----------

// La base a toda la ventana, en cualquier momento; otra vez, de vuelta a los resultados.
function verDatos(mostrar) {
  if (!app.base) return;
  const area = document.querySelector('.area');
  const solo = mostrar ?? !area.classList.contains('solo-datos');
  if (solo) cerrarOpciones();
  area.classList.toggle('solo-datos', solo);
  traducirEstaticos();
}

function cerrarProyecto() {
  if (!app.base) return;
  if ((app.analisis.length > 0 || app.pasos.length > 0) && !window.confirm(t('proyecto.cerrar_pregunta'))) return;
  app.analisis.forEach(a => { if (a.calculando) app.motor.detenerSiEs(a.id); });
  app.base = null; ponerRotulos([]); app.archivo = null; app.analisis = []; app.activo = null;
  app.pasos = []; app.estadosPasos = []; app.auxiliares = {};
  app.rejilla = null; app.nodoRejilla = null; app.nodoPasos = null;
  document.querySelector('.area').classList.remove('solo-datos');
  cerrarOpciones();
  dibujarPanelDatos();
  dibujarResultados();
  traducirEstaticos();
  avisarOcupado();
}

// Solo en la app de escritorio: cerrar la ventana termina el programa (si
// hay análisis, la app pregunta antes).
function salir() { window.close(); }

// ---------- Datos ----------

function dibujarPanelDatos() {
  const vista = $('vista-datos');
  if (!app.base) {
    dibujarBienvenida(vista, { alAbrir: () => $('entrada-datos').click(), alSoltar: abrirDatos });
  } else {
    app.nodoRejilla = app.nodoRejilla || el('div', { class: 'rejilla-marco' });
    app.nodoPasos = app.nodoPasos || el('div', { class: 'pasos-marco' });
    app.rejilla = app.rejilla || new Rejilla(app.nodoRejilla, app.motor);
    vista.replaceChildren(app.nodoPasos, app.nodoRejilla);
    dibujarBarraPasos();
    app.rejilla.mostrar(app.base);
  }
}

function dibujarBarraPasos() {
  if (!app.nodoPasos) return;
  const barra = barraPasos(app.pasos, app.estadosPasos, {
    alEditar: i => editarPaso(app.pasos[i].tipo, i),
    alQuitar: i => cambiarPasos(app.pasos.filter((_, j) => j !== i)),
    alSubir: i => { const p = app.pasos.slice(); [p[i - 1], p[i]] = [p[i], p[i - 1]]; cambiarPasos(p); }
  });
  app.nodoPasos.replaceChildren(...(barra ? [barra] : []));
}

// ---------- Pasos de datos ----------

async function editarPaso(tipo, indice) {
  if (!app.base) { avisoFlotante(t('menu.sin_datos')); return; }
  // Un paso se edita con las variables que había antes de él (Agregar casos
  // cambia la base entera; un cálculo posterior no debe aparecer en la lista).
  let base = app.base;
  if (indice !== null) {
    const r = await app.motor.baseAntes(NOMBRE_BASE, app.pasos.slice(0, indice)).catch(() => null);
    if (r?.estado === 'ok') {
      base = r.valor;
      base.variables = [].concat(base.variables ?? []);
      base.variables.forEach(v => { v.categorias = [].concat(v.categorias ?? []); v.etiquetas = [].concat(v.etiquetas ?? []); });
    }
  }
  document.querySelector('.area').classList.remove('solo-datos');
  app.activo = null;
  document.querySelectorAll('.analisis.activo').forEach(n => n.classList.remove('activo'));
  ajustarAnchos();
  $('vista-datos').hidden = true;
  $('vista-opciones').hidden = false;
  const editor = new EditorPaso($('vista-opciones'), {
    motor: app.motor,
    nombreBase: NOMBRE_BASE,
    alCancelar: cerrarOpciones,
    cargarAuxiliar: cargarAuxiliar,
    alAplicar: async paso => {
      const nuevos = app.pasos.slice();
      if (indice === null) nuevos.push(paso); else nuevos[indice] = paso;
      const problema = await cambiarPasos(nuevos);
      if (!problema) cerrarOpciones();
      return problema;
    }
  });
  editor.mostrar(tipo, indice === null ? null : app.pasos[indice], base);
  app.editorPaso = editor;
}

async function cargarAuxiliar(archivo) {
  await app.motorListo;
  const { bytes } = await leerArchivo(archivo);
  const nombre = `aux_${app.siguienteAuxiliar++}`;
  const r = await app.motor.cargarArchivo(nombre, archivo.name, bytes);
  if (r.estado !== 'ok') throw new Error(r.avisos.map(mensaje).join(' '));
  app.auxiliares[nombre] = { archivo: archivo.name, bytes };
  return { nombre, descripcion: r.valor };
}

// Rehace la base con la lista nueva de pasos. Si un paso falla, la lista
// queda como estaba y se devuelve el error para mostrarlo en el formulario.
async function cambiarPasos(nuevos, { recalcular = true } = {}) {
  await app.motorListo;
  const r = await app.motor.aplicarPasos(NOMBRE_BASE, nuevos);
  if (r.estado !== 'ok') return r.avisos.map(mensaje).join(' ');
  const estados = [].concat(r.valor.pasos ?? []);
  const fallo = estados.findIndex(x => x.estado !== 'ok');
  if (fallo >= 0) {
    const problema = estados[fallo].avisos.map(mensaje).join(' ');
    if (nuevos !== app.pasos) await cambiarPasos(app.pasos, { recalcular: false });
    return problema;
  }
  app.pasos = nuevos;
  app.estadosPasos = estados;
  ponerBase(r.valor.base);
  dibujarPanelDatos();
  // Las variables que habían guardado los análisis se vuelven a agregar al recalcular.
  app.analisis.forEach(a => { a.guardadas = []; });
  if (recalcular) for (const a of app.analisis) await calcular(a);
  return null;
}

async function abrirDatos(archivo) {
  if (!archivo) return;
  if ((app.analisis.length > 0 || app.pasos.length > 0) && !window.confirm(t('datos.reemplazar'))) return;
  const vista = $('vista-datos');
  vista.replaceChildren(el('div', { class: 'bienvenida' }, el('p', { class: 'calculando' }, t('datos.cargando', { archivo: archivo.name }))));
  try {
    await app.motorListo;
    const { bytes, recodificado } = await leerArchivo(archivo);
    app.pasos = []; app.estadosPasos = []; app.auxiliares = {};
    await cargarBase(archivo.name, bytes);
    app.analisis = [];
    app.activo = null;
    cerrarOpciones();
    dibujarResultados();
    if (recodificado) avisoFlotante(t('datos.recodificado'), 6000);
  } catch (e) {
    avisoFlotante(t('datos.error_lectura', { detalle: e.message }), 6000);
    dibujarPanelDatos();
  }
}

async function cargarBase(nombreArchivo, bytes) {
  const r = await app.motor.cargarArchivo(NOMBRE_BASE, nombreArchivo, bytes);
  if (r.estado !== 'ok') {
    throw new Error(r.avisos.map(mensaje).join(' '));
  }
  app.archivo = { nombre: nombreArchivo, bytes };
  ponerBase(r.valor);
  ajustarAnchos();
  dibujarPanelDatos();
}

function ponerBase(descripcion) {
  // Con jsonlite un vector de un solo elemento llega sin corchetes.
  descripcion.variables = [].concat(descripcion.variables ?? []);
  descripcion.variables.forEach(v => { v.categorias = [].concat(v.categorias ?? []); v.etiquetas = [].concat(v.etiquetas ?? []); });
  app.base = descripcion;
  ponerRotulos(descripcion.variables);
  traducirEstaticos();
}

// Variables que un análisis agrega a la base (pronósticos, propensión,
// grupo pronosticado), como "Agregar a los datos" en JASP: entran cuando el
// resultado las trae y salen cuando el usuario apaga la opción o quita el
// análisis.
async function sincronizarVariables(a, nuevas) {
  const nombres = nuevas.map(v => v.nombre);
  const sobran = (a.guardadas || []).filter(n => !nombres.includes(n));
  let descripcion = null;
  if (sobran.length) {
    const r = await app.motor.quitar(NOMBRE_BASE, sobran);
    if (r.estado === 'ok') descripcion = r.valor;
  }
  if (nuevas.length) {
    const r = await app.motor.incorporar(NOMBRE_BASE, nuevas);
    if (r.estado === 'ok') descripcion = r.valor;
    else avisoFlotante(r.avisos.map(mensaje).join(' '), 6000);
  }
  a.guardadas = nombres;
  if (!descripcion) return;
  ponerBase(descripcion);
  if (app.rejilla) app.rejilla.mostrar(app.base);
  if (app.formulario && app.activo !== null) app.formulario.actualizarBase(app.base);
}

// ---------- Análisis ----------

async function nuevoAnalisis(tecnica) {
  const spec = await cargarFormulario(tecnica);
  if (!spec) return;
  if (!app.base && !spec.sin_datos) { avisoFlotante(t('menu.sin_datos')); return; }
  const a = { id: app.siguienteId++, tecnica, spec, estado: estadoInicial(spec), resultado: null, turno: 0 };
  // recordar: opciones que un análisis nuevo toma del último de la misma
  // técnica en la sesión (el método y la rotación del factorial).
  const previo = app.recordados?.[tecnica];
  if (previo) for (const id of spec.recordar || []) if (id in previo) a.estado.valores[id] = structuredClone(previo[id]);
  app.analisis.push(a);
  dibujarResultados();
  editar(a.id);
  // Una técnica sin datos (la calculadora de tamaño de muestra) da su
  // resultado desde que se abre, con los valores por omisión.
  if (spec.sin_datos) calcular(a);
  // Un análisis nuevo se ve desde su título.
  a.nodo?.scrollIntoView({ block: 'start' });
}

function editar(id) {
  const a = app.analisis.find(x => x.id === id);
  if (!a) return;
  if (document.querySelector('.area').classList.contains('solo-datos')) verDatos(false);
  app.activo = id;
  ajustarAnchos();
  $('vista-datos').hidden = true;
  $('vista-opciones').hidden = false;
  app.formulario = app.formulario || new Formulario($('vista-opciones'), {
    alCambiar: ({ recalcular }) => {
      const actual = app.analisis.find(x => x.id === app.activo);
      if (!actual) return;
      if (recalcular) calcularPronto(actual); else pintarAnalisis(actual);
    },
    alCerrar: cerrarOpciones
  });
  app.formulario.mostrar(a.spec, a.estado, app.base, t(`tecnica.${a.tecnica}`));
  document.querySelectorAll('.analisis').forEach(n => n.classList.toggle('activo', Number(n.dataset.id) === id));
  a.nodo?.scrollIntoView({ block: 'nearest', behavior: 'smooth' });
}

function cerrarOpciones() {
  app.activo = null;
  ajustarAnchos();
  $('vista-opciones').hidden = true;
  $('vista-datos').hidden = false;
  document.querySelectorAll('.analisis.activo').forEach(n => n.classList.remove('activo'));
}

function quitarAnalisis(id) {
  const a = app.analisis.find(x => x.id === id);
  if (a?.calculando) app.motor.detenerSiEs(a.id);
  if (a?.guardadas?.length) sincronizarVariables(a, []);
  app.analisis = app.analisis.filter(x => x.id !== id);
  if (app.activo === id) cerrarOpciones();
  dibujarResultados();
  avisarOcupado();
}

const pendientes = new Map();
function calcularPronto(a) {
  clearTimeout(pendientes.get(a.id));
  pendientes.set(a.id, setTimeout(() => calcular(a), 250));
}

async function calcular(a) {
  const peticion = armarPeticion(a.spec, a.estado, app.base);
  if (a.spec.recordar?.length) {
    app.recordados = app.recordados || {};
    app.recordados[a.tecnica] = Object.fromEntries(a.spec.recordar.map(id => [id, structuredClone(a.estado.valores[id])]));
  }
  const turno = ++a.turno;
  // Lo que se estaba calculando para este análisis ya no sirve.
  if (a.calculando) app.motor.detenerSiEs(a.id);
  if (!peticion) { a.resultado = null; a.peticion = null; a.calculando = false; pintarAnalisis(a); avisarOcupado(); return; }
  a.calculando = true;
  pintarAnalisis(a);
  avisarOcupado();
  try {
    await app.motorListo;
    let r = await app.motor.ejecutar(peticion, a.spec.paquetes || [], a.id);
    if (turno !== a.turno) return; // llegó otra petición más nueva
    // Una interrupción pedida para la petición anterior puede alcanzar a esta
    // si aquella ya había terminado: se repite una vez.
    if (r.estado === 'interrumpido') r = await app.motor.ejecutar(peticion, a.spec.paquetes || [], a.id);
    if (turno !== a.turno) return;
    // Algunas técnicas siempre devuelven sus variables (el grupo de cada
    // caso); solo entran a la base si el interruptor "guardar_si" está prendido.
    const guardar = !a.spec.guardar_si || a.estado.valores[a.spec.guardar_si] === true;
    if (r.estado === 'ok') await sincronizarVariables(a, guardar ? (r.variables_nuevas || []) : []);
    if (turno !== a.turno) return;
    a.resultado = r;
    a.peticion = peticion;
  } catch (e) {
    if (turno !== a.turno) return;
    a.resultado = { estado: 'error', avisos: [{ clave: 'motor.error_interno', valores: { detalle: e.message } }] };
  }
  a.calculando = false;
  pintarAnalisis(a);
  avisarOcupado();
}

// ---------- Resultados ----------

// Como en JASP: sin análisis, la base ocupa casi toda la ventana; con
// análisis, el panel izquierdo se angosta para dejar ver los resultados.
// Si el usuario movió el divisor, se respeta su ancho.
function ajustarAnchos() {
  if (app.anchoElegido) return;
  // Un modelo de ecuaciones estructurales se dibuja: el lienzo pide espacio.
  const dibujo = app.activo !== null && app.analisis.find(a => a.id === app.activo)?.spec.modelo;
  const ancho = app.analisis.length === 0 && app.base ? `${Math.round(window.innerWidth * 0.62)}px`
    : dibujo ? `${Math.max(440, Math.min(860, Math.round(window.innerWidth * 0.55)))}px` : '440px';
  document.documentElement.style.setProperty('--ancho-izquierdo', ancho);
}

function dibujarResultados() {
  ajustarAnchos();
  const panel = $('panel-resultados');
  panel.replaceChildren();
  if (app.analisis.length === 0) {
    panel.append(el('div', { class: 'resultados-vacio' }, t('resultados.vacio')));
    return;
  }
  for (const a of app.analisis) {
    a.nodo = el('article', { class: 'analisis' + (a.id === app.activo ? ' activo' : ''), 'data-id': a.id });
    panel.append(a.nodo);
    pintarAnalisis(a);
  }
}

function pintarAnalisis(a) {
  if (!a.nodo) return;
  const titulo = el('h2', { title: t('resultados.editar') }, t(`tecnica.${a.tecnica}`));
  titulo.addEventListener('click', () => editar(a.id));
  const botonEditar = el('button', { class: 'accion', type: 'button' }, t('resultados.editar'));
  botonEditar.addEventListener('click', () => editar(a.id));
  const botonWord = el('button', { class: 'accion', type: 'button', 'data-exportar': 'analisis-word', title: t('exportar.analisis_word_ayuda'), disabled: !a.resultado || a.resultado.estado !== 'ok' }, t('exportar.analisis_word'));
  botonWord.addEventListener('click', () => exportarResultadosWord(app, a.id));
  const botonQuitar = el('button', { class: 'accion', type: 'button', 'aria-label': t('resultados.quitar'), title: t('resultados.quitar') }, '✕');
  botonQuitar.addEventListener('click', () => quitarAnalisis(a.id));
  const cuerpo = el('div', { class: 'analisis-cuerpo' + (a.calculando && a.resultado ? ' actualizando' : '') });
  if (a.resultado && a.calculando) cuerpo.append(el('div', { class: 'calculando' }, t('resultados.calculando')));
  if (a.resultado) cuerpo.append(...dibujarResultado(a.resultado, a.spec, a.estado.vista, { peticion: a.peticion, base: app.base, modelo: a.estado.modelo }));
  else if (a.calculando) cuerpo.append(el('div', { class: 'calculando' }, t('resultados.calculando')));
  else {
    // Qué falta: las variables, o las opciones obligatorias sin valor (el
    // margen del valor de vida), para que el usuario sepa qué llenar.
    const falta = loQueFalta(a.spec, a.estado);
    cuerpo.append(el('p', { class: 'pendiente' }, falta.variables.length || !falta.opciones.length
      ? t('resultados.falta_variables') : t('resultados.falta_opciones', { lista: falta.opciones.join(', ') })));
  }
  if (a.resultado?.estado === 'ok') ponerAcciones(cuerpo);
  a.nodo.replaceChildren(el('div', { class: 'analisis-cabecera' }, titulo, el('div', { class: 'analisis-acciones' }, botonEditar, botonWord, botonQuitar)), cuerpo);
}

// ---------- Proyecto (.neos) ----------
// Un solo archivo JSON con la base original y lo elegido en cada análisis,
// como el .jasp de JASP. Al abrirlo los resultados se recalculan.

function aBase64(bytes) {
  let s = '';
  for (let i = 0; i < bytes.length; i += 0x8000) s += String.fromCharCode(...bytes.subarray(i, i + 0x8000));
  return btoa(s);
}
function deBase64(texto) {
  const s = atob(texto);
  const b = new Uint8Array(s.length);
  for (let i = 0; i < s.length; i++) b[i] = s.charCodeAt(i);
  return b;
}

function guardarProyecto() {
  if (!app.base) return;
  const proyecto = {
    formato: 'neos-analytics-proyecto',
    version: 2,
    guardado: new Date().toISOString(),
    idioma: idiomaActual(),
    base: { archivo: app.archivo.nombre, contenido: aBase64(app.archivo.bytes) },
    // Bases abiertas para unirlas, solo las que usa algún paso.
    auxiliares: Object.fromEntries(Object.entries(app.auxiliares)
      .filter(([nombre]) => app.pasos.some(p => p.base === nombre))
      .map(([nombre, a]) => [nombre, { archivo: a.archivo, contenido: aBase64(a.bytes) }])),
    pasos: app.pasos,
    analisis: app.analisis.map(a => ({ tecnica: a.tecnica, estado: a.estado }))
  };
  const blob = new Blob([JSON.stringify(proyecto)], { type: 'application/json' });
  const enlace = el('a', { href: URL.createObjectURL(blob), download: app.archivo.nombre.replace(/\.[^.]+$/, '') + '.neos' });
  document.body.append(enlace);
  enlace.click();
  setTimeout(() => { URL.revokeObjectURL(enlace.href); enlace.remove(); }, 1000);
}

async function abrirProyecto(archivo) {
  if (!archivo) return;
  let proyecto;
  try {
    proyecto = JSON.parse(await archivo.text());
    if (proyecto.formato !== 'neos-analytics-proyecto') throw new Error();
  } catch {
    avisoFlotante(t('proyecto.error'));
    return;
  }
  try {
    await app.motorListo;
    app.pasos = []; app.estadosPasos = []; app.auxiliares = {};
    await cargarBase(proyecto.base.archivo, deBase64(proyecto.base.contenido));
    for (const [nombre, a] of Object.entries(proyecto.auxiliares || {})) {
      const bytes = deBase64(a.contenido);
      const r = await app.motor.cargarArchivo(nombre, a.archivo, bytes);
      if (r.estado !== 'ok') throw new Error(r.avisos.map(mensaje).join(' '));
      app.auxiliares[nombre] = { archivo: a.archivo, bytes };
      app.siguienteAuxiliar = Math.max(app.siguienteAuxiliar, Number(nombre.replace('aux_', '')) + 1 || 1);
    }
    if ((proyecto.pasos || []).length) {
      const problema = await cambiarPasos(proyecto.pasos, { recalcular: false });
      if (problema) avisoFlotante(problema, 8000);
    }
  } catch (e) {
    avisoFlotante(t('datos.error_lectura', { detalle: e.message }), 6000);
    return;
  }
  app.analisis = [];
  cerrarOpciones();
  for (const guardado of proyecto.analisis) {
    const spec = await cargarFormulario(guardado.tecnica);
    if (!spec) continue;
    // Un proyecto de una versión anterior no trae los campos nuevos: esos
    // quedan con su valor de fábrica.
    const nuevo = estadoInicial(spec), viejo = guardado.estado || {};
    const estado = { ...nuevo, ...viejo };
    for (const parte of ['campos', 'valores', 'vista']) estado[parte] = { ...nuevo[parte], ...viejo[parte] };
    app.analisis.push({ id: app.siguienteId++, tecnica: guardado.tecnica, spec, estado, resultado: null, turno: 0 });
  }
  dibujarResultados();
  // Uno tras otro: un análisis puede usar la variable que guardó el anterior.
  for (const a of app.analisis) await calcular(a);
}

// ---------- Eventos de la ventana ----------

function conectarEventos() {
  // Menú Archivo: abrir datos, ejemplos (submenú) y proyecto.
  $('btn-archivo').addEventListener('click', e => {
    e.stopPropagation();
    const menu = $('menu-archivo');
    const abierto = !menu.hidden;
    cerrarMenus();
    if (abierto) return;
    menu.hidden = false;
    $('btn-archivo').setAttribute('aria-expanded', 'true');
  });
  $('menu-archivo').addEventListener('click', e => {
    if (e.target.closest('#btn-ejemplos, #menu-ejemplos')) return;
    if (e.target.closest('button')) cerrarMenus();
  });
  $('btn-ejemplos').addEventListener('click', async e => {
    e.stopPropagation();
    const lista = $('menu-ejemplos');
    if (!lista.hidden) { lista.hidden = true; $('btn-ejemplos').setAttribute('aria-expanded', 'false'); return; }
    lista.replaceChildren(...await armarEjemplos());
    lista.hidden = false;
    $('btn-ejemplos').setAttribute('aria-expanded', 'true');
  });
  $('btn-abrir').addEventListener('click', () => $('entrada-datos').click());
  $('entrada-datos').addEventListener('change', e => { abrirDatos(e.target.files[0]); e.target.value = ''; });
  $('btn-abrir-proyecto').addEventListener('click', () => $('entrada-proyecto').click());
  $('entrada-proyecto').addEventListener('change', e => { abrirProyecto(e.target.files[0]); e.target.value = ''; });
  $('btn-guardar-proyecto').addEventListener('click', guardarProyecto);
  $('btn-cerrar-proyecto').addEventListener('click', cerrarProyecto);
  $('btn-ver-datos').addEventListener('click', () => verDatos());
  $('btn-salir').addEventListener('click', salir);
  $('btn-reportar').addEventListener('click', () => abrirReporte(app));
  menuBarra($('btn-exportar'), $('menu-exportar'), () => menuExportar(app, itemMenu));
  document.addEventListener('click', cerrarMenus);
  document.addEventListener('keydown', e => { if (e.key === 'Escape') cerrarMenus(); });
  document.querySelectorAll('[data-idioma]').forEach(b => b.addEventListener('click', async () => {
    await cambiarIdioma(b.dataset.idioma);
    traducirEstaticos();
    dibujarCinta();
    if (!app.base) dibujarPanelDatos();
    else app.rejilla?.mostrar(app.base);
    dibujarResultados();
    const activo = app.analisis.find(x => x.id === app.activo);
    if (activo) app.formulario.mostrar(activo.spec, activo.estado, app.base, t(`tecnica.${activo.tecnica}`));
  }));
  activarSoltar($('panel-resultados'), abrirDatos);
  window.addEventListener('resize', retrasar(ajustarAnchos, 150));
  // Con análisis abiertos, cerrar o recargar la pestaña pide confirmación
  // (el navegador pone su propio texto).
  window.addEventListener('beforeunload', e => {
    if (app.analisis.length === 0) return;
    e.preventDefault();
    e.returnValue = '';
  });
  // Divisor entre paneles.
  const divisor = $('divisor');
  divisor.addEventListener('pointerdown', e => {
    divisor.setPointerCapture(e.pointerId);
    const mover = ev => {
      app.anchoElegido = true;
      const ancho = Math.min(Math.max(ev.clientX, 300), window.innerWidth - 360);
      document.documentElement.style.setProperty('--ancho-izquierdo', `${ancho}px`);
    };
    divisor.addEventListener('pointermove', mover);
    divisor.addEventListener('pointerup', () => divisor.removeEventListener('pointermove', mover), { once: true });
  });
}

iniciar();
