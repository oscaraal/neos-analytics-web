// NEOS Analytics: estado de la ventana y coordinación entre paneles.
import { Motor } from './motor.js';
import { cambiarIdioma, idiomaGuardado, idiomaActual, t, entero, mensaje } from './i18n.js';
import { el, avisoFlotante, retrasar } from './util.js';
import { leerArchivo, dibujarBienvenida, activarSoltar, Rejilla } from './datos.js';
import { cargarFormulario, estadoInicial, armarPeticion, loQueFalta, Formulario } from './formularios.js';
import { dibujarResultado } from './resultados.js';
import { iconoCinta } from './iconos.js';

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
  siguienteId: 1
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
  $('estado-base').textContent = app.base
    ? t('base.resumen', { nombre: app.archivo.nombre, filas: entero(app.base.filas), columnas: app.base.columnas })
    : t('base.ninguna');
  const estado = $('estado-motor').dataset.estado;
  if (estado && estado !== 'error') estadoMotor(t(claveEstadoMotor), estado);
}

// ---------- Cinta de análisis ----------

function dibujarCinta() {
  const cinta = $('menu-tecnicas');
  cinta.replaceChildren();
  const disponibles = new Set(app.menu.formularios);
  for (const grupo of app.menu.grupos) {
    const activo = grupo.tecnicas.some(x => disponibles.has(x));
    const boton = el('button', { class: 'cinta-boton' + (activo ? '' : ' inactivo'), type: 'button', 'aria-haspopup': 'menu', 'aria-expanded': 'false' },
      iconoCinta(grupo.icono), t(`grupo.${grupo.id}`));
    const menu = el('div', { class: 'cinta-menu', role: 'menu', hidden: true });
    for (const tecnica of grupo.tecnicas) {
      const lista = disponibles.has(tecnica);
      const item = el('button', { type: 'button', role: 'menuitem', disabled: !lista, 'data-tecnica': tecnica },
        el('span', {}, t(`tecnica.${tecnica}`)), lista ? null : el('span', { class: 'etiqueta-proxima' }, t('menu.proximamente')));
      item.addEventListener('click', () => { cerrarMenus(); nuevoAnalisis(tecnica); });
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
  document.querySelectorAll('.cinta-boton').forEach(b => b.setAttribute('aria-expanded', 'false'));
}

// ---------- Datos ----------

function dibujarPanelDatos() {
  const vista = $('vista-datos');
  if (!app.base) {
    dibujarBienvenida(vista, { alAbrir: () => $('entrada-datos').click(), alSoltar: abrirDatos });
  } else {
    app.rejilla = app.rejilla || new Rejilla(vista, app.motor);
    app.rejilla.mostrar(app.base);
  }
}

async function abrirDatos(archivo) {
  if (!archivo) return;
  if (app.analisis.length > 0 && !window.confirm(t('datos.reemplazar'))) return;
  const vista = $('vista-datos');
  vista.replaceChildren(el('div', { class: 'bienvenida' }, el('p', { class: 'calculando' }, t('datos.cargando', { archivo: archivo.name }))));
  try {
    await app.motorListo;
    const { bytes, recodificado } = await leerArchivo(archivo);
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
  descripcion.variables.forEach(v => { v.categorias = [].concat(v.categorias ?? []); });
  app.base = descripcion;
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
  if (!app.base) { avisoFlotante(t('menu.sin_datos')); return; }
  const spec = await cargarFormulario(tecnica);
  if (!spec) return;
  const a = { id: app.siguienteId++, tecnica, spec, estado: estadoInicial(spec), resultado: null, turno: 0 };
  app.analisis.push(a);
  dibujarResultados();
  editar(a.id);
  // Un análisis nuevo se ve desde su título.
  a.nodo?.scrollIntoView({ block: 'start' });
}

function editar(id) {
  const a = app.analisis.find(x => x.id === id);
  if (!a) return;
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
  a.nodo.replaceChildren(el('div', { class: 'analisis-cabecera' }, titulo, el('div', { class: 'analisis-acciones' }, botonEditar, botonQuitar)), cuerpo);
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
    version: 1,
    guardado: new Date().toISOString(),
    idioma: idiomaActual(),
    base: { archivo: app.archivo.nombre, contenido: aBase64(app.archivo.bytes) },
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
    await cargarBase(proyecto.base.archivo, deBase64(proyecto.base.contenido));
  } catch (e) {
    avisoFlotante(t('datos.error_lectura', { detalle: e.message }), 6000);
    return;
  }
  app.analisis = [];
  cerrarOpciones();
  for (const guardado of proyecto.analisis) {
    const spec = await cargarFormulario(guardado.tecnica);
    if (!spec) continue;
    const estado = { ...estadoInicial(spec), ...guardado.estado };
    app.analisis.push({ id: app.siguienteId++, tecnica: guardado.tecnica, spec, estado, resultado: null, turno: 0 });
  }
  dibujarResultados();
  // Uno tras otro: un análisis puede usar la variable que guardó el anterior.
  for (const a of app.analisis) await calcular(a);
}

// ---------- Eventos de la ventana ----------

function conectarEventos() {
  $('btn-abrir').addEventListener('click', () => $('entrada-datos').click());
  $('entrada-datos').addEventListener('change', e => { abrirDatos(e.target.files[0]); e.target.value = ''; });
  $('btn-abrir-proyecto').addEventListener('click', () => $('entrada-proyecto').click());
  $('entrada-proyecto').addEventListener('change', e => { abrirProyecto(e.target.files[0]); e.target.value = ''; });
  $('btn-guardar-proyecto').addEventListener('click', guardarProyecto);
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
