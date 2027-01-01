// Formularios de técnica. Cada técnica se describe en tecnicas/<tecnica>.json
// (como los QML de JASP): recuadros de variables, casillas y campos. Este
// módulo los dibuja, guarda lo elegido y arma la petición del contrato 1.0.
import { t, local } from './i18n.js';
import { el, iconoTipo, avisoFlotante } from './util.js';
import { Lienzo } from './lienzo.js';
import { idConstructo } from './modelo.js';

const cache = new Map();

export async function cargarFormulario(tecnica) {
  if (!cache.has(tecnica)) {
    const url = new URL(`../tecnicas/${tecnica}.json`, import.meta.url);
    cache.set(tecnica, fetch(url).then(r => (r.ok ? r.json() : null)).catch(() => null));
  }
  return cache.get(tecnica);
}

// Lo que el usuario eligió, con los valores de fábrica del formulario.
export function estadoInicial(spec) {
  const estado = { campos: {}, valores: {}, vista: {} };
  for (const c of spec.campos) estado.campos[c.id] = [];
  // Ecuaciones estructurales: los recuadros son los constructos que el
  // usuario va creando; sus indicadores quedan en campos["constructo:X"].
  if (spec.modelo) estado.modelo = { nombres: [], trayectorias: [], posiciones: {} };
  for (const s of spec.secciones || []) {
    for (const c of s.campos) {
      if (c.tipo === 'casillas') {
        const marcadas = c.opciones.filter(o => o.marcada).map(o => o.valor);
        if (c.vista) estado.vista[c.id] = marcadas; else estado.valores[c.id] = marcadas;
      } else if (c.tipo === 'categorias') {
        estado.valores[c.id] = [];
      } else if (c.tipo === 'referencias' || c.tipo === 'agrupar') {
        estado.valores[c.id] = {};
      } else if (c.tipo === 'casos_nuevos') {
        estado.valores[c.id] = [];
      } else {
        estado.valores[c.id] = structuredClone(c.defecto ?? null);
      }
    }
  }
  return estado;
}

// visible_si: [campo, [valores]]: el campo solo aplica con esos valores de
// otro (la longitud del promedio móvil, solo con ese método).
// El valor puede ser una lista (casillas) o una lista de {metodo, peso}.
// o_si: otras formas de que aplique; cada una es una lista de condiciones que
// deben cumplirse juntas. visible_con: aplica si ese recuadro tiene variables.
// con_visible: además, ese otro campo del formulario tiene que aplicar.
function campoVisible(c, estado, spec) {
  const cumple = ([campo, valores]) => [].concat(estado.valores[campo]).some(v => valores.includes(v?.metodo ?? v));
  if (c.visible_con && !(estado.campos[c.visible_con] || []).length) return false;
  if (c.con_visible && spec && !campoVisible(camposDeSecciones(spec).find(x => x.id === c.con_visible), estado)) return false;
  return !c.visible_si || cumple(c.visible_si) || (c.o_si || []).some(juntas => juntas.every(cumple));
}

// Variables de uno o varios recuadros (depende_de puede ser una lista).
function variablesDe(estado, recuadros) {
  return [].concat(recuadros).flatMap(id => estado.campos[id] || []);
}

// Filas escritas a mano → objetos del contrato. Las columnas de número son
// obligatorias; una fila incompleta o fuera de rango no se manda.
const numeroEscrito = x => (String(x ?? '').trim() === '' ? NaN : Number(String(x).trim().replace(',', '.').replace('−', '-')));
const celdaValida = (col, x) => {
  if (col.tipo !== 'numero') return true;
  const v = numeroEscrito(x);
  return Number.isFinite(v) && v >= (col.minimo ?? -Infinity) && v <= (col.maximo ?? Infinity) && (!col.entero || Number.isInteger(v));
};
function filasCompletas(c, filas) {
  return (filas || []).filter(f => c.columnas.every(col => celdaValida(col, f[col.id])))
    .map(f => Object.fromEntries(c.columnas.map(col => [col.id, col.tipo === 'numero' ? numeroEscrito(f[col.id]) : String(f[col.id] ?? '').trim()])));
}

function camposDeSecciones(spec) {
  return (spec.secciones || []).flatMap(s => s.campos);
}

// Pone el valor en una ruta con puntos (opciones.muestra.variable).
function asignar(destino, ruta, valor) {
  const partes = ruta.split('.');
  const ultima = partes.pop();
  let lugar = destino;
  for (const parte of partes) lugar = (lugar[parte] ??= {});
  lugar[ultima] = valor;
}

function leer(origen, ruta) {
  return ruta.split('.').reduce((lugar, parte) => (lugar == null ? undefined : lugar[parte]), origen);
}

function borrar(destino, ruta) {
  const partes = ruta.split('.');
  const ultima = partes.pop();
  const lugar = leer(destino, partes.join('.'));
  if (lugar) delete lugar[ultima];
}


// Recuadros de los constructos, con la forma de un campo de variables.
function camposDelModelo(spec, estado) {
  return (estado.modelo?.nombres || []).map(n => ({
    id: idConstructo(n), constructo: n, tipo: 'variables', multiple: true, admite: spec.modelo.admite,
    titulo: { es: n, en: n }
  }));
}

// Constructos con indicadores y trayectorias entre ellos, como los pide el
// motor; null si todavía no hay un modelo (dos constructos y una flecha).
export function modeloElegido(estado) {
  const m = estado.modelo;
  if (!m) return null;
  const constructos = {};
  for (const n of m.nombres) {
    const ind = estado.campos[idConstructo(n)] || [];
    if (ind.length > 0) constructos[n] = ind;
  }
  const trayectorias = m.trayectorias.filter(([a, b]) => constructos[a] && constructos[b]);
  if (Object.keys(constructos).length < 2 || trayectorias.length === 0) return null;
  return { constructos, trayectorias };
}

// Qué falta para poder calcular: recuadros de variables obligatorios vacíos
// y opciones obligatorias sin valor (el margen del valor de vida, el valor de
// estimación cuando ya se eligió la variable de la muestra).
export function loQueFalta(spec, estado) {
  const variables = spec.campos.filter(c => c.requerido && campoVisible(c, estado, spec) && (estado.campos[c.id] || []).length === 0).map(c => local(c.titulo));
  const opciones = camposDeSecciones(spec)
    .filter(c => c.destino && c.requerido && campoVisible(c, estado) && !(c.si_vacios && c.si_vacios.some(id => (estado.campos[id] || []).length > 0)))
    .filter(c => estado.valores[c.id] === null || estado.valores[c.id] === undefined || (c.minimo_elegidos && estado.valores[c.id].length < c.minimo_elegidos))
    .map(c => local(c.falta || c.titulo));
  const todos = [...spec.campos, ...camposDeSecciones(spec)];
  const valorDe = c => (c.tipo === 'variables' ? (estado.campos[c.id] || [])[0] : estado.valores[c.id]);
  const vacio = v => v === null || v === undefined || (Array.isArray(v) && v.length === 0);
  for (const grupo of spec.juntos || []) {
    const campos = grupo.map(ruta => todos.find(c => c.destino === ruta)).filter(Boolean);
    const puestos = campos.filter(c => !vacio(valorDe(c)));
    if (puestos.length > 0 && puestos.length < campos.length) {
      campos.filter(c => vacio(valorDe(c))).forEach(c => opciones.push(local(c.falta || c.titulo)));
    }
  }
  return { variables, opciones };
}

// Petición del contrato, o null si falta algo obligatorio.
export function armarPeticion(spec, estado, base) {
  const p = { contrato: '1.0', tecnica: spec.tecnica, datos: spec.sin_datos ? null : base?.nombre ?? null, variables: [], opciones: {} };
  if (spec.modelo) {
    const modelo = modeloElegido(estado);
    if (!modelo) return null;
    Object.assign(p.opciones, modelo);
  }
  for (const c of spec.campos) {
    if (!campoVisible(c, estado, spec)) continue;
    const elegidas = estado.campos[c.id] || [];
    if (c.requerido && elegidas.length === 0) return null;
    if (elegidas.length === 0) continue;
    // Varios recuadros pueden llenar "variables" (filas y columnas de la ji
    // cuadrada): se juntan en orden.
    if (c.destino === 'variables') p.variables.push(...elegidas);
    else asignar(p, c.destino, c.multiple ? elegidas : elegidas[0]);
  }
  for (const c of camposDeSecciones(spec)) {
    if (!c.destino || !campoVisible(c, estado)) continue;
    // si_vacios: el campo solo cuenta si esos recuadros quedaron vacíos (la
    // retención para todos, cuando no se eligió una variable con la de cada cliente).
    if (c.si_vacios && c.si_vacios.some(id => (estado.campos[id] || []).length > 0)) continue;
    let v = estado.valores[c.id];
    if (v === null || v === undefined) {
      if (c.requerido) return null;
      continue;
    }
    if (c.minimo_elegidos && v.length < c.minimo_elegidos) return null;
    if (c.tipo === 'filas') {
      v = filasCompletas(c, v);
      if (v.length === 0) continue;
    }
    if (c.tipo === 'pares') {
      const vigentes = new Set(variablesDe(estado, c.depende_de));
      v = v.filter(par => par.every(x => vigentes.has(x)));
      if (v.length === 0) continue;
    }
    if (c.tipo === 'subconjunto') {
      const vigentes = new Set(variablesDe(estado, c.depende_de));
      v = v.filter(x => vigentes.has(x));
      if (v.length === 0) continue;
    }
    if (c.tipo === 'categorias') {
      // Solo cuenta si se eligió el número exacto que pide el campo.
      if (v.length !== (c.unico ? 1 : c.cuantas)) continue;
      if (c.unico) v = v[0];
    }
    if (c.tipo === 'referencias') {
      // Solo las predictoras de texto que siguen en el análisis.
      const vigentes = new Set(variablesDe(estado, c.depende_de));
      v = Object.fromEntries(Object.entries(v).filter(([variable]) => vigentes.has(variable)));
      if (Object.keys(v).length === 0) continue;
    }
    if (c.tipo === 'agrupar') {
      // {categoría: nombre del grupo} → {nombre: [categorías]}; sin nombres,
      // cada valor es su propio grupo.
      const grupos = {};
      for (const [cat, nombre] of Object.entries(v)) if (nombre) (grupos[nombre] ??= []).push(cat);
      if (Object.keys(grupos).length === 0) continue;
      v = grupos;
    }
    if (c.tipo === 'casos_nuevos') {
      // Filas escritas por el usuario → {predictora: [valores]}; solo las filas
      // completas de las predictoras que siguen en el análisis.
      const vars = variablesDe(estado, c.depende_de).map(n => base.variables.find(x => x.nombre === n)).filter(Boolean);
      const completas = v.filter(f => vars.every(x => String(f[x.nombre] ?? '').trim() !== ''));
      if (!vars.length || !completas.length) continue;
      v = Object.fromEntries(vars.map(x => [x.nombre, completas.map(f => {
        const texto = String(f[x.nombre]).trim();
        return x.tipo === 'numerica' ? Number(texto.replace(',', '.')) : texto;
      })]));
      if (Object.values(v).some(col => col.some(x => typeof x === 'number' && !Number.isFinite(x)))) continue;
    }
    if (c.tipo === 'palabras' && v.length === 0) continue;
    if (c.tipo === 'lista_numeros') v = v.map(x => +(x * (c.escala ?? 1)).toPrecision(12));
    if (c.tipo === 'numero') v = +(v * (c.escala ?? 1)).toPrecision(12);
    asignar(p, c.destino, v);
  }
  // Opciones que solo valen completas (la variable de la muestra y su valor
  // de estimación): con una parte puesta y la otra no, falta algo y no se
  // calcula, para no estimar con todos los casos sin que el usuario lo note.
  for (const grupo of spec.juntos || []) {
    const puestas = grupo.filter(ruta => leer(p, ruta) !== undefined);
    if (puestas.length > 0 && puestas.length < grupo.length) return null;
  }
  if (spec.fijas) Object.assign(p.opciones, spec.fijas);
  if (spec.faltantes) p.faltantes = spec.faltantes;
  return p;
}

export class Formulario {
  constructor(contenedor, { alCambiar, alCerrar }) {
    this.contenedor = contenedor;
    this.alCambiar = alCambiar;
    this.alCerrar = alCerrar;
  }

  mostrar(spec, estado, base, titulo) {
    this.spec = spec;
    this.estado = estado;
    this.base = base;
    this.titulo = titulo;
    this.campos = spec.modelo ? camposDelModelo(spec, estado) : spec.campos;
    this.seleccion = { caja: null, nombres: new Set(), ancla: null };
    const porNombre = new Map((base?.variables || []).map(v => [v.nombre, v]));
    // Si la base cambió, se quitan las variables que ya no están.
    for (const id of Object.keys(estado.campos)) estado.campos[id] = estado.campos[id].filter(n => porNombre.has(n));
    this.porNombre = porNombre;

    const listo = el('button', { class: 'boton-secundario', type: 'button' }, t('opciones.listo'));
    listo.addEventListener('click', () => this.alCerrar());
    const cabecera = el('div', { class: 'opciones-cabecera' }, el('h2', {}, titulo), listo);
    this.cajas = new Map();
    const disponibles = this.crearCaja({ id: '__disponibles', multiple: true }, spec.modelo ? 'disponibles compacta' : 'disponibles');
    const columnaDestinos = el('div', { class: 'selector-columna' });
    const columnaFlechas = el('div', { class: 'selector-flechas' });
    for (const c of spec.modelo ? [] : this.campos) {
      const caja = this.crearCaja(c, c.multiple ? 'multiple' : 'unica');
      const destino = el('div', {}, el('div', { class: 'caja-titulo', title: c.ayuda ? local(c.ayuda) : null }, local(c.titulo)), caja);
      columnaDestinos.append(destino);
      const flecha = el('button', { class: 'flecha', type: 'button', 'data-campo': c.id }, '→');
      flecha.addEventListener('click', () => this.usarFlecha(c));
      // La flecha queda a la altura de su recuadro.
      const marco = el('div', { style: `height:${c.multiple ? 158 : 48}px` }, flecha);
      columnaFlechas.append(marco);
      Object.assign(this.cajas.get(c.id), { flecha, partes: [destino, marco] });
    }
    // En un modelo de ecuaciones estructurales los recuadros de destino son
    // el lienzo: la lista de la base queda arriba y el dibujo debajo.
    this.lienzo = spec.modelo ? new Lienzo(this) : null;
    const selector = spec.modelo
      ? el('div', { class: 'selector-modelo' },
        el('div', { class: 'caja-titulo' }, t('opciones.disponibles')), disponibles, this.lienzo.nodo)
      : el('div', { class: 'selector' },
        el('div', { class: 'selector-columna' }, el('div', { class: 'caja-titulo' }, t('opciones.disponibles')), disponibles),
        columnaFlechas, columnaDestinos);

    this.dependientes = [];
    this.condicionales = [];
    const secciones = (spec.secciones || []).map(s => this.crearSeccion(s));
    // Sin datos (tamaño de muestra): solo las opciones, sin la lista de variables.
    this.contenedor.replaceChildren(cabecera, ...(spec.sin_datos ? [] : [selector]), ...secciones);
    if (!spec.sin_datos) this.refrescarCajas();
    this.refrescarDependientes();
    this.actualizarVisibles();
  }

  actualizarVisibles() {
    for (const { c, caja } of this.condicionales || []) caja.hidden = !campoVisible(c, this.estado, this.spec);
    // Un recuadro que no aplica se oculta con su flecha, y sus variables
    // vuelven a la lista de la base mientras tanto.
    let cambio = false;
    for (const { campo, partes } of this.cajas?.values() || []) {
      const oculto = !this.cajaVisible(campo);
      for (const p of partes || []) { if (p.hidden !== oculto) { p.hidden = oculto; cambio = true; } }
    }
    if (cambio) this.refrescarCajas();
  }

  cajaVisible(campo) {
    return campoVisible(campo, this.estado, this.spec);
  }

  // La base cambió (un análisis guardó variables): se rehacen las listas sin
  // tocar lo demás del formulario.
  actualizarBase(base) {
    this.base = base;
    this.porNombre = new Map(base.variables.map(v => [v.nombre, v]));
    for (const id of Object.keys(this.estado.campos)) this.estado.campos[id] = this.estado.campos[id].filter(n => this.porNombre.has(n));
    this.refrescarCajas();
  }

  crearCaja(campo, clase) {
    const caja = el('div', { class: `caja ${clase}`, role: 'listbox', 'aria-multiselectable': campo.multiple ? 'true' : 'false', tabindex: 0 });
    this.cajas.set(campo.id, { nodo: caja, campo });
    caja.addEventListener('dragover', e => {
      if (!this.arrastre || this.arrastre.desde === campo.id) return;
      e.preventDefault();
      caja.classList.add('sobre');
    });
    caja.addEventListener('dragleave', () => caja.classList.remove('sobre'));
    caja.addEventListener('drop', e => {
      caja.classList.remove('sobre');
      if (!this.arrastre) return;
      e.preventDefault();
      const { desde, nombres } = this.arrastre;
      this.arrastre = null;
      if (campo.id === '__disponibles') this.quitar(desde, nombres);
      else this.agregar(campo, nombres, desde);
    });
    return caja;
  }

  contenidoDe(id) {
    if (id !== '__disponibles') return this.estado.campos[id];
    const ocultos = new Set(this.campos.filter(c => !this.cajaVisible(c)).map(c => c.id));
    const usadas = new Set(Object.entries(this.estado.campos).filter(([k]) => !ocultos.has(k)).flatMap(([, v]) => v));
    return this.base.variables.map(v => v.nombre).filter(n => !usadas.has(n));
  }

  refrescarCajas() {
    for (const [id, { nodo, campo, flecha }] of this.cajas) {
      const nombres = this.contenidoDe(id);
      nodo.replaceChildren();
      if (nombres.length === 0 && id !== '__disponibles') nodo.append(el('div', { class: 'caja-vacia' }, t('opciones.vacio')));
      for (const n of nombres) {
        const v = this.porNombre.get(n);
        const admitida = id !== '__disponibles' || this.campos.length === 0 || this.campos.some(c => this.admite(c, v, true));
        const item = el('div', {
          class: 'variable' + (admitida ? '' : ' no-admitida'), role: 'option', draggable: 'true',
          'aria-selected': this.seleccion.caja === id && this.seleccion.nombres.has(n) ? 'true' : 'false',
          title: `${n} · ${t('datos.tipo.' + v.tipo)}`, 'data-nombre': n
        }, iconoTipo(v.tipo), n);
        item.addEventListener('click', e => this.seleccionar(id, n, e));
        item.addEventListener('dblclick', () => this.dobleClic(id, n));
        item.addEventListener('dragstart', e => {
          if (!(this.seleccion.caja === id && this.seleccion.nombres.has(n))) this.seleccionar(id, n, {});
          this.arrastre = { desde: id, nombres: [...this.seleccion.nombres] };
          e.dataTransfer.setData('text/plain', n);
          e.dataTransfer.effectAllowed = 'move';
        });
        item.addEventListener('dragend', () => { this.arrastre = null; });
        nodo.append(item);
      }
      if (flecha) this.ajustarFlecha(id, campo, flecha);
    }
    this.lienzo?.dibujar();
  }

  seleccionar(caja, nombre, e) {
    const s = this.seleccion;
    if (s.caja !== caja) { s.caja = caja; s.nombres = new Set(); s.ancla = null; }
    const lista = this.contenidoDe(caja);
    if (e.shiftKey && s.ancla) {
      const [a, b] = [lista.indexOf(s.ancla), lista.indexOf(nombre)].sort((x, y) => x - y);
      s.nombres = new Set(lista.slice(a, b + 1));
    } else if (e.metaKey || e.ctrlKey) {
      s.nombres.has(nombre) ? s.nombres.delete(nombre) : s.nombres.add(nombre);
      s.ancla = nombre;
    } else {
      s.nombres = new Set([nombre]);
      s.ancla = nombre;
    }
    this.refrescarSeleccion();
  }

  // Solo marca la selección, sin rehacer las listas: así el doble clic llega
  // al mismo elemento que recibió el primer clic.
  refrescarSeleccion() {
    for (const [id, { nodo, campo, flecha }] of this.cajas) {
      for (const item of nodo.querySelectorAll('.variable')) {
        item.setAttribute('aria-selected', String(this.seleccion.caja === id && this.seleccion.nombres.has(item.dataset.nombre)));
      }
      if (flecha) this.ajustarFlecha(id, campo, flecha);
    }
  }

  ajustarFlecha(id, campo, flecha) {
    const desdeAqui = this.seleccion.caja === id && this.seleccion.nombres.size > 0;
    const desdeDisponibles = this.seleccion.caja === '__disponibles' && this.seleccion.nombres.size > 0;
    flecha.textContent = desdeAqui ? '←' : '→';
    flecha.disabled = !(desdeAqui || desdeDisponibles);
    flecha.title = desdeAqui ? t('opciones.quitar', { campo: local(campo.titulo) }) : t('opciones.mover', { campo: local(campo.titulo) });
  }

  dobleClic(caja, nombre) {
    if (caja !== '__disponibles') return this.quitar(caja, [nombre]);
    const v = this.porNombre.get(nombre);
    // En un modelo, el doble clic lleva la variable al último constructo.
    const lista = this.spec.modelo ? [...this.campos].reverse() : this.campos;
    const destino = lista.find(c => this.cajaVisible(c) && this.admite(c, v, true) && (c.multiple || this.estado.campos[c.id].length === 0))
      || lista.find(c => this.cajaVisible(c) && this.admite(c, v, true));
    if (destino) this.agregar(destino, [nombre], '__disponibles');
    else if (lista[0]) this.admite(lista[0], v, false);
  }

  usarFlecha(campo) {
    const s = this.seleccion;
    if (s.caja === campo.id) this.quitar(campo.id, [...s.nombres]);
    else if (s.caja === '__disponibles') this.agregar(campo, [...s.nombres], '__disponibles');
  }

  // ¿El recuadro admite la variable? Si no, y no es silencioso, dice por qué.
  admite(campo, v, silencioso) {
    if (!campo.admite.includes(v.tipo)) {
      if (!silencioso) avisoFlotante(t('opciones.no_admite', { variable: v.nombre, tipo: t('datos.tipo.' + v.tipo).toLowerCase() }));
      return false;
    }
    const tope = v.tipo === 'texto' ? (campo.maximo_categorias_texto ?? campo.maximo_categorias) : campo.maximo_categorias;
    if (tope && v.distintos > tope) {
      if (!silencioso) avisoFlotante(t('opciones.demasiadas_categorias', { variable: v.nombre, n: v.distintos }));
      return false;
    }
    return true;
  }

  agregar(campo, nombres, desde) {
    const validas = nombres.filter(n => this.admite(campo, this.porNombre.get(n), false));
    if (validas.length === 0) return;
    if (desde !== '__disponibles') this.estado.campos[desde] = this.estado.campos[desde].filter(n => !validas.includes(n));
    for (const c of this.campos) {
      if (c.id !== campo.id && !this.cajaVisible(c)) this.estado.campos[c.id] = this.estado.campos[c.id].filter(n => !validas.includes(n));
    }
    const actual = this.estado.campos[campo.id];
    if (campo.multiple) this.estado.campos[campo.id] = [...actual, ...validas.filter(n => !actual.includes(n))];
    else this.estado.campos[campo.id] = [validas[0]];
    this.seleccion = { caja: null, nombres: new Set(), ancla: null };
    this.refrescarCajas();
    this.refrescarDependientes();
    this.alCambiar({ recalcular: true });
  }

  // Campos de categorías que dependen de la variable de un recuadro.
  refrescarDependientes() {
    for (const { c, caja } of this.dependientes || []) {
      if (c.tipo === 'referencias') { this.dibujarReferencias(c, caja); continue; }
      if (c.tipo === 'agrupar') { this.dibujarAgrupar(c, caja); continue; }
      if (c.tipo === 'casos_nuevos') { this.dibujarCasosNuevos(c, caja); continue; }
      if (c.tipo === 'pares') { this.dibujarPares(c, caja); continue; }
      if (c.tipo === 'subconjunto') { this.dibujarSubconjunto(c, caja); continue; }
      const variable = this.estado.campos[c.depende_de]?.[0];
      const categorias = variable ? this.porNombre.get(variable).categorias : [];
      this.estado.valores[c.id] = (this.estado.valores[c.id] || []).filter(x => categorias.includes(x));
      this.dibujarCategorias(c, caja, categorias);
    }
    this.actualizarVisibles();
  }

  // Casillas con las variables de unos recuadros que tienen más de dos valores
  // (las covariables que se mueven en los escenarios).
  dibujarSubconjunto(c, caja) {
    const vars = [...new Set(variablesDe(this.estado, c.depende_de))].filter(n => (this.porNombre.get(n)?.categorias.length ?? 0) === 0 || this.porNombre.get(n).categorias.length > 2);
    this.estado.valores[c.id] = (this.estado.valores[c.id] || []).filter(x => vars.includes(x));
    const casillas = vars.map(n => {
      const entrada = el('input', { type: 'checkbox', value: n, checked: this.estado.valores[c.id].includes(n) });
      entrada.addEventListener('change', () => {
        const puestas = new Set(this.estado.valores[c.id]);
        entrada.checked ? puestas.add(n) : puestas.delete(n);
        this.estado.valores[c.id] = vars.filter(x => puestas.has(x));
        this.alCambiar({ recalcular: true });
      });
      return el('label', { class: 'casilla' }, entrada, n);
    });
    caja.replaceChildren(el('div', { class: 'campo-titulo' }, local(c.titulo)), ...casillas,
      el('div', { class: 'ayuda-campo' }, local(vars.length ? c.ayuda : c.sin_variable)));
  }

  // Interacciones: se eligen dos variables de los recuadros y se agregan a la
  // lista; cada par se quita con su botón.
  dibujarPares(c, caja) {
    const vars = variablesDe(this.estado, c.depende_de);
    const pares = this.estado.valores[c.id] = (this.estado.valores[c.id] || []).filter(par => par.every(x => vars.includes(x)));
    const titulo = c.titulo ? el('div', { class: 'campo-titulo' }, local(c.titulo)) : null;
    const ayuda = el('div', { class: 'ayuda-campo' }, local(vars.length < 2 ? c.sin_variable : c.ayuda));
    if (vars.length < 2) { caja.replaceChildren(...[titulo, ayuda].filter(Boolean)); return; }
    const lista = pares.map((par, i) => {
      const quitar = el('button', { type: 'button', class: 'accion', 'aria-label': `${t('opciones.quitar_par')}: ${par.join(' × ')}`, title: t('opciones.quitar_par') }, '✕');
      quitar.addEventListener('click', () => { pares.splice(i, 1); this.dibujarPares(c, caja); this.alCambiar({ recalcular: true }); });
      return el('div', { class: 'fila-referencia' }, el('span', {}, par.join(' × ')), quitar);
    });
    const elegir = k => el('select', { class: 'entrada-texto', 'data-par': k, 'aria-label': `${local(c.titulo)} ${k + 1}` },
      vars.map((n, i) => el('option', { value: n, selected: i === k }, n)));
    const a = elegir(0), b = elegir(1);
    const agregar = el('button', { type: 'button', class: 'boton-secundario boton-chico', 'data-accion': 'agregar-par' }, t('opciones.agregar_par'));
    agregar.addEventListener('click', () => {
      const repetido = pares.some(par => par.includes(a.value) && par.includes(b.value));
      if (a.value === b.value || repetido) { avisoFlotante(t('opciones.par_invalido')); return; }
      pares.push([a.value, b.value]);
      this.dibujarPares(c, caja);
      this.alCambiar({ recalcular: true });
    });
    caja.replaceChildren(...[titulo, ...lista, el('div', { class: 'fila-par' }, a, '×', b, agregar), ayuda].filter(Boolean));
  }

  // Filas escritas a mano, con las columnas que dice el formulario (ajuste de
  // juicio: periodo, porcentaje y motivo).
  dibujarFilas(c, caja) {
    const filas = this.estado.valores[c.id] ??= [];
    const cuerpo = el('tbody');
    const dibujar = () => cuerpo.replaceChildren(...filas.map((f, i) => {
      const quitar = el('button', { type: 'button', class: 'accion', 'aria-label': t('opciones.quitar_renglon'), title: t('opciones.quitar_renglon') }, '✕');
      quitar.addEventListener('click', () => { filas.splice(i, 1); dibujar(); this.alCambiar({ recalcular: true }); });
      return el('tr', {}, ...c.columnas.map(col => {
        const entrada = el('input', { type: 'text', inputmode: col.tipo === 'numero' ? 'decimal' : 'text', value: f[col.id] ?? '', 'data-columna': col.id,
          'aria-label': local(col.titulo), class: col.tipo === 'numero' ? null : 'ancha' });
        entrada.addEventListener('change', () => {
          f[col.id] = entrada.value;
          entrada.classList.toggle('invalida', entrada.value.trim() !== '' && !celdaValida(col, entrada.value));
          this.alCambiar({ recalcular: true });
        });
        return el('td', {}, entrada);
      }), el('td', {}, quitar));
    }));
    const agregar = el('button', { type: 'button', class: 'boton-secundario boton-chico', 'data-accion': 'agregar-fila' }, t('opciones.agregar_renglon'));
    agregar.addEventListener('click', () => { filas.push({}); dibujar(); });
    dibujar();
    caja.append(el('div', { class: 'casos-nuevos-marco' }, el('table', { class: 'tabla-casos-nuevos' },
      el('thead', {}, el('tr', {}, ...c.columnas.map(col => el('th', {}, local(col.titulo))), el('th'))), cuerpo)), agregar);
  }

  // Métodos que se combinan, cada uno con su peso.
  dibujarPesos(c, caja) {
    const lugar = this.estado.valores;
    for (const o of c.opciones) {
      const puesto = () => lugar[c.id].find(x => x.metodo === o.valor);
      const marca = el('input', { type: 'checkbox', checked: !!puesto() });
      const peso = el('input', { type: 'text', inputmode: 'decimal', class: 'entrada-texto entrada-peso', value: puesto()?.peso ?? 1, disabled: !puesto(),
        'aria-label': `${t('opciones.peso')}: ${local(o.titulo)}` });
      const guardar = () => {
        const v = numeroEscrito(peso.value);
        const bien = Number.isFinite(v) && v > 0;
        peso.classList.toggle('invalida', !bien);
        peso.disabled = !marca.checked;
        if (!bien && marca.checked) return;
        const resto = lugar[c.id].filter(x => x.metodo !== o.valor);
        const nuevos = marca.checked ? [...resto, { metodo: o.valor, peso: v }] : resto;
        lugar[c.id] = c.opciones.map(x => nuevos.find(y => y.metodo === x.valor)).filter(Boolean);
        this.actualizarVisibles();
        this.alCambiar({ recalcular: true });
      };
      marca.addEventListener('change', guardar);
      peso.addEventListener('change', guardar);
      caja.append(el('div', { class: 'fila-referencia' }, el('label', { class: 'casilla' }, marca, local(o.titulo)), peso));
    }
  }

  dibujarCategorias(c, caja, categorias) {
    const titulo = c.titulo ? el('div', { class: 'campo-titulo' }, local(c.titulo)) : null;
    if (c.unico && categorias.length > 0) {
      // Una sola categoría: botones de opción; "ninguno" deja la de fábrica.
      const nombre = `cat-${c.id}-${Math.random().toString(36).slice(2, 8)}`;
      const elegida = this.estado.valores[c.id][0] ?? null;
      const opciones = [...(c.ninguno ? [[null, local(c.ninguno)]] : []), ...categorias.map(x => [x, x])];
      const lista = el('div', {}, opciones.map(([valor, texto]) => {
        const entrada = el('input', { type: 'radio', name: nombre, checked: elegida === valor });
        entrada.addEventListener('change', () => {
          if (!entrada.checked) return;
          this.estado.valores[c.id] = valor === null ? [] : [valor];
          this.alCambiar({ recalcular: true });
        });
        return el('label', { class: 'casilla' }, entrada, texto);
      }));
      caja.replaceChildren(...[titulo, lista, c.ayuda ? el('div', { class: 'ayuda-campo' }, local(c.ayuda)) : null].filter(Boolean));
      return;
    }
    const lista = categorias.length === 0
      ? el('div', { class: 'ayuda-campo' }, local(c.sin_variable))
      : el('div', {}, categorias.map(cat => {
        const entrada = el('input', { type: 'checkbox', checked: this.estado.valores[c.id].includes(cat) });
        entrada.addEventListener('change', () => {
          let actual = this.estado.valores[c.id].filter(x => x !== cat);
          if (entrada.checked) actual = [...actual, cat];
          // Al marcar una de más, se desmarca la más antigua.
          const cuantas = c.unico ? 1 : c.cuantas;
          if (actual.length > cuantas) actual = actual.slice(actual.length - cuantas);
          this.estado.valores[c.id] = categorias.filter(x => actual.includes(x));
          this.dibujarCategorias(c, caja, categorias);
          this.alCambiar({ recalcular: true });
        });
        return el('label', { class: 'casilla' }, entrada, cat);
      }));
    caja.replaceChildren(...[titulo, lista, c.ayuda ? el('div', { class: 'ayuda-campo' }, local(c.ayuda)) : null].filter(Boolean));
  }

  // Una lista por cada predictora de texto para elegir su categoría de
  // referencia; la de fábrica es la primera en orden, como en el motor.
  dibujarReferencias(c, caja) {
    const deTexto = variablesDe(this.estado, c.depende_de)
      .map(n => this.porNombre.get(n)).filter(v => v && v.tipo === 'texto');
    const elegidas = this.estado.valores[c.id] ??= {};
    for (const v of deTexto) {
      if (elegidas[v.nombre] !== undefined && !v.categorias.includes(elegidas[v.nombre])) delete elegidas[v.nombre];
    }
    const titulo = c.titulo ? el('div', { class: 'campo-titulo' }, local(c.titulo)) : null;
    if (deTexto.length === 0) {
      caja.replaceChildren(...[titulo, el('div', { class: 'ayuda-campo' }, local(c.sin_variable))].filter(Boolean));
      return;
    }
    const filas = deTexto.map(v => {
      const lista = el('select', { class: 'entrada-texto', 'aria-label': v.nombre },
        v.categorias.map(cat => el('option', { value: cat, selected: (elegidas[v.nombre] ?? v.categorias[0]) === cat }, cat)));
      lista.addEventListener('change', () => {
        if (lista.value === v.categorias[0]) delete elegidas[v.nombre]; else elegidas[v.nombre] = lista.value;
        this.alCambiar({ recalcular: true });
      });
      return el('label', { class: 'fila-referencia' }, el('span', {}, v.nombre), lista);
    });
    caja.replaceChildren(...[titulo, ...filas, c.ayuda ? el('div', { class: 'ayuda-campo' }, local(c.ayuda)) : null].filter(Boolean));
  }

  // Casos nuevos para pronosticar: una fila por caso y una columna por
  // predictora. Una fila incompleta no se manda.
  dibujarCasosNuevos(c, caja) {
    const vars = variablesDe(this.estado, c.depende_de).map(n => this.porNombre.get(n)).filter(Boolean);
    const filas = this.estado.valores[c.id] ??= [];
    const titulo = c.titulo ? el('div', { class: 'campo-titulo' }, local(c.titulo)) : null;
    if (vars.length === 0) {
      caja.replaceChildren(...[titulo, el('div', { class: 'ayuda-campo' }, local(c.sin_variable))].filter(Boolean));
      return;
    }
    const cuerpo = el('tbody');
    const dibujarFilas = () => {
      cuerpo.replaceChildren(...filas.map((f, i) => {
        const quitar = el('button', { type: 'button', class: 'accion', 'aria-label': t('opciones.quitar_fila'), title: t('opciones.quitar_fila') }, '✕');
        quitar.addEventListener('click', () => { filas.splice(i, 1); dibujarFilas(); this.alCambiar({ recalcular: true }); });
        return el('tr', {}, ...vars.map(v => {
          const entrada = v.tipo === 'texto' && v.categorias.length
            ? el('select', { 'data-variable': v.nombre }, el('option', { value: '' }, ''), ...v.categorias.map(cat => el('option', { value: cat, selected: f[v.nombre] === cat }, cat)))
            : el('input', { type: 'text', inputmode: v.tipo === 'numerica' ? 'decimal' : 'text', value: f[v.nombre] ?? '', 'data-variable': v.nombre });
          entrada.addEventListener('change', () => { f[v.nombre] = entrada.value; this.alCambiar({ recalcular: true }); });
          return el('td', {}, entrada);
        }), el('td', {}, quitar));
      }));
    };
    const agregar = el('button', { type: 'button', class: 'boton-secundario boton-chico', 'data-accion': 'agregar-caso' }, t('opciones.agregar_caso'));
    agregar.addEventListener('click', () => { filas.push({}); dibujarFilas(); });
    dibujarFilas();
    const tabla = el('table', { class: 'tabla-casos-nuevos' }, el('thead', {}, el('tr', {}, ...vars.map(v => el('th', {}, v.nombre)), el('th'))), cuerpo);
    caja.replaceChildren(...[titulo, el('div', { class: 'casos-nuevos-marco' }, tabla), agregar, c.ayuda ? el('div', { class: 'ayuda-campo' }, local(c.ayuda)) : null].filter(Boolean));
  }

  // Un nombre de grupo por cada valor de la variable de grupo: los valores con
  // el mismo nombre se juntan; los que quedan sin nombre no entran.
  dibujarAgrupar(c, caja) {
    const variable = this.estado.campos[c.depende_de]?.[0];
    const categorias = variable ? this.porNombre.get(variable).categorias || [] : [];
    const viejo = this.estado.valores[c.id] || {};
    this.estado.valores[c.id] = Object.fromEntries(categorias.filter(x => viejo[x]).map(x => [x, viejo[x]]));
    const titulo = c.titulo ? el('div', { class: 'campo-titulo' }, local(c.titulo)) : null;
    if (categorias.length === 0) {
      caja.replaceChildren(...[titulo, el('div', { class: 'ayuda-campo' }, local(c.sin_variable))].filter(Boolean));
      return;
    }
    const filas = categorias.map(cat => {
      const entrada = el('input', { type: 'text', class: 'entrada-texto', value: this.estado.valores[c.id][cat] ?? '', 'aria-label': `${variable} = ${cat}`, maxlength: 30 });
      entrada.addEventListener('change', () => {
        const nuevo = { ...this.estado.valores[c.id], [cat]: entrada.value.trim() };
        this.estado.valores[c.id] = Object.fromEntries(categorias.filter(x => nuevo[x]).map(x => [x, nuevo[x]]));
        this.alCambiar({ recalcular: true });
      });
      return el('label', { class: 'fila-referencia' }, el('span', {}, cat), entrada);
    });
    caja.replaceChildren(...[titulo, ...filas, c.ayuda ? el('div', { class: 'ayuda-campo' }, local(c.ayuda)) : null].filter(Boolean));
  }

  quitar(desde, nombres) {
    if (desde === '__disponibles') return;
    this.estado.campos[desde] = this.estado.campos[desde].filter(n => !nombres.includes(n));
    this.seleccion = { caja: null, nombres: new Set(), ancla: null };
    this.refrescarCajas();
    this.refrescarDependientes();
    this.alCambiar({ recalcular: true });
  }

  // ---------- Modelo de ecuaciones estructurales ----------

  // Los recuadros de los constructos cambian cuando el lienzo crea, renombra
  // o borra uno.
  actualizarCampos() {
    this.campos = camposDelModelo(this.spec, this.estado);
  }

  // Nombres cortos y sin espacios: el motor los usa en la sintaxis del modelo.
  problemaConNombre(nombre, actual = null) {
    if (!nombre) return t('modelo.nombre_vacio');
    if (!/^[A-Za-z][A-Za-z0-9_]*$/.test(nombre)) return t('modelo.nombre_invalido');
    if (this.estado.modelo.nombres.some(n => n !== actual && n.toLowerCase() === nombre.toLowerCase())) return t('modelo.nombre_repetido', { nombre });
    if (this.porNombre.has(nombre)) return t('modelo.nombre_de_variable', { nombre });
    return null;
  }

  crearSeccion(s) {
    const cuerpo = el('div', { class: 'seccion-cuerpo' });
    for (const c of s.campos) cuerpo.append(this.crearCampo(c));
    const d = el('details', { class: 'seccion', open: s.abierta }, el('summary', {}, local(s.titulo)), cuerpo);
    if (s.visible_si) this.condicionales.push({ c: s, caja: d });
    return d;
  }

  crearCampo(c) {
    const caja = el('div');
    if (c.visible_si || c.visible_con) this.condicionales.push({ c, caja });
    if (c.titulo) caja.append(el('div', { class: 'campo-titulo' }, local(c.titulo)));
    if (c.tipo === 'casillas') {
      const lugar = c.vista ? this.estado.vista : this.estado.valores;
      for (const o of c.opciones) {
        const entrada = el('input', { type: 'checkbox', checked: lugar[c.id].includes(o.valor) });
        entrada.addEventListener('change', () => {
          const actual = new Set(lugar[c.id]);
          entrada.checked ? actual.add(o.valor) : actual.delete(o.valor);
          lugar[c.id] = c.opciones.map(x => x.valor).filter(x => actual.has(x));
          this.actualizarVisibles();
          this.alCambiar({ recalcular: !c.vista });
        });
        caja.append(el('label', { class: 'casilla' }, entrada, local(o.titulo)));
      }
    } else if (c.tipo === 'pesos') {
      this.dibujarPesos(c, caja);
    } else if (c.tipo === 'filas') {
      this.dibujarFilas(c, caja);
    } else if (c.tipo === 'lista_numeros') {
      const entrada = el('input', { type: 'text', class: 'entrada-texto', value: (this.estado.valores[c.id] || []).join(', ') });
      const mensaje = el('div', { class: 'mensaje-campo', hidden: true }, c.mensaje ? local(c.mensaje) : t('opciones.percentiles_invalidos'));
      entrada.addEventListener('change', () => {
        const partes = entrada.value.split(/[,;\s]+/).filter(Boolean).map(Number);
        const bien = (partes.length > 0 || c.puede_vacia) && partes.every(x => Number.isFinite(x) && x >= (c.minimo ?? -Infinity) && x <= (c.maximo ?? Infinity));
        entrada.classList.toggle('invalida', !bien);
        mensaje.hidden = bien;
        if (!bien) return;
        this.estado.valores[c.id] = c.conservar_orden ? partes : [...new Set(partes)].sort((a, b) => a - b);
        this.alCambiar({ recalcular: true });
      });
      caja.append(entrada, mensaje);
    }
    else if (c.tipo === 'numero') {
      const valor = this.estado.valores[c.id];
      const entrada = el('input', { type: 'text', inputmode: 'decimal', class: 'entrada-texto entrada-numero',
        value: valor ?? '', placeholder: c.vacio ? local(c.vacio) : null });
      const fila = el('div', { class: 'fila-numero' }, entrada, c.sufijo ? el('span', {}, c.sufijo) : null);
      const mensaje = el('div', { class: 'mensaje-campo', hidden: true },
        t('opciones.numero_invalido', { minimo: c.minimo ?? '', maximo: c.maximo ?? '' }));
      if (c.entero) mensaje.textContent = t('opciones.entero_invalido', { minimo: c.minimo ?? '', maximo: c.maximo ?? '' });
      entrada.addEventListener('change', () => {
        const texto = entrada.value.trim().replace(',', '.');
        const x = Number(texto);
        const bien = (texto === '' && c.vacio) || (texto !== '' && Number.isFinite(x) &&
          x >= (c.minimo ?? -Infinity) && x <= (c.maximo ?? Infinity) && (!c.entero || Number.isInteger(x)));
        entrada.classList.toggle('invalida', !bien);
        mensaje.hidden = bien;
        if (!bien) return;
        this.estado.valores[c.id] = texto === '' ? null : x;
        this.alCambiar({ recalcular: true });
      });
      caja.append(fila, mensaje);
    } else if (c.tipo === 'interruptor') {
      const entrada = el('input', { type: 'checkbox', checked: !!this.estado.valores[c.id] });
      entrada.addEventListener('change', () => {
        this.estado.valores[c.id] = entrada.checked;
        this.actualizarVisibles();
        this.alCambiar({ recalcular: true });
      });
      caja.replaceChildren(el('label', { class: 'casilla' }, entrada, local(c.titulo)));
    }
    else if (c.tipo === 'radio') {
      const nombre = `radio-${c.id}-${Math.random().toString(36).slice(2, 8)}`;
      for (const o of c.opciones) {
        const entrada = el('input', { type: 'radio', name: nombre, checked: JSON.stringify(this.estado.valores[c.id]) === JSON.stringify(o.valor) });
        entrada.addEventListener('change', () => {
          if (!entrada.checked) return;
          this.estado.valores[c.id] = o.valor;
          this.actualizarVisibles();
          this.alCambiar({ recalcular: true });
        });
        caja.append(el('label', { class: 'casilla' }, entrada, local(o.titulo)));
      }
    } else if (c.tipo === 'palabras') {
      // Lista de palabras editable (palabras vacías, diccionario de tono).
      const actual = () => this.estado.valores[c.id] || [];
      const area = el('textarea', { class: 'entrada-texto lista-palabras', rows: 4, 'aria-label': local(c.titulo) }, actual().join(', '));
      const cuenta = el('span', { class: 'ayuda-campo' });
      const contar = () => { cuenta.textContent = t('opciones.palabras_cuenta', { n: actual().length }); };
      area.addEventListener('change', () => {
        // Como el motor normaliza los textos: minúsculas y sin acentos.
        const lista = [...new Set(area.value.split(/[,;\n]+/)
          .map(x => x.trim().toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, '')).filter(Boolean))];
        this.estado.valores[c.id] = lista;
        contar();
        this.alCambiar({ recalcular: true });
      });
      const restaurar = el('button', { type: 'button', class: 'boton-secundario boton-chico' }, t('opciones.restaurar_lista'));
      restaurar.addEventListener('click', () => {
        this.estado.valores[c.id] = structuredClone(c.defecto ?? []);
        area.value = actual().join(', ');
        contar();
        this.alCambiar({ recalcular: true });
      });
      contar();
      caja.append(area, el('div', { class: 'fila-palabras' }, cuenta, restaurar));
    } else if (c.tipo === 'agrupar' || c.tipo === 'casos_nuevos' || c.tipo === 'pares' || c.tipo === 'subconjunto') {
      this.dependientes.push({ c, caja });
      return caja;
    } else if (c.tipo === 'categorias' || c.tipo === 'referencias') {
      this.dependientes.push({ c, caja });
      return caja;
    }
    if (c.ayuda) caja.append(el('div', { class: 'ayuda-campo' }, local(c.ayuda)));
    return caja;
  }
}
