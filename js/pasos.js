// Manejo de datos: los pasos que se aplican a la base antes de analizarla
// (filtrar casos, calcular, recodificar, ordenar categorías, imputar, unir,
// agregar casos por grupo o periodo).
// La base abierta queda intacta; el motor la rehace aplicando los pasos en
// orden cada vez que la lista cambia, y el proyecto guarda la lista.
import { t, entero, mensaje } from './i18n.js';
import { el, iconoTipo } from './util.js';

export const TIPOS_PASO = ['filtro', 'calcular', 'recodificar', 'categorias', 'imputar', 'unir', 'agregar'];

const FUNCIONES_AGREGAR = ['suma', 'media', 'mediana', 'minimo', 'maximo', 'de', 'conteo', 'distintos', 'primero', 'ultimo', 'moda', 'dias_desde_ultima'];
const PERIODOS = ['dia', 'semana', 'mes', 'trimestre', 'anio'];

// Funciones que acepta una fórmula, con un ejemplo que se inserta al hacer clic.
const FUNCIONES = [
  ['ln', 'ln(x)'], ['log10', 'log10(x)'], ['exp', 'exp(x)'], ['raiz', 'raiz(x)'], ['abs', 'abs(x)'],
  ['redondear', 'redondear(x, 2)'], ['media', 'media(a, b, c)'], ['media_validos', 'media_validos(a, b, c)'],
  ['suma', 'suma(a, b, c)'], ['suma_validos', 'suma_validos(a, b, c)'], ['minimo', 'minimo(a, b)'], ['maximo', 'maximo(a, b)'],
  ['de', 'de(a, b, c)'], ['contar_faltantes', 'contar_faltantes(a, b, c)'], ['es_faltante', 'es_faltante(x)'],
  ['si', 'si(x > 10, 1, 0)'], ['estandarizar', 'estandarizar(x)'], ['centrar', 'centrar(x)'],
  ['grupos_cuantil', 'grupos_cuantil(x, 5)'], ['cuantil', 'cuantil(x, .75)'], ['ric', 'ric(x)'],
  ['media_columna', 'media_columna(x)'], ['de_columna', 'de_columna(x)'],
  ['duplicado', 'duplicado(id)'], ['duplicado_excepto', 'duplicado_excepto(id)'], ['linea_recta', 'linea_recta(P01:P22)'],
  ['en', 'x %in% c("a", "b")'], ['fila', 'fila()'], ['rezago', 'rezago(x, 1)'], ['diferencia', 'diferencia(x, 1)'],
  ['numero', 'numero(x)'], ['anio', 'anio(fecha)'], ['mes', 'mes(fecha)'], ['mes_nombre', 'mes_nombre(fecha)'],
  ['trimestre', 'trimestre(fecha)'], ['semana_del_anio', 'semana_del_anio(fecha)'], ['dia_semana', 'dia_semana(fecha)'],
  ['dia', 'dia(fecha)'], ['dias_entre', 'dias_entre(desde, hasta)'], ['NA', 'NA']
];
const OPERADORES = ['+', '-', '*', '/', '^', '==', '!=', '<', '<=', '>', '>=', '&', '|', '!', '(', ')'];

// Nombre de variable listo para una fórmula: entre acentos graves si tiene
// espacios, acentos u otros signos.
export function nombreEnFormula(nombre) {
  return /^[A-Za-z][A-Za-z0-9._]*$/.test(nombre) ? nombre : '`' + nombre.replace(/`/g, '') + '`';
}

export function describirPaso(p) {
  switch (p.tipo) {
    case 'filtro': return t('paso.desc.filtro', { expresion: p.expresion });
    case 'calcular': return t('paso.desc.calcular', { nombre: p.nombre, expresion: p.expresion });
    case 'recodificar': return p.variables?.length > 1 ? t('paso.desc.recodificar_varias', { n: p.variables.length, variables: p.variables.join(', ') }) : t('paso.desc.recodificar', { variable: p.variable, nombre: p.nombre });
    case 'categorias': return t('paso.desc.categorias', { variable: p.variable });
    case 'imputar': return t('paso.desc.imputar', { variables: (p.variables || []).join(', '), metodo: t('paso.metodo.' + p.metodo) });
    case 'unir': return t('paso.desc.unir.' + (p.forma || 'variables'), { archivo: p.archivo || '' });
    case 'agregar': {
      const por = [...(p.grupos || [])];
      if (p.fecha) por.push(t('paso.agregar_periodo_de', { periodo: t('paso.periodo.' + p.periodo), fecha: p.fecha }));
      return t('paso.desc.agregar', { por: por.join(', ') });
    }
    default: return p.tipo;
  }
}

// Lo que dejó el paso al aplicarse, en una línea (cuántos casos, cuántos valores).
export function resumenPaso(p, r) {
  if (!r || r.estado !== 'ok') return r ? (r.avisos || []).map(mensaje).join(' ') : '';
  const s = r.resumen || {};
  switch (p.tipo) {
    case 'filtro': return (s.despues === 0 ? '⚠ ' : '') + t('paso.res.filtro', { despues: entero(s.despues), antes: entero(s.antes) });
    case 'calcular': return t('paso.res.calcular', { validos: entero(s.validos), ausentes: entero(s.ausentes) });
    case 'recodificar': return t('paso.res.recodificar', { cambiados: entero(s.cambiados) });
    case 'imputar': return t('paso.res.imputar', { imputados: entero(s.imputados) });
    case 'unir': return p.forma === 'casos' ? t('paso.res.unir_casos', { agregados: entero(s.agregados) })
      : t('paso.res.unir', { emparejados: entero(s.emparejados), sin_pareja: entero(s.sin_pareja) });
    case 'agregar': {
      const incompletos = [].concat(s.incompletos ?? []);
      return t('paso.res.agregar', { antes: entero(s.antes), despues: entero(s.despues) }) +
        (incompletos.length ? ' ' + t('paso.res.agregar_incompletos', { periodos: incompletos.join(', ') }) : '');
    }
    default: return '';
  }
}

// Barra de pasos encima de la rejilla.
export function barraPasos(pasos, estados, { alEditar, alQuitar, alSubir }) {
  if (!pasos.length) return null;
  const lista = el('ol', { class: 'pasos-lista' });
  pasos.forEach((p, i) => {
    const editar = el('button', { class: 'accion', type: 'button', 'data-accion': 'editar' }, t('paso.editar'));
    editar.addEventListener('click', () => alEditar(i));
    const subir = el('button', { class: 'accion', type: 'button', title: t('paso.subir'), 'aria-label': t('paso.subir'), disabled: i === 0 }, '↑');
    subir.addEventListener('click', () => alSubir(i));
    const quitar = el('button', { class: 'accion', type: 'button', title: t('paso.quitar'), 'aria-label': t('paso.quitar'), 'data-accion': 'quitar' }, '✕');
    quitar.addEventListener('click', () => alQuitar(i));
    lista.append(el('li', { class: 'paso', 'data-tipo': p.tipo },
      el('div', { class: 'paso-texto' }, el('span', { class: 'paso-titulo' }, describirPaso(p)),
        el('span', { class: 'paso-resumen' }, resumenPaso(p, estados?.[i]))),
      el('div', { class: 'paso-acciones' }, editar, subir, quitar)));
  });
  return el('div', { class: 'pasos-barra' }, el('div', { class: 'caja-titulo' }, t('paso.titulo_lista')), lista);
}

// ---------- Editor de un paso ----------

export class EditorPaso {
  // alAplicar(paso) devuelve null si salió bien o el texto del error.
  constructor(contenedor, { motor, nombreBase, alAplicar, alCancelar, cargarAuxiliar }) {
    Object.assign(this, { contenedor, motor, nombreBase, alAplicar, alCancelar, cargarAuxiliar });
  }

  mostrar(tipo, paso, base) {
    this.tipo = tipo;
    this.base = base;
    this.paso = structuredClone(paso || this.pasoNuevo(tipo));
    const aplicar = el('button', { class: 'boton-principal', type: 'button', 'data-accion': 'aplicar' }, t('paso.aplicar'));
    const cancelar = el('button', { class: 'boton-secundario', type: 'button' }, t('paso.cancelar'));
    this.error = el('p', { class: 'paso-error', role: 'alert', hidden: true });
    aplicar.addEventListener('click', async () => {
      aplicar.disabled = true;
      this.error.hidden = true;
      try {
        const problema = this.validar() || await this.alAplicar(this.paso);
        if (problema) { this.error.textContent = problema; this.error.hidden = false; }
      } finally { aplicar.disabled = false; }
    });
    cancelar.addEventListener('click', () => this.alCancelar());
    const cuerpo = el('div', { class: 'paso-cuerpo' });
    this.contenedor.replaceChildren(
      el('div', { class: 'opciones-cabecera' }, el('h2', {}, t('paso.tipo.' + tipo))),
      el('p', { class: 'paso-ayuda' }, t('paso.ayuda.' + tipo)),
      cuerpo, this.error, el('div', { class: 'paso-botones' }, aplicar, cancelar));
    this['dibujar_' + tipo](cuerpo);
  }

  pasoNuevo(tipo) {
    switch (tipo) {
      case 'filtro': return { tipo, expresion: '' };
      case 'calcular': return { tipo, nombre: '', expresion: '' };
      case 'recodificar': return { tipo, variable: null, nombre: '', reglas: [], resto: 'igual' };
      case 'categorias': return { tipo, variable: null, orden: [], etiquetas: {} };
      case 'imputar': return { tipo, variables: [], metodo: 'mediana' };
      case 'unir': return { tipo, forma: 'variables', base: null, archivo: '', clave: [], clave_otra: [] };
      case 'agregar': return { tipo, grupos: [], fecha: null, periodo: 'mes', resumenes: [], conteo: true };
      default: return { tipo };
    }
  }

  validar() {
    const p = this.paso;
    if ((p.tipo === 'filtro' || p.tipo === 'calcular') && !p.expresion.trim()) return t('paso.falta.expresion');
    if (p.tipo === 'calcular' && !p.nombre.trim()) return t('paso.falta.nombre');
    if (['recodificar', 'categorias'].includes(p.tipo) && !p.variable) return t('paso.falta.variable');
    if (p.tipo === 'recodificar' && !(p.variables?.length > 1) && !p.nombre.trim()) return t('paso.falta.nombre');
    if (p.tipo === 'imputar' && !p.variables.length) return t('paso.falta.variables');
    if (p.tipo === 'unir' && !p.base) return t('paso.falta.archivo');
    if (p.tipo === 'unir' && p.forma !== 'casos' && (!p.clave[0] || !p.clave_otra[0])) return t('paso.falta.clave');
    if (p.tipo === 'agregar' && !p.grupos.length && !p.fecha) return t('paso.falta.grupos');
    if (p.tipo === 'agregar' && p.resumenes.some(r => !r.variable)) return t('paso.falta.variable');
    return null;
  }

  campo(titulo, ...hijos) {
    return el('div', { class: 'paso-campo' }, el('div', { class: 'campo-titulo' }, titulo), ...hijos);
  }

  selectorVariable(valor, alCambiar, filtro = () => true, base = this.base, clase = 'paso-variable') {
    const s = el('select', { class: clase },
      el('option', { value: '' }, t('paso.elegir')),
      ...base.variables.filter(filtro).map(v => el('option', { value: v.nombre, selected: v.nombre === valor }, v.nombre)));
    s.addEventListener('change', () => alCambiar(s.value || null));
    return s;
  }

  // Fórmula con la lista de variables y de funciones para insertar, y una
  // vista previa que pregunta al motor sin cambiar la base.
  editorFormula(tipoPrueba) {
    const area = el('textarea', { class: 'paso-formula', rows: 3, spellcheck: 'false', placeholder: t('paso.formula_ejemplo.' + tipoPrueba) });
    area.value = this.paso.expresion;
    const previa = el('div', { class: 'paso-previa', 'aria-live': 'polite' });
    const insertar = texto => {
      const [a, b] = [area.selectionStart, area.selectionEnd];
      area.value = area.value.slice(0, a) + texto + area.value.slice(b);
      area.focus();
      area.selectionStart = area.selectionEnd = a + texto.length;
      area.dispatchEvent(new Event('input'));
    };
    let reloj;
    area.addEventListener('input', () => {
      this.paso.expresion = area.value;
      clearTimeout(reloj);
      reloj = setTimeout(() => this.probar(tipoPrueba, previa), 400);
    });
    const variables = el('div', { class: 'paso-fichas' }, ...this.base.variables.map(v => {
      const b = el('button', { type: 'button', class: 'ficha', title: t('datos.tipo.' + v.tipo) }, iconoTipo(v.tipo), v.nombre);
      b.addEventListener('click', () => insertar(nombreEnFormula(v.nombre)));
      return b;
    }));
    const operadores = el('div', { class: 'paso-fichas' }, ...OPERADORES.map(o => {
      const b = el('button', { type: 'button', class: 'ficha operador' }, o);
      b.addEventListener('click', () => insertar(` ${o} `.replace(/^ \(| \)$/g, s => s.trim())));
      return b;
    }));
    const funciones = el('div', { class: 'paso-funciones' }, ...FUNCIONES.map(([f, ejemplo]) => {
      const b = el('button', { type: 'button', class: 'funcion', title: t('funcion.' + f) }, el('code', {}, ejemplo), el('span', {}, t('funcion.' + f)));
      b.addEventListener('click', () => insertar(ejemplo));
      return b;
    }));
    if (this.paso.expresion) setTimeout(() => this.probar(tipoPrueba, previa), 0);
    return [
      this.campo(t('paso.formula'), area, previa),
      this.campo(t('paso.variables'), variables),
      this.campo(t('paso.operadores'), operadores),
      el('details', { class: 'paso-detalles' }, el('summary', {}, t('paso.funciones')), funciones)
    ];
  }

  async probar(tipo, previa) {
    const expresion = this.paso.expresion.trim();
    if (!expresion) { previa.textContent = ''; return; }
    const r = await this.motor.sesion('probar_expresion', { nombre: this.nombreBase, expresion, tipo });
    if (expresion !== this.paso.expresion.trim()) return;
    previa.classList.toggle('con-error', r.estado !== 'ok');
    if (r.estado !== 'ok') { previa.textContent = r.avisos.map(mensaje).join(' '); return; }
    const v = r.valor;
    previa.textContent = (tipo === 'filtro' && v.cumplen === 0 ? '⚠ ' : '') + (tipo === 'filtro'
      ? t('paso.previa.filtro', { cumplen: entero(v.cumplen), total: entero(v.total) })
      : t('paso.previa.calcular', { validos: entero(v.validos), ausentes: entero(v.ausentes), primeros: [].concat(v.primeros ?? []).map(x => x ?? '·').join(', ') }));
  }

  dibujar_filtro(cuerpo) {
    cuerpo.append(...this.editorFormula('filtro'));
  }

  dibujar_calcular(cuerpo) {
    const nombre = el('input', { type: 'text', class: 'paso-nombre', value: this.paso.nombre, placeholder: t('paso.nombre_ejemplo') });
    nombre.addEventListener('input', () => { this.paso.nombre = nombre.value; });
    cuerpo.append(this.campo(t('paso.nombre_nueva'), nombre), ...this.editorFormula('calcular'));
  }

  dibujar_recodificar(cuerpo) {
    const p = this.paso;
    const tabla = el('div', { class: 'paso-reglas' });
    const nombre = el('input', { type: 'text', class: 'paso-nombre', value: p.nombre });
    nombre.addEventListener('input', () => { p.nombre = nombre.value; });
    // Con varias variables, p.variables las lista y cada una se guarda con su
    // nombre más p.sufijo; con una sola, el paso queda como siempre.
    const elegidas = () => (p.variables?.length ? p.variables : p.variable ? [p.variable] : []);
    const dibujarReglas = () => {
      tabla.replaceChildren();
      const vars = elegidas().map(n => this.base.variables.find(x => x.nombre === n)).filter(Boolean);
      if (!vars.length) return;
      const categorias = [], etiquetas = new Map();
      for (const v of vars) [].concat(v.categorias ?? []).forEach((c, i) => {
        if (!categorias.includes(c)) categorias.push(c);
        const e = [].concat(v.etiquetas ?? [])[i];
        if (e && e !== c && !etiquetas.has(c)) etiquetas.set(c, e);
      });
      if (!categorias.length) { tabla.append(el('p', { class: 'paso-ayuda' }, t('paso.recodificar_muchas'))); return; }
      if (vars.length > 1 && vars.every(v => v.tipo === 'numerica')) categorias.sort((a, b) => Number(a) - Number(b));
      tabla.append(el('div', { class: 'paso-regla encabezado' }, el('span', {}, t('paso.valor_actual')), el('span', {}, t('paso.valor_nuevo')), el('span', {}, '')));
      categorias.forEach(c => {
        const regla = p.reglas.find(r => String(r.de) === c);
        const esFaltante = !!regla?.faltante;
        const entrada = el('input', { type: 'text', 'data-de': c, value: regla && !esFaltante ? String(regla.a ?? '') : '', placeholder: t('paso.sin_cambio'), disabled: esFaltante });
        // Marcar el valor como dato faltante (el código 9 de "No respondió").
        const faltante = el('input', { type: 'checkbox', class: 'paso-faltante', 'data-faltante': c, checked: esFaltante, title: t('paso.faltante_ayuda') });
        const actualizar = () => {
          p.reglas = p.reglas.filter(r => String(r.de) !== c);
          if (faltante.checked) p.reglas.push({ de: c, a: null, faltante: true });
          else if (entrada.value !== '') p.reglas.push({ de: c, a: entrada.value.trim() });
          entrada.disabled = faltante.checked;
        };
        entrada.addEventListener('input', actualizar);
        faltante.addEventListener('change', actualizar);
        tabla.append(el('div', { class: 'paso-regla' }, el('span', {}, etiquetas.has(c) ? `${c} = ${etiquetas.get(c)}` : c), entrada,
          el('label', { class: 'paso-faltante-marco' }, faltante, t('paso.faltante'))));
      });
    };
    const sufijo = el('input', { type: 'text', class: 'paso-sufijo', value: p.sufijo ?? '_r' });
    sufijo.addEventListener('input', () => { p.sufijo = sufijo.value.trim(); });
    const campoNombre = this.campo(t('paso.nombre_destino'), nombre), campoSufijo = this.campo(t('paso.sufijo'), sufijo);
    const otras = el('div', { class: 'paso-casillas paso-otras' });
    const marco = el('details', { class: 'paso-detalles', open: p.variables?.length > 1 }, el('summary', {}, t('paso.recodificar_otras')),
      el('p', { class: 'paso-ayuda' }, t('paso.recodificar_otras_ayuda')), otras);
    const dibujarOtras = () => {
      const tipo = this.base.variables.find(x => x.nombre === p.variable)?.tipo;
      const posibles = this.base.variables.filter(v => v.nombre !== p.variable && v.tipo === tipo && [].concat(v.categorias ?? []).length);
      marco.hidden = !p.variable || !posibles.length;
      const varias = p.variables?.length > 1;
      campoNombre.hidden = varias; campoSufijo.hidden = !varias;
      let ultima = null;
      const casillas = posibles.map((v, i) => {
        const c = el('input', { type: 'checkbox', value: v.nombre, checked: !!p.variables?.includes(v.nombre) });
        c.addEventListener('click', e => {
          if (e.shiftKey && ultima !== null) for (let k = Math.min(i, ultima); k <= Math.max(i, ultima); k++) casillas[k].checked = c.checked;
          ultima = i;
          const puestas = casillas.filter(x => x.checked).map(x => x.value);
          if (puestas.length) { p.variables = [p.variable, ...puestas]; p.sufijo ??= '_r'; } else { delete p.variables; delete p.sufijo; }
          campoNombre.hidden = puestas.length > 0; campoSufijo.hidden = !puestas.length;
          // Una regla de un valor que ya no está en la lista no se aplica.
          dibujarReglas();
          const vigentes = new Set([...tabla.querySelectorAll('[data-de]')].map(x => x.dataset.de));
          p.reglas = p.reglas.filter(r => vigentes.has(String(r.de)));
        });
        return c;
      });
      otras.replaceChildren(...casillas.map(c => el('label', {}, c, ' ' + c.value)));
    };
    const variable = this.selectorVariable(p.variable, valor => {
      p.variable = valor;
      p.reglas = [];
      delete p.variables; delete p.sufijo;
      if (valor && (!p.nombre || p.nombreAutomatico)) { p.nombre = valor + '_r'; p.nombreAutomatico = true; nombre.value = p.nombre; }
      dibujarOtras();
      dibujarReglas();
    });
    nombre.addEventListener('input', () => { p.nombreAutomatico = false; });
    const resto = el('select', { class: 'paso-resto' },
      el('option', { value: 'igual', selected: p.resto !== 'faltante' }, t('paso.resto.igual')),
      el('option', { value: 'faltante', selected: p.resto === 'faltante' }, t('paso.resto.faltante')));
    resto.addEventListener('change', () => { p.resto = resto.value; });
    cuerpo.append(this.campo(t('paso.variable'), variable), marco, campoNombre, campoSufijo,
      this.campo(t('paso.reglas'), tabla), this.campo(t('paso.resto'), resto));
    dibujarOtras();
    dibujarReglas();
  }

  dibujar_categorias(cuerpo) {
    const p = this.paso;
    const lista = el('ol', { class: 'paso-orden' });
    const dibujarLista = () => {
      lista.replaceChildren();
      const v = this.base.variables.find(x => x.nombre === p.variable);
      if (!v) return;
      const categorias = [].concat(v.categorias ?? []);
      if (!categorias.length) { lista.append(el('li', { class: 'paso-ayuda' }, t('paso.recodificar_muchas'))); return; }
      const etiquetasBase = [].concat(v.etiquetas ?? []);
      if (!p.orden.length) p.orden = categorias.slice();
      // Categorías que aparecieron después (por otro paso) van al final.
      for (const c of categorias) if (!p.orden.includes(c)) p.orden.push(c);
      p.orden.forEach((c, i) => {
        const subir = el('button', { type: 'button', class: 'accion', title: t('paso.subir'), 'aria-label': t('paso.subir'), disabled: i === 0 }, '↑');
        const bajar = el('button', { type: 'button', class: 'accion', title: t('paso.bajar'), 'aria-label': t('paso.bajar'), disabled: i === p.orden.length - 1 }, '↓');
        subir.addEventListener('click', () => { [p.orden[i - 1], p.orden[i]] = [p.orden[i], p.orden[i - 1]]; dibujarLista(); });
        bajar.addEventListener('click', () => { [p.orden[i + 1], p.orden[i]] = [p.orden[i], p.orden[i + 1]]; dibujarLista(); });
        const actual = p.etiquetas[c] ?? (etiquetasBase[categorias.indexOf(c)] !== c ? etiquetasBase[categorias.indexOf(c)] : '') ?? '';
        const etiqueta = el('input', { type: 'text', value: actual || '', placeholder: t('paso.etiqueta'), 'data-valor': c });
        etiqueta.addEventListener('input', () => { p.etiquetas[c] = etiqueta.value; });
        lista.append(el('li', { class: 'paso-categoria', 'data-valor': c }, el('span', { class: 'paso-categoria-valor' }, c), etiqueta, subir, bajar));
      });
    };
    // Etiqueta de la variable ("Precio" para sat_precio): la usan los
    // títulos, los ejes y las tablas.
    const rotulo = el('input', { type: 'text', class: 'entrada-texto paso-etiqueta-variable', placeholder: t('paso.etiqueta_variable_ejemplo') });
    const ponerRotulo = () => {
      const v = this.base.variables.find(x => x.nombre === p.variable);
      rotulo.value = p.etiqueta_variable ?? v?.etiqueta ?? '';
    };
    rotulo.addEventListener('input', () => { p.etiqueta_variable = rotulo.value; });
    const variable = this.selectorVariable(p.variable, valor => { p.variable = valor; p.orden = []; p.etiquetas = {}; delete p.etiqueta_variable; ponerRotulo(); dibujarLista(); });
    cuerpo.append(this.campo(t('paso.variable'), variable), this.campo(t('paso.etiqueta_variable'), rotulo), this.campo(t('paso.orden_etiquetas'), lista));
    ponerRotulo();
    dibujarLista();
  }

  dibujar_imputar(cuerpo) {
    const p = this.paso;
    const casillas = el('div', { class: 'paso-casillas' }, ...this.base.variables.filter(v => v.tipo === 'numerica' && v.ausentes > 0 || p.variables.includes(v.nombre)).map(v => {
      const c = el('input', { type: 'checkbox', value: v.nombre, checked: p.variables.includes(v.nombre) });
      c.addEventListener('change', () => { p.variables = c.checked ? [...p.variables, v.nombre] : p.variables.filter(x => x !== v.nombre); });
      return el('label', {}, c, ` ${v.nombre} (${t('datos.ausentes', { n: v.ausentes })})`);
    }));
    if (!casillas.children.length) casillas.append(el('p', { class: 'paso-ayuda' }, t('paso.sin_faltantes')));
    const metodos = el('div', { class: 'paso-casillas' }, ...['mediana', 'media', 'moda'].map(m => {
      const r = el('input', { type: 'radio', name: 'metodo-imputar', value: m, checked: p.metodo === m });
      r.addEventListener('change', () => { if (r.checked) p.metodo = m; });
      return el('label', {}, r, ' ' + t('paso.metodo.' + m));
    }));
    cuerpo.append(this.campo(t('paso.variables_imputar'), casillas), this.campo(t('paso.metodo'), metodos));
  }

  // De muchas filas por unidad a una por unidad: transacciones a clientes,
  // días a semanas o meses.
  dibujar_agregar(cuerpo) {
    const p = this.paso;
    const vars = this.base.variables;
    const grupos = el('div', { class: 'paso-casillas paso-grupos' }, ...vars.map(v => {
      const c = el('input', { type: 'checkbox', value: v.nombre, checked: p.grupos.includes(v.nombre) });
      c.addEventListener('change', () => { p.grupos = c.checked ? [...p.grupos, v.nombre] : p.grupos.filter(x => x !== v.nombre); });
      return el('label', {}, c, ' ' + v.nombre);
    }));
    const fecha = this.selectorVariable(p.fecha, v => { p.fecha = v; periodo.disabled = !v; }, v => v.tipo !== 'numerica' || /fecha|date/i.test(v.nombre), this.base, 'paso-fecha');
    const periodo = el('select', { class: 'paso-periodo', disabled: !p.fecha },
      ...PERIODOS.map(x => el('option', { value: x, selected: p.periodo === x }, t('paso.periodo.' + x))));
    periodo.addEventListener('change', () => { p.periodo = periodo.value; });
    const filas = el('div', { class: 'paso-resumenes' });
    const dibujarResumenes = () => {
      filas.replaceChildren();
      p.resumenes.forEach((r, i) => {
        const variable = this.selectorVariable(r.variable, v => { r.variable = v; ponerNombre(); }, () => true, this.base, 'paso-resumen-variable');
        const funcion = el('select', { class: 'paso-resumen-funcion' },
          ...FUNCIONES_AGREGAR.map(f => el('option', { value: f, selected: r.funcion === f }, t('paso.funcion.' + f))));
        const nombre = el('input', { type: 'text', class: 'paso-resumen-nombre', value: r.nombre || '', placeholder: t('paso.nombre_nueva') });
        const ponerNombre = () => { if (r.nombreAutomatico !== false && r.variable) { r.nombre = `${r.variable}_${r.funcion}`; nombre.value = r.nombre; } };
        funcion.addEventListener('change', () => { r.funcion = funcion.value; ponerNombre(); });
        nombre.addEventListener('input', () => { r.nombre = nombre.value; r.nombreAutomatico = false; });
        const quitar = el('button', { type: 'button', class: 'accion', title: t('paso.quitar'), 'aria-label': t('paso.quitar') }, '✕');
        quitar.addEventListener('click', () => { p.resumenes.splice(i, 1); dibujarResumenes(); });
        filas.append(el('div', { class: 'paso-resumen-fila' }, variable, funcion, nombre, quitar));
      });
    };
    const agregar = el('button', { type: 'button', class: 'boton-secundario', 'data-accion': 'agregar-resumen' }, t('paso.agregar_resumen'));
    agregar.addEventListener('click', () => { p.resumenes.push({ variable: null, funcion: 'suma', nombre: '' }); dibujarResumenes(); });
    const conteo = el('input', { type: 'checkbox', class: 'paso-conteo', checked: p.conteo !== false });
    conteo.addEventListener('change', () => { p.conteo = conteo.checked; });
    cuerpo.append(this.campo(t('paso.agregar_grupos'), grupos),
      this.campo(t('paso.agregar_fecha'), el('div', { class: 'paso-linea' }, fecha, periodo)),
      this.campo(t('paso.agregar_resumenes'), filas, agregar),
      el('label', { class: 'paso-casilla-sola' }, conteo, ' ' + t('paso.agregar_conteo')));
    dibujarResumenes();
  }

  dibujar_unir(cuerpo) {
    const p = this.paso;
    const zonaClaves = el('div');
    const nombreArchivo = el('span', { class: 'paso-archivo' }, p.archivo || t('paso.sin_archivo'));
    const entrada = el('input', { type: 'file', accept: '.csv,.xlsx,.xls,.sav', hidden: true, id: 'entrada-union' });
    const abrir = el('button', { type: 'button', class: 'boton-secundario' }, t('paso.abrir_otra'));
    abrir.addEventListener('click', () => entrada.click());
    entrada.addEventListener('change', async () => {
      const archivo = entrada.files[0];
      entrada.value = '';
      if (!archivo) return;
      nombreArchivo.textContent = t('datos.cargando', { archivo: archivo.name });
      try {
        const { nombre, descripcion } = await this.cargarAuxiliar(archivo);
        p.base = nombre; p.archivo = archivo.name; this.otra = descripcion;
        p.clave = []; p.clave_otra = [];
        nombreArchivo.textContent = t('paso.archivo_abierto', { archivo: archivo.name, filas: entero(descripcion.filas), columnas: descripcion.columnas });
      } catch (e) {
        nombreArchivo.textContent = t('datos.error_lectura', { detalle: e.message });
      }
      dibujarClaves();
    });
    const dibujarClaves = () => {
      zonaClaves.replaceChildren();
      if (p.forma === 'casos' || !this.otra) return;
      // Por omisión, la clave de la otra base es la variable del mismo nombre.
      const ponerClave = valor => {
        p.clave = valor ? [valor] : [];
        if (valor && this.otra.variables.some(v => v.nombre === valor) && !p.clave_otra[0]) p.clave_otra = [valor];
        dibujarClaves();
      };
      zonaClaves.append(
        this.campo(t('paso.clave_base'), this.selectorVariable(p.clave[0], ponerClave, () => true, this.base, 'paso-clave')),
        this.campo(t('paso.clave_otra'), this.selectorVariable(p.clave_otra[0], v => { p.clave_otra = v ? [v] : []; }, () => true, this.otra, 'paso-clave-otra')));
    };
    const formas = el('div', { class: 'paso-casillas' }, ...['variables', 'interna', 'casos'].map(f => {
      const r = el('input', { type: 'radio', name: 'forma-unir', value: f, checked: p.forma === f });
      r.addEventListener('change', () => { if (r.checked) { p.forma = f; dibujarClaves(); } });
      return el('label', {}, r, ' ' + t('paso.forma.' + f));
    }));
    cuerpo.append(this.campo(t('paso.otra_base'), el('div', { class: 'paso-fila' }, abrir, nombreArchivo, entrada)),
      this.campo(t('paso.forma'), formas), zonaClaves);
    if (p.base) {
      this.motor.sesion('describir_base', { nombre: p.base }).then(r => {
        if (r.estado === 'ok') { this.otra = r.valor; dibujarClaves(); }
      });
    }
  }
}
