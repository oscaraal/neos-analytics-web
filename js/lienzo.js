// Lienzo para dibujar el modelo de ecuaciones estructurales, como SmartPLS
// (decisión de Óscar, 2026-12-20). Tres herramientas: mover (y elegir),
// constructo (un clic crea uno) y flecha (clic en el origen y en el destino).
// Las variables de la lista se sueltan sobre un constructo para que sean sus
// indicadores; soltadas en un lugar vacío crean un constructo nuevo.
import { t } from './i18n.js';
import { el, svg } from './util.js';
import { LIENZO, ELIPSE, geometriaModelo, bordeElipse, dentroElipse, nombreSugerido, idConstructo, cajaDelDibujo } from './modelo.js';

const AZUL = '#257de0';
const NARANJA = '#f47230';
const TINTA = '#191919';
const TINTA_SUAVE = '#666666';

export class Lienzo {
  constructor(formulario) {
    this.f = formulario;
    this.modo = 'mover';
    this.elegido = null;          // { tipo: 'constructo' | 'flecha' | 'indicador', ... }
    this.origen = null;           // constructo de donde sale la flecha en curso
    this.arrastre = null;
    this.botones = {};
    const barra = el('div', { class: 'lienzo-barra', role: 'toolbar', 'aria-label': t('modelo.herramientas') });
    for (const [modo, icono] of [['mover', '⬉'], ['constructo', '◯'], ['flecha', '→']]) {
      const b = el('button', { type: 'button', class: 'lienzo-boton', 'data-modo': modo, title: t(`modelo.modo_${modo}`), 'aria-pressed': 'false' },
        el('span', { class: 'lienzo-icono', 'aria-hidden': 'true' }, icono), t(`modelo.modo_${modo}`));
      b.addEventListener('click', () => this.cambiarModo(modo));
      this.botones[modo] = b;
      barra.append(b);
    }
    this.borrar = el('button', { type: 'button', class: 'lienzo-boton', disabled: true, title: t('modelo.borrar') }, '✕ ' + t('modelo.borrar'));
    this.borrar.addEventListener('click', () => this.borrarElegido());
    barra.append(this.borrar);
    this.ayuda = el('div', { class: 'ayuda-campo lienzo-ayuda' });
    this.svg = svg('svg', { class: 'lienzo-svg', viewBox: `0 0 ${LIENZO.ancho} ${LIENZO.alto}`, tabindex: 0, role: 'application',
      'aria-label': t('modelo.lienzo') });
    // El mensaje flota sobre la orilla de arriba del lienzo: si ocupara su
    // propio renglón, el lienzo bajaría al aparecer y subiría al quitarse.
    this.mensaje = el('div', { class: 'mensaje-campo lienzo-mensaje', role: 'status', hidden: true });
    this.marco = el('div', { class: 'lienzo-marco' }, this.svg, this.mensaje);
    this.nodo = el('div', { class: 'lienzo' }, el('div', { class: 'caja-titulo' }, t('modelo.titulo')), barra, this.ayuda, this.marco);
    this.eventos();
    this.cambiarModo('mover');
  }

  get m() { return this.f.estado.modelo; }

  cambiarModo(modo) {
    this.modo = modo;
    this.origen = null;
    for (const [k, b] of Object.entries(this.botones)) b.setAttribute('aria-pressed', String(k === modo));
    this.svg.dataset.modo = modo;
    this.ayuda.textContent = t(`modelo.ayuda_${modo}`);
    this.dibujar();
  }

  // Punto del lienzo bajo el ratón, en las unidades del dibujo.
  punto(e) {
    const p = this.svg.createSVGPoint();
    p.x = e.clientX; p.y = e.clientY;
    const q = p.matrixTransform(this.svg.getScreenCTM().inverse());
    return [q.x, q.y];
  }

  constructoEn(x, y) {
    const pos = this.geo?.posiciones || {};
    return [...this.m.nombres].reverse().find(n => pos[n] && dentroElipse(pos[n][0], pos[n][1], x, y, 1.1)) || null;
  }

  indicadorEn(x, y) {
    return (this.geo?.indicadores || []).find(i => x >= i.x && x <= i.x + i.w && y >= i.y && y <= i.y + i.h) || null;
  }

  limitar(x, y) {
    return [Math.round(Math.min(LIENZO.ancho - ELIPSE.rx - 4, Math.max(ELIPSE.rx + 4, x))),
      Math.round(Math.min(LIENZO.alto - ELIPSE.ry - 4, Math.max(ELIPSE.ry + 4, y)))];
  }

  eventos() {
    const s = this.svg;
    s.addEventListener('pointerdown', e => {
      if (this.editor) return;
      const [x, y] = this.punto(e);
      const nombre = this.constructoEn(x, y);
      if (this.modo === 'constructo') {
        if (nombre) { this.elegir({ tipo: 'constructo', nombre }); return; }
        const [px, py] = this.limitar(x, y);
        const sugerido = nombreSugerido([], n => !!this.f.problemaConNombre(n));
        this.pedirNombre(px, py, sugerido, nuevo => this.crearConstructo(nuevo, [px, py]));
        return;
      }
      if (this.modo === 'flecha') {
        if (!nombre) { this.origen = null; this.dibujar(); return; }
        if (!this.origen) { this.origen = nombre; this.dibujar(); return; }
        this.agregarFlecha(this.origen, nombre);
        this.origen = null;
        this.dibujar();
        return;
      }
      // Mover y elegir.
      if (nombre) {
        // Con variables elegidas en la lista, un clic en el constructo las agrega.
        const sel = this.f.seleccion;
        if (sel.caja === '__disponibles' && sel.nombres.size > 0) {
          this.agregarIndicadores(nombre, [...sel.nombres]);
          return;
        }
        const [cx, cy] = this.geo.posiciones[nombre];
        // Doble clic (dos clics seguidos en el mismo constructo): cambiar el
        // nombre. Se cuenta aquí porque el dibujo se rehace con cada clic.
        const ahora = Date.now();
        if (this.ultimoClic && this.ultimoClic.nombre === nombre && ahora - this.ultimoClic.cuando < 450) {
          this.ultimoClic = null;
          e.preventDefault();
          this.pedirNombre(cx, cy, nombre, nuevo => this.renombrar(nombre, nuevo), nombre);
          return;
        }
        this.ultimoClic = { nombre, cuando: ahora };
        this.arrastre = { nombre, dx: x - cx, dy: y - cy, movido: false };
        s.setPointerCapture(e.pointerId);
        this.elegir({ tipo: 'constructo', nombre });
        return;
      }
      const ind = this.indicadorEn(x, y);
      if (ind) { this.elegir({ tipo: 'indicador', nombre: ind.nombre, constructo: ind.constructo }); return; }
      const flecha = e.target.closest?.('[data-flecha]');
      if (flecha) { const [a, b] = JSON.parse(flecha.dataset.flecha); this.elegir({ tipo: 'flecha', desde: a, hacia: b }); return; }
      this.elegir(null);
    });
    s.addEventListener('pointermove', e => {
      const [x, y] = this.punto(e);
      if (this.arrastre) {
        const a = this.arrastre;
        this.m.posiciones[a.nombre] = this.limitar(x - a.dx, y - a.dy);
        a.movido = true;
        this.dibujar();
      } else if (this.modo === 'flecha' && this.origen) {
        this.goma = [x, y];
        this.dibujar();
      }
    });
    const soltar = () => {
      if (!this.arrastre) return;
      const movido = this.arrastre.movido;
      this.arrastre = null;
      // Mover no cambia las cifras: solo se redibuja el resultado.
      if (movido) this.f.alCambiar({ recalcular: false });
    };
    s.addEventListener('pointerup', soltar);
    s.addEventListener('pointercancel', soltar);
    s.addEventListener('keydown', e => {
      if (e.key === 'Delete' || e.key === 'Backspace') { e.preventDefault(); this.borrarElegido(); }
      if (e.key === 'Escape') { this.origen = null; this.elegir(null); }
    });
    // Variables arrastradas desde la lista de la base.
    s.addEventListener('dragover', e => {
      if (!this.f.arrastre) return;
      e.preventDefault();
      const [x, y] = this.punto(e);
      const sobre = this.constructoEn(x, y) || this.indicadorEn(x, y)?.constructo || null;
      if (sobre !== this.sobre) { this.sobre = sobre; this.dibujar(); }
      this.marco.classList.add('sobre');
    });
    s.addEventListener('dragleave', () => { this.sobre = null; this.marco.classList.remove('sobre'); this.dibujar(); });
    s.addEventListener('drop', e => {
      this.marco.classList.remove('sobre');
      this.sobre = null;
      const arrastre = this.f.arrastre;
      if (!arrastre) return;
      e.preventDefault();
      this.f.arrastre = null;
      const [x, y] = this.punto(e);
      const destino = this.constructoEn(x, y) || this.indicadorEn(x, y)?.constructo;
      if (destino) { this.agregarIndicadores(destino, arrastre.nombres, arrastre.desde); return; }
      const nombre = nombreSugerido(arrastre.nombres, n => !!this.f.problemaConNombre(n));
      this.crearConstructo(nombre, this.limitar(x, y), arrastre.nombres);
    });
  }

  elegir(cosa) {
    this.elegido = cosa;
    this.borrar.disabled = !cosa;
    this.dibujar();
  }

  // ---------- Cambios al modelo ----------

  crearConstructo(nombre, posicion, variables = []) {
    this.m.nombres.push(nombre);
    this.m.posiciones[nombre] = posicion;
    this.f.estado.campos[idConstructo(nombre)] = [];
    this.f.actualizarCampos();
    this.elegido = { tipo: 'constructo', nombre };
    this.borrar.disabled = false;
    if (variables.length) this.agregarIndicadores(nombre, variables);
    else { this.dibujar(); this.f.alCambiar({ recalcular: true }); }
  }

  agregarIndicadores(nombre, variables, desde = '__disponibles') {
    const campo = this.f.campos.find(c => c.constructo === nombre);
    if (campo) this.f.agregar(campo, variables, desde);
  }

  agregarFlecha(a, b) {
    if (a === b) return;
    const m = this.m;
    if (m.trayectorias.some(([x, y]) => (x === a && y === b))) return;
    if (m.trayectorias.some(([x, y]) => (x === b && y === a)) || this.alcanza(b, a)) {
      this.avisar(t('modelo.ciclo', { desde: a, hacia: b }));
      return;
    }
    m.trayectorias.push([a, b]);
    const i = n => m.nombres.indexOf(n);
    m.trayectorias.sort((p, q) => i(p[1]) - i(q[1]) || i(p[0]) - i(q[0]));
    this.f.alCambiar({ recalcular: true });
  }

  // ¿Hay un camino de flechas de a hasta b? Una flecha de b a a cerraría un ciclo.
  alcanza(a, b) {
    const visto = new Set([a]);
    const pila = [a];
    while (pila.length) {
      const n = pila.pop();
      if (n === b) return true;
      for (const [x, y] of this.m.trayectorias) if (x === n && !visto.has(y)) { visto.add(y); pila.push(y); }
    }
    return false;
  }

  renombrar(viejo, nuevo) {
    if (viejo === nuevo) return;
    const m = this.m;
    m.nombres = m.nombres.map(n => (n === viejo ? nuevo : n));
    m.trayectorias = m.trayectorias.map(tr => tr.map(n => (n === viejo ? nuevo : n)));
    m.posiciones[nuevo] = m.posiciones[viejo];
    delete m.posiciones[viejo];
    const campos = this.f.estado.campos;
    campos[idConstructo(nuevo)] = campos[idConstructo(viejo)] || [];
    delete campos[idConstructo(viejo)];
    this.f.actualizarCampos();
    if (this.elegido?.nombre === viejo) this.elegido = { tipo: 'constructo', nombre: nuevo };
    this.dibujar();
    this.f.alCambiar({ recalcular: true });
  }

  borrarElegido() {
    const e = this.elegido;
    if (!e) return;
    const m = this.m;
    if (e.tipo === 'constructo') {
      m.nombres = m.nombres.filter(n => n !== e.nombre);
      m.trayectorias = m.trayectorias.filter(tr => !tr.includes(e.nombre));
      delete m.posiciones[e.nombre];
      delete this.f.estado.campos[idConstructo(e.nombre)];
      this.f.actualizarCampos();
      this.elegir(null);
      this.f.refrescarCajas();
      this.f.alCambiar({ recalcular: true });
    } else if (e.tipo === 'flecha') {
      m.trayectorias = m.trayectorias.filter(([a, b]) => !(a === e.desde && b === e.hacia));
      this.elegir(null);
      this.f.alCambiar({ recalcular: true });
    } else if (e.tipo === 'indicador') {
      this.elegir(null);
      this.f.quitar(idConstructo(e.constructo), [e.nombre]);
    }
  }

  avisar(texto) {
    this.mensaje.textContent = texto;
    this.mensaje.hidden = false;
    clearTimeout(this.relojMensaje);
    this.relojMensaje = setTimeout(() => { this.mensaje.hidden = true; }, 8000);
  }

  // Cuadro para escribir el nombre, encima del lienzo en el lugar del clic.
  pedirNombre(x, y, inicial, alAceptar, actual = null) {
    this.cerrarEditor();
    const marco = this.marco.getBoundingClientRect();
    const p = this.svg.createSVGPoint();
    p.x = x; p.y = y;
    const q = p.matrixTransform(this.svg.getScreenCTM());
    const izq = Math.max(0, q.x - marco.left - 60), arriba = q.y - marco.top - 14;
    const entrada = el('input', { type: 'text', class: 'entrada-texto lienzo-nombre', value: inicial, maxlength: 20,
      'aria-label': t('modelo.nombre'), style: `left:${izq}px;top:${arriba}px` });
    const error = el('div', { class: 'mensaje-campo lienzo-error', hidden: true, style: `left:${izq}px;top:${arriba + 30}px` });
    const aceptar = () => {
      const nombre = entrada.value.trim();
      const problema = this.f.problemaConNombre(nombre, actual);
      if (problema) { error.textContent = problema; error.hidden = false; entrada.classList.add('invalida'); entrada.focus(); return false; }
      this.cerrarEditor();
      alAceptar(nombre);
      return true;
    };
    entrada.addEventListener('keydown', e => {
      e.stopPropagation();
      if (e.key === 'Enter') { e.preventDefault(); aceptar(); }
      if (e.key === 'Escape') { e.preventDefault(); this.cerrarEditor(); }
    });
    entrada.addEventListener('blur', () => { if (this.editor && !aceptar()) this.cerrarEditor(); });
    this.editor = [entrada, error];
    this.marco.append(entrada, error);
    entrada.focus();
    entrada.select();
  }

  cerrarEditor() {
    const editor = this.editor;
    this.editor = null;
    editor?.forEach(n => n.remove());
  }

  // ---------- Dibujo ----------

  dibujar() {
    const m = this.m;
    if (!m) return;
    m.posiciones ??= {};
    const indicadores = Object.fromEntries(m.nombres.map(n => [n, this.f.estado.campos[idConstructo(n)] || []]));
    this.geo = geometriaModelo({ nombres: m.nombres, indicadores, trayectorias: m.trayectorias, posiciones: m.posiciones });
    // Los constructos sin lugar (de un proyecto viejo) se quedan con el de fábrica.
    for (const n of m.nombres) m.posiciones[n] ??= this.geo.posiciones[n];
    const pos = this.geo.posiciones;
    // Si los indicadores salen del lienzo, el lienzo se amplía para verlos.
    if (!this.arrastre) {
      const c = cajaDelDibujo(this.geo);
      const x0 = Math.min(0, Math.floor(c.x - 8)), y0 = Math.min(0, Math.floor(c.y - 8));
      const x1 = Math.max(LIENZO.ancho, Math.ceil(c.x + c.ancho + 8)), y1 = Math.max(LIENZO.alto, Math.ceil(c.y + c.alto + 8));
      this.svg.setAttribute('viewBox', `${x0} ${y0} ${x1 - x0} ${y1 - y0}`);
    }
    const e = this.elegido;
    const hijos = [svg('defs', {},
      svg('marker', { id: 'lienzo-punta', viewBox: '0 0 10 10', refX: 9, refY: 5, markerWidth: 8, markerHeight: 8, orient: 'auto-start-reverse' },
        svg('path', { d: 'M0,0 L10,5 L0,10 z', fill: TINTA_SUAVE })),
      svg('marker', { id: 'lienzo-punta-elegida', viewBox: '0 0 10 10', refX: 9, refY: 5, markerWidth: 8, markerHeight: 8, orient: 'auto-start-reverse' },
        svg('path', { d: 'M0,0 L10,5 L0,10 z', fill: NARANJA })))];
    if (m.nombres.length === 0) {
      hijos.push(svg('text', { x: LIENZO.ancho / 2, y: LIENZO.alto / 2, 'text-anchor': 'middle', fill: '#8a93a3', 'font-size': 15 }, t('modelo.vacio')));
    }
    // Flechas entre constructos (con una zona ancha para elegirlas).
    for (const [a, b] of m.trayectorias) {
      if (!pos[a] || !pos[b]) continue;
      const [x1, y1] = bordeElipse(pos[a][0], pos[a][1], pos[b][0], pos[b][1]);
      const [x2, y2] = bordeElipse(pos[b][0], pos[b][1], pos[a][0], pos[a][1]);
      const elegida = e?.tipo === 'flecha' && e.desde === a && e.hacia === b;
      hijos.push(svg('g', { 'data-flecha': JSON.stringify([a, b]), class: 'lienzo-flecha' },
        svg('line', { x1, y1, x2, y2, stroke: 'transparent', 'stroke-width': 12 }),
        svg('line', { x1, y1, x2, y2, stroke: elegida ? NARANJA : TINTA_SUAVE, 'stroke-width': elegida ? 2.5 : 1.6,
          'marker-end': `url(#${elegida ? 'lienzo-punta-elegida' : 'lienzo-punta'})` }),
        svg('title', {}, `${a} → ${b}`)));
    }
    if (this.modo === 'flecha' && this.origen && this.goma && pos[this.origen]) {
      const [x1, y1] = bordeElipse(pos[this.origen][0], pos[this.origen][1], this.goma[0], this.goma[1]);
      hijos.push(svg('line', { x1, y1, x2: this.goma[0], y2: this.goma[1], stroke: NARANJA, 'stroke-width': 1.6, 'stroke-dasharray': '5 4', 'pointer-events': 'none' }));
    }
    // Indicadores: rectángulos con una flecha desde su constructo (modo A).
    for (const i of this.geo.indicadores) {
      const elegido = e?.tipo === 'indicador' && e.nombre === i.nombre;
      const corto = i.nombre.length > 8 ? i.nombre.slice(0, 7) + '…' : i.nombre;
      hijos.push(svg('g', { class: 'lienzo-indicador' },
        svg('line', { x1: i.bx, y1: i.by, x2: i.ax, y2: i.ay, stroke: '#9aa3b2', 'stroke-width': 1, 'marker-end': 'url(#lienzo-punta)' }),
        svg('rect', { x: i.x, y: i.y, width: i.w, height: i.h, rx: 2, fill: elegido ? '#fde3d6' : '#f3f5f8', stroke: elegido ? NARANJA : '#b9c0cc' }),
        svg('text', { x: i.x + i.w / 2, y: i.y + i.h / 2 + 4, 'text-anchor': 'middle', 'font-size': 11, fill: TINTA }, corto),
        svg('title', {}, `${i.nombre} (${i.constructo})`)));
    }
    // Constructos encima de todo.
    for (const c of this.geo.constructos) {
      const elegido = e?.tipo === 'constructo' && e.nombre === c.nombre;
      const marcado = this.origen === c.nombre || this.sobre === c.nombre;
      const vacio = (indicadores[c.nombre] || []).length === 0;
      hijos.push(svg('g', { class: 'lienzo-constructo', 'data-constructo': c.nombre },
        svg('ellipse', { cx: c.x, cy: c.y, rx: ELIPSE.rx, ry: ELIPSE.ry, fill: marcado ? '#d6e7fb' : '#eaf2fc',
          stroke: elegido || marcado ? NARANJA : AZUL, 'stroke-width': elegido || marcado ? 2.5 : 1.6, 'stroke-dasharray': vacio ? '4 3' : null }),
        svg('text', { x: c.x, y: c.y + 4, 'text-anchor': 'middle', 'font-size': 13, 'font-weight': 600, fill: TINTA }, c.nombre),
        svg('title', {}, vacio ? t('modelo.sin_indicadores', { nombre: c.nombre }) : c.nombre)));
    }
    this.svg.replaceChildren(...hijos);
  }
}
