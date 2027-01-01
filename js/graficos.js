// Gráficos en SVG dibujados desde la tabla que los respalda (requerimiento 4):
// el motor no manda dibujos, manda qué tabla y qué columnas usar.
import { t, numero, entero, porcentaje, valorP, rotulo } from './i18n.js';
import { el, svg } from './util.js';
import { ELIPSE, geometriaModelo, bordeElipse, cajaDelDibujo } from './modelo.js';

const SERIE = '#257de0';
const TINTA = '#191919';
const TINTA_SUAVE = '#666666';
const GUIA = '#e6e6e6';

// Escala "bonita" para el eje: de 4 a 6 marcas con pasos 1, 2 o 5.
// enteras: conteos, el paso es un entero (1, 2, 5, 10...) para que no se
// repitan los rótulos al redondear (0, 1, 1, 2, 2).
function marcas(min, max, cuantas = 5, enteras = false) {
  if (min === max) { min -= 1; max += 1; }
  const crudo = (max - min) / cuantas;
  const potencia = 10 ** Math.floor(Math.log10(crudo));
  let paso = (enteras ? [1, 2, 5, 10] : [1, 2, 2.5, 5, 10]).map(m => m * potencia).find(p => p >= crudo);
  if (enteras) paso = Math.max(1, Math.round(paso));
  const inicio = Math.floor(min / paso) * paso;
  const fin = Math.ceil(max / paso) * paso;
  const lista = [];
  for (let v = inicio; v <= fin + paso / 2; v += paso) lista.push(+v.toPrecision(12));
  return { lista, paso };
}

// Los decimales que necesita el paso del eje para que cada rótulo diga su
// valor exacto: 2.5 → 1 (0, 2.5, 5.0, 7.5), 0.25 → 2, 20 → 0.
function decimalesDe(paso) {
  for (let d = 0; d < 8; d++) {
    const x = paso * 10 ** d;
    if (Math.abs(x - Math.round(x)) < 1e-6 * Math.max(1, x)) return d;
  }
  return 8;
}

// Globo de ayuda al pasar el ratón: uno por gráfico.
function globo(contenedor) {
  const g = el('div', { style: 'position:absolute;pointer-events:none;background:#fff;border:1px solid #ccd;border-radius:4px;padding:6px 8px;font-size:12px;line-height:1.45;box-shadow:0 4px 14px rgba(0,0,0,.12);display:none;white-space:nowrap;z-index:5' });
  contenedor.style.position = 'relative';
  contenedor.append(g);
  return {
    mostrar(evento, lineas) {
      g.replaceChildren(...lineas.filter(Boolean).map((l, i) => el('div', i === 0 ? { style: 'font-weight:600' } : {}, l)));
      g.style.display = 'block';
      const caja = contenedor.getBoundingClientRect();
      let x = evento.clientX - caja.left + 14;
      if (x + g.offsetWidth > caja.width) x = evento.clientX - caja.left - g.offsetWidth - 14;
      g.style.left = `${x}px`;
      g.style.top = `${evento.clientY - caja.top - 10}px`;
    },
    ocultar() { g.style.display = 'none'; }
  };
}

// Gira las etiquetas del eje x si no caben derechas en su banda.
function hayQueGirar(textos, banda) {
  return textos.some(x => String(x).length * 6.6 > banda - 4);
}

// Rótulos de categoría del eje x: completos. Si no caben en una línea se
// parten en dos por los espacios; si ni así caben, se giran. extra: los
// píxeles que hay que agregar abajo para que no se corten.
function ejeCategorias(textos, banda) {
  textos = textos.map(x => String(rotulo(x)));
  const cabe = Math.max(6, Math.floor((banda - 6) / 6.6));
  const partir = texto => {
    if (texto.length <= cabe) return [texto];
    const palabras = texto.split(/\s+/);
    let uno = '', i = 0;
    while (i < palabras.length && (uno ? uno.length + 1 : 0) + palabras[i].length <= cabe) { uno = uno ? `${uno} ${palabras[i]}` : palabras[i]; i++; }
    const dos = palabras.slice(i).join(' ');
    return uno && dos.length <= cabe ? [uno, dos] : null;
  };
  const lineas = textos.map(x => partir(String(x)));
  if (lineas.every(Boolean)) return { girar: false, lineas, extra: lineas.some(l => l.length > 1) ? 14 : 0 };
  const cortos = textos.map(x => { const v = String(x); return v.length > 32 ? v.slice(0, 31) + '…' : v; });
  const largo = Math.max(...cortos.map(v => v.length));
  return { girar: true, lineas: cortos.map(v => [v]), extra: Math.max(0, Math.ceil(largo * 6.6 * 0.58) - 40) };
}

// El rótulo de una categoría bajo el eje, en una o dos líneas, o girado.
function rotuloEje(lineas, x, y, girar, relleno = TINTA) {
  const texto = svg('text', { x, y, 'text-anchor': girar ? 'end' : 'middle', fill: relleno,
    transform: girar ? `rotate(-35 ${x} ${y})` : null });
  if (lineas.length === 1) { texto.textContent = lineas[0]; return texto; }
  lineas.forEach((l, k) => { const ts = svg('tspan', { x, dy: k === 0 ? 0 : 14 }); ts.textContent = l; texto.append(ts); });
  return texto;
}

function filasComoObjetos(tabla) {
  const columnas = [].concat(tabla.columnas);
  return tabla.filas.map(f => Object.fromEntries(columnas.map((c, i) => [c, f[i]])));
}

// Diagrama de cajas con cinco números: mínimo, cuartiles y máximo. Cada
// variable va en su propio panel, con su propia escala: una escala de 1 a 5
// junto a un monto en miles quedaría aplastada en un eje común.
export function dibujarCajas(grafico, tabla, tablas, contexto) {
  const filas = filasComoObjetos(tabla);
  const [cMin, cQ1, cQ3] = [grafico.y[0], grafico.y[1], grafico.y[3]];
  if (!filas.length || !(cQ1 in filas[0]) || !(cQ3 in filas[0])) return null;
  const usables = filas.filter(f => f[cMin] !== null && f[cMin] !== undefined);
  if (!usables.length) return null;
  const variables = [...new Set(usables.map(f => f[grafico.x]))];
  // Con "Separar por", el nombre de esa variable va como título del eje x.
  const separador = rotulo(contexto?.peticion?.opciones?.grupo ?? null);
  if (variables.length <= 1) return panelCajas(grafico, usables, t(`grafico.${grafico.id}`), false, separador);
  const contenedor = el('div', { class: 'paneles' });
  for (const v of variables) {
    contenedor.append(panelCajas(grafico, usables.filter(f => f[grafico.x] === v), `${t(`grafico.${grafico.id}`)}: ${rotulo(v)}`, true, separador));
  }
  return contenedor;
}

function panelCajas(grafico, usables, titulo, enPanel, separador = null) {
  const [cMin, cQ1, cMed, cQ3, cMax] = grafico.y;
  const conGrupo = usables.some(f => f.grupo !== undefined && f.grupo !== null);
  const etiqueta = f => (conGrupo ? `${f[grafico.x]} · ${f.grupo}` : String(f[grafico.x]));
  const ancho = Math.max(enPanel ? 220 : 320, Math.min(1000, 70 + usables.length * (conGrupo ? 78 : 64)));
  const m = { izq: 52, der: 16, arr: 12, aba: 58 };
  const eje = ejeCategorias(usables.map(f => (conGrupo ? String(f.grupo) : String(f[grafico.x]))), (ancho - m.izq - m.der) / usables.length);
  if (conGrupo && eje.girar) {
    eje.girar = false; eje.extra = 0;
    eje.lineas = eje.lineas.map(([v]) => [v.length > 14 ? v.slice(0, 13) + '…' : v]);
  }
  const dosLineas = eje.lineas.some(l => l.length > 1) ? 14 : 0;
  const conTituloEje = conGrupo && separador ? 18 : 0;
  m.aba += eje.extra + conTituloEje;
  const alto = (enPanel ? 260 : 300) + eje.extra + conTituloEje;
  const { lista, paso } = marcas(Math.min(...usables.map(f => f[cMin])), Math.max(...usables.map(f => f[cMax])));
  const y0 = lista[0], y1 = lista[lista.length - 1];
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - (v - y0) / (y1 - y0));
  const banda = (ancho - m.izq - m.der) / usables.length;
  const dec = decimalesDe(paso);
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of lista) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, dec)));
  }
  const contenedor = el('div', { class: enPanel ? 'grafico panel-pequeno' : 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(contenedor);
  usables.forEach((f, i) => {
    const cx = m.izq + banda * (i + 0.5);
    const mitad = Math.min(22, banda * 0.32);
    const g = svg('g', {},
      svg('line', { x1: cx, x2: cx, y1: Y(f[cMax]), y2: Y(f[cQ3]), stroke: SERIE, 'stroke-width': 1.5 }),
      svg('line', { x1: cx, x2: cx, y1: Y(f[cQ1]), y2: Y(f[cMin]), stroke: SERIE, 'stroke-width': 1.5 }),
      svg('line', { x1: cx - mitad / 2, x2: cx + mitad / 2, y1: Y(f[cMax]), y2: Y(f[cMax]), stroke: SERIE, 'stroke-width': 1.5 }),
      svg('line', { x1: cx - mitad / 2, x2: cx + mitad / 2, y1: Y(f[cMin]), y2: Y(f[cMin]), stroke: SERIE, 'stroke-width': 1.5 }),
      svg('rect', { x: cx - mitad, y: Y(f[cQ3]), width: mitad * 2, height: Math.max(1, Y(f[cQ1]) - Y(f[cQ3])), rx: 3, fill: '#d3e5fa', stroke: SERIE, 'stroke-width': 1.5 }),
      svg('line', { x1: cx - mitad, x2: cx + mitad, y1: Y(f[cMed]), y2: Y(f[cMed]), stroke: '#0d4a94', 'stroke-width': 2.5 }),
      // Zona sensible más grande que la marca.
      svg('rect', { x: cx - banda / 2, y: m.arr, width: banda, height: alto - m.arr - m.aba, fill: 'transparent' }));
    g.addEventListener('mousemove', e => ayuda.mostrar(e, [etiqueta(f),
      `${t('col.maximo')}: ${numero(f[cMax])}`, `${t('col.percentil', { n: 75 })}: ${numero(f[cQ3])}`,
      `${t('col.mediana')}: ${numero(f[cMed])}`, `${t('col.percentil', { n: 25 })}: ${numero(f[cQ1])}`,
      `${t('col.minimo')}: ${numero(f[cMin])}`]));
    g.addEventListener('mouseleave', () => ayuda.ocultar());
    // Con grupos: el grupo bajo cada caja y la variable bajo su conjunto.
    s.append(g, rotuloEje(eje.lineas[i], cx, alto - m.aba + 14, eje.girar, conGrupo ? TINTA_SUAVE : TINTA));
  });
  // Con grupos, la variable va bajo su conjunto de cajas; en un panel por
  // variable ya está en el título.
  if (conGrupo && !enPanel) {
    let inicio = 0;
    usables.forEach((f, i) => {
      const ultimo = i === usables.length - 1 || usables[i + 1][grafico.x] !== f[grafico.x];
      if (!ultimo) return;
      const x1 = m.izq + banda * inicio + 6, x2 = m.izq + banda * (i + 1) - 6;
      s.append(svg('line', { x1, x2, y1: alto - m.aba + 24 + dosLineas, y2: alto - m.aba + 24 + dosLineas, stroke: '#bbb' }),
        svg('text', { x: (x1 + x2) / 2, y: alto - m.aba + 40 + dosLineas, 'text-anchor': 'middle', fill: TINTA, 'font-weight': 600 }, String(f[grafico.x])));
      inicio = i + 1;
    });
  }
  s.append(svg('line', { x1: m.izq, x2: m.izq, y1: m.arr, y2: alto - m.aba, stroke: '#999' }));
  if (conTituloEje) {
    s.append(svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 6, 'text-anchor': 'middle', fill: TINTA_SUAVE }, separador));
  }
  contenedor.append(s);
  return contenedor;
}

// Barras de frecuencia, un panel por variable.
export function dibujarBarras(grafico, tabla) {
  const filas = filasComoObjetos(tabla).filter(f => f[grafico.x] !== null && f[grafico.x] !== undefined);
  if (!filas.length) return null;
  const paneles = grafico.panel ? [...new Set(filas.map(f => f[grafico.panel]))] : [null];
  const contenedor = el('div');
  for (const panel of paneles) {
    const datos = filas.filter(f => panel === null || f[grafico.panel] === panel);
    const titulo = t(`grafico.${grafico.id}`, { grupo: panel ?? '' });
    const enPorcentaje = /^(porcentaje|participacion)/.test(grafico.y);
    const enteros = datos.every(f => Number.isInteger(f[grafico.y]));
    // Un eje x de números sin paneles (los deciles) lleva su título.
    const ejeNumerico = !grafico.panel && datos.every(f => typeof f[grafico.x] === 'number');
    const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
    const ayuda = globo(caja);
    // Intervalo de cada proporción, en la escala de la barra (frecuencia o %).
    const conIntervalo = grafico.inferior && datos.every(f => f[grafico.inferior] != null && f.porcentaje_valido > 0);
    const escala = f => f[grafico.y] / f.porcentaje_valido;
    const bajo = f => f[grafico.inferior] * escala(f), alto_ = f => f[grafico.superior] * escala(f);
    const globoDe = f => [ejeNumerico ? `${tituloEje(grafico.x)} ${f[grafico.x]}` : String(f[grafico.x]),
      `${tituloEje(grafico.y)}: ${valorDato(f[grafico.y])}`,
      f.porcentaje_valido != null ? `${t('col.porcentaje_valido')}: ${porcentaje(f.porcentaje_valido)}` : '',
      conIntervalo ? `${t('grafico.intervalo')}: [${porcentaje(f[grafico.inferior])}, ${porcentaje(f[grafico.superior])}]` : ''];
    const maximo = Math.max(...datos.map(f => conIntervalo ? alto_(f) : f[grafico.y]), typeof grafico.referencia === 'number' ? grafico.referencia : 0);
    const valorEjeDe = paso => v => (enPorcentaje ? porcentaje(v, decimalesDe(paso * 100)) : enteros ? entero(v) : numero(v, decimalesDe(paso)));
    function valorDato(v) { return enPorcentaje ? porcentaje(v) : enteros ? entero(v) : numero(v, 2); }
    if (grafico.horizontal) {
      // Barras horizontales: las categorías se leen completas a la izquierda.
      const largo = Math.max(...datos.map(f => String(f[grafico.x]).length));
      const m = { izq: Math.min(260, 16 + largo * 7), der: 24, arr: 10, aba: 34 };
      const fila = 30, ancho = Math.max(380, Math.min(560, m.izq + 300)), alto = m.arr + m.aba + fila * datos.length;
      const { lista, paso } = marcas(0, maximo, 5, enteros && !enPorcentaje);
      const tope = lista[lista.length - 1];
      const X = v => m.izq + (ancho - m.izq - m.der) * v / tope;
      const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
      for (const v of lista) {
        s.append(svg('line', { x1: X(v), x2: X(v), y1: m.arr, y2: alto - m.aba, stroke: GUIA }),
          svg('text', { x: X(v), y: alto - m.aba + 16, 'text-anchor': 'middle', fill: TINTA_SUAVE }, valorEjeDe(paso)(v)));
      }
      datos.forEach((f, i) => {
        const y = m.arr + fila * i, grueso = Math.min(20, fila - 6), yb = y + (fila - grueso) / 2;
        const w = X(f[grafico.y]) - m.izq, r = Math.min(4, w, grueso / 2);
        const d = `M${m.izq},${yb} H${m.izq + w - r} Q${m.izq + w},${yb} ${m.izq + w},${yb + r} V${yb + grueso - r} Q${m.izq + w},${yb + grueso} ${m.izq + w - r},${yb + grueso} H${m.izq} Z`;
        const g = svg('g', {}, svg('path', { d, fill: SERIE }));
        if (conIntervalo) {
          const cy = y + fila / 2;
          g.append(svg('line', { x1: X(bajo(f)), x2: X(alto_(f)), y1: cy, y2: cy, stroke: TINTA, 'stroke-width': 1.5 }),
            svg('line', { x1: X(bajo(f)), x2: X(bajo(f)), y1: cy - 5, y2: cy + 5, stroke: TINTA, 'stroke-width': 1.5 }),
            svg('line', { x1: X(alto_(f)), x2: X(alto_(f)), y1: cy - 5, y2: cy + 5, stroke: TINTA, 'stroke-width': 1.5 }));
        }
        g.append(svg('rect', { x: 0, y, width: ancho, height: fila, fill: 'transparent' }));
        g.addEventListener('mousemove', e => ayuda.mostrar(e, globoDe(f)));
        g.addEventListener('mouseleave', () => ayuda.ocultar());
        const texto = String(f[grafico.x]);
        s.append(g, svg('text', { x: m.izq - 8, y: y + fila / 2 + 4, 'text-anchor': 'end', fill: TINTA },
          texto.length > 36 ? texto.slice(0, 35) + '…' : texto));
      });
      s.append(svg('line', { x1: m.izq, x2: m.izq, y1: m.arr, y2: alto - m.aba, stroke: '#999' }));
      caja.append(s);
      if (conIntervalo) caja.append(leyendaIntervalo());
      contenedor.append(caja);
      continue;
    }
    const ancho = Math.max(300, Math.min(860, 70 + datos.length * 46));
    const m = { izq: 52, der: 16, arr: 14, aba: 54 };
    const eje = ejeCategorias(datos.map(f => f[grafico.x]), (ancho - m.izq - m.der) / datos.length);
    m.aba += eje.extra;
    const alto = 260 + eje.extra;
    const referencia = typeof grafico.referencia === 'number' ? grafico.referencia : null;
    const { lista, paso } = marcas(0, maximo, 5, enteros && !enPorcentaje);
    const valorEje = valorEjeDe(paso);
    const tope = lista[lista.length - 1];
    const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - v / tope);
    const banda = (ancho - m.izq - m.der) / datos.length;
    const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
    for (const v of lista) {
      s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
        svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, valorEje(v)));
    }
    datos.forEach((f, i) => {
      const anchoBarra = Math.min(48, banda - 2);
      const x = m.izq + banda * i + (banda - anchoBarra) / 2;
      const yTop = Y(f[grafico.y]);
      const h = Y(0) - yTop;
      const r = Math.min(4, h, anchoBarra / 2);
      // Extremo redondeado arriba, recto sobre la base.
      const d = `M${x},${Y(0)} V${yTop + r} Q${x},${yTop} ${x + r},${yTop} H${x + anchoBarra - r} Q${x + anchoBarra},${yTop} ${x + anchoBarra},${yTop + r} V${Y(0)} Z`;
      const g = svg('g', {}, svg('path', { d, fill: SERIE }));
      if (conIntervalo) {
        const cx = x + anchoBarra / 2;
        g.append(svg('line', { x1: cx, x2: cx, y1: Y(bajo(f)), y2: Y(alto_(f)), stroke: TINTA, 'stroke-width': 1.5 }),
          svg('line', { x1: cx - 5, x2: cx + 5, y1: Y(bajo(f)), y2: Y(bajo(f)), stroke: TINTA, 'stroke-width': 1.5 }),
          svg('line', { x1: cx - 5, x2: cx + 5, y1: Y(alto_(f)), y2: Y(alto_(f)), stroke: TINTA, 'stroke-width': 1.5 }));
      }
      g.append(svg('rect', { x: m.izq + banda * i, y: m.arr, width: banda, height: alto - m.arr - m.aba, fill: 'transparent' }));
      g.addEventListener('mousemove', e => ayuda.mostrar(e, globoDe(f)));
      g.addEventListener('mouseleave', () => ayuda.ocultar());
      const cx = m.izq + banda * (i + 0.5);
      s.append(g, rotuloEje(eje.lineas[i], cx, alto - m.aba + 14, eje.girar));
    });
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(0), y2: Y(0), stroke: '#999' }));
    if (ejeNumerico) {
      s.append(svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 10, 'text-anchor': 'middle', fill: TINTA_SUAVE }, tituloEje(grafico.x)));
    }
    if (referencia !== null) {
      s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(referencia), y2: Y(referencia), stroke: TINTA_SUAVE, 'stroke-dasharray': '5 4' }));
    }
    caja.append(s);
    if (conIntervalo) caja.append(leyendaIntervalo());
    if (referencia !== null) {
      caja.append(el('div', { class: 'leyenda' }, el('span', { class: 'muestra', style: `background:${SERIE}` }), tituloEje(grafico.y),
        el('span', { class: 'muestra linea-punteada' }), t(`grafico.referencia.${grafico.id}`, { valor: numero(referencia, 0) })));
    }
    contenedor.append(caja);
  }
  return contenedor;
}

function leyendaIntervalo() {
  return el('div', { class: 'leyenda' }, el('span', { class: 'muestra linea', style: `background:${TINTA}` }), t('grafico.intervalo'));
}

// Nombre de una columna para un eje o un globo: grafico.eje.<columna> si
// existe, si no el de la tabla.
function tituloEje(columna) {
  const dim = /^(dimension|funcion)_(\d+)$/.exec(columna);
  if (dim) return t(`col.${dim[1]}_n`, { n: dim[2] });
  const propio = t(`grafico.eje.${columna}`);
  if (propio !== `grafico.eje.${columna}`) return propio;
  const deTabla = t(`col.${columna}`);
  return deTabla === `col.${columna}` ? rotulo(columna) : deTabla;
}


// Mapa de patrones de datos perdidos: una fila por patrón, una columna por
// variable; la celda marcada es un dato perdido.
export function dibujarPatrones(grafico, tabla) {
  const filas = filasComoObjetos(tabla);
  const variables = [].concat(grafico.x);
  if (!filas.length) return null;
  const celda = 22, izq = 40, arriba = 96, derecha = 110;
  const ancho = izq + variables.length * celda + derecha;
  const alto = arriba + filas.length * celda + 8;
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': t('grafico.patrones') });
  const contenedor = el('div', { class: 'grafico' }, el('h3', {}, t('grafico.patrones')));
  const ayuda = globo(contenedor);
  variables.forEach((v, j) => {
    const x = izq + j * celda + celda / 2;
    s.append(svg('text', { x, y: arriba - 8, transform: `rotate(-55 ${x} ${arriba - 8})`, fill: TINTA }, v.length > 14 ? v.slice(0, 13) + '…' : v));
  });
  s.append(svg('text', { x: izq + variables.length * celda + 10, y: arriba - 8, fill: TINTA_SUAVE }, t('col.casos')));
  filas.forEach((f, i) => {
    const y = arriba + i * celda;
    s.append(svg('text', { x: izq - 8, y: y + celda / 2 + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, String(f[grafico.y])));
    variables.forEach((v, j) => {
      const falta = f[v] === true;
      const r = svg('rect', { x: izq + j * celda + 1, y: y + 1, width: celda - 2, height: celda - 2, rx: 3,
        fill: falta ? SERIE : '#eef1f5' });
      r.addEventListener('mousemove', e => ayuda.mostrar(e, [v, falta ? t('grafico.perdido') : t('grafico.presente'),
        `${t('col.casos')}: ${entero(f.casos)} (${porcentaje(f.porcentaje)})`]));
      r.addEventListener('mouseleave', () => ayuda.ocultar());
      s.append(r);
    });
    s.append(svg('text', { x: izq + variables.length * celda + 10, y: y + celda / 2 + 4, fill: TINTA },
      `${entero(f.casos)} (${porcentaje(f.porcentaje)})`));
  });
  contenedor.append(s, el('div', { class: 'leyenda' },
    el('span', { class: 'muestra', style: `background:${SERIE}` }), t('grafico.perdido'),
    el('span', { class: 'muestra', style: 'background:#eef1f5;border:1px solid #d5d9e0' }), t('grafico.presente')));
  return contenedor;
}

// Rango de puntuaciones z por variable, con el umbral de extremos.
export function dibujarRango(grafico, tabla) {
  const filas = filasComoObjetos(tabla);
  if (!filas.length) return null;
  const [cMin, cMax] = grafico.y;
  const ancho = Math.max(320, Math.min(900, 70 + filas.length * 56));
  const alto = 280;
  const m = { izq: 44, der: 16, arr: 12, aba: 58 };
  const umbrales = filas.map(f => f[grafico.umbral]);
  const { lista, paso } = marcas(Math.min(...filas.map(f => f[cMin]), -Math.max(...umbrales)),
    Math.max(...filas.map(f => f[cMax]), Math.max(...umbrales)));
  const y0 = lista[0], y1 = lista[lista.length - 1];
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - (v - y0) / (y1 - y0));
  const banda = (ancho - m.izq - m.der) / filas.length;
  const FUERA = '#ec4647';
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': t('grafico.rango_z') });
  for (const v of lista) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: v === 0 ? '#bbb' : GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, decimalesDe(paso))));
  }
  const contenedor = el('div', { class: 'grafico' }, el('h3', {}, t('grafico.rango_z')));
  const ayuda = globo(contenedor);
  filas.forEach((f, i) => {
    const cx = m.izq + banda * (i + 0.5);
    const u = f[grafico.umbral];
    const g = svg('g', {},
      svg('line', { x1: cx - banda * 0.32, x2: cx + banda * 0.32, y1: Y(u), y2: Y(u), stroke: TINTA_SUAVE, 'stroke-dasharray': '4 3' }),
      svg('line', { x1: cx - banda * 0.32, x2: cx + banda * 0.32, y1: Y(-u), y2: Y(-u), stroke: TINTA_SUAVE, 'stroke-dasharray': '4 3' }),
      svg('line', { x1: cx, x2: cx, y1: Y(f[cMin]), y2: Y(f[cMax]), stroke: SERIE, 'stroke-width': 3, 'stroke-linecap': 'round' }));
    for (const v of [f[cMin], f[cMax]]) {
      g.append(svg('circle', { cx, cy: Y(v), r: 5, fill: Math.abs(v) > u ? FUERA : SERIE, stroke: '#fff', 'stroke-width': 2 }));
    }
    g.append(svg('rect', { x: cx - banda / 2, y: m.arr, width: banda, height: alto - m.arr - m.aba, fill: 'transparent' }));
    g.addEventListener('mousemove', e => ayuda.mostrar(e, [String(f[grafico.x]),
      `${t('col.z_maximo')}: ${numero(f[cMax])}`, `${t('col.z_minimo')}: ${numero(f[cMin])}`,
      `${t('col.umbral')}: ±${numero(u, 2)}`, `${t('col.extremos')}: ${entero(f.extremos)}`]));
    g.addEventListener('mouseleave', () => ayuda.ocultar());
    const texto = String(f[grafico.x]);
    const girar = hayQueGirar(filas.map(d => String(d[grafico.x]).slice(0, 14)), banda);
    s.append(g, svg('text', { x: cx, y: alto - m.aba + 14, 'text-anchor': girar ? 'end' : 'middle', fill: TINTA,
      transform: girar ? `rotate(-35 ${cx} ${alto - m.aba + 14})` : null }, texto.length > 14 ? texto.slice(0, 13) + '…' : texto));
  });
  contenedor.append(s, el('div', { class: 'leyenda' },
    el('span', { class: 'muestra linea-punteada' }), t('grafico.umbral'),
    el('span', { class: 'muestra redonda', style: `background:${FUERA}` }), t('grafico.fuera_umbral')));
  return contenedor;
}

// Histograma por variable con la curva normal esperada.
export function dibujarHistograma(grafico, tabla) {
  const filas = filasComoObjetos(tabla);
  if (!filas.length) return null;
  const paneles = [...new Set(filas.map(f => f[grafico.panel]))];
  const contenedor = el('div', { class: 'paneles' });
  for (const panel of paneles) {
    const datos = filas.filter(f => f[grafico.panel] === panel);
    const titulo = t('grafico.histogramas', { grupo: panel });
    const caja = el('div', { class: 'grafico panel-pequeno' }, el('h3', {}, titulo));
    const ayuda = globo(caja);
    const ancho = 340, alto = 220;
    // Margen derecho para que la última etiqueta del eje no se corte.
    const m = { izq: 40, der: 30, arr: 10, aba: 30 };
    const x0 = datos[0][grafico.x], x1 = datos[datos.length - 1][grafico.hasta];
    const X = v => m.izq + (ancho - m.izq - m.der) * (v - x0) / (x1 - x0);
    const { lista } = marcas(0, Math.max(...datos.map(f => Math.max(f[grafico.y], f[grafico.normal]))), 4, true);
    const tope = lista[lista.length - 1];
    const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - v / tope);
    const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
    for (const v of lista) {
      s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
        svg('text', { x: m.izq - 6, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, entero(v)));
    }
    // Intervalos de ancho 1 centrados en enteros (una escala): una marca por valor.
    const porValor = datos.length <= 15 && datos.every(f => Math.abs(f[grafico.hasta] - f[grafico.x] - 1) < 1e-9 &&
      Number.isInteger(f[grafico.x] + 0.5));
    const ejeX = porValor ? { lista: datos.map(f => f[grafico.x] + 0.5), paso: 1 } : marcas(x0, x1, 4);
    for (const v of ejeX.lista.filter(v => v >= x0 - 1e-9 && v <= x1 + 1e-9)) {
      s.append(svg('text', { x: X(v), y: alto - m.aba + 16, 'text-anchor': 'middle', fill: TINTA_SUAVE }, numero(v, decimalesDe(ejeX.paso))));
    }
    datos.forEach(f => {
      const xa = X(f[grafico.x]) + 1, xb = X(f[grafico.hasta]) - 1;
      const yTop = Y(f[grafico.y]);
      const h = Y(0) - yTop;
      const r = Math.min(4, h, (xb - xa) / 2);
      const d = h <= 0 ? '' : `M${xa},${Y(0)} V${yTop + r} Q${xa},${yTop} ${xa + r},${yTop} H${xb - r} Q${xb},${yTop} ${xb},${yTop + r} V${Y(0)} Z`;
      const g = svg('g', {}, d ? svg('path', { d, fill: SERIE }) : null,
        svg('rect', { x: xa - 1, y: m.arr, width: Math.max(1, xb - xa + 2), height: alto - m.arr - m.aba, fill: 'transparent' }));
      g.addEventListener('mousemove', e => ayuda.mostrar(e, [`${numero(f[grafico.x], 2)} – ${numero(f[grafico.hasta], 2)}`,
        `${t('col.casos')}: ${entero(f[grafico.y])}`, `${t('grafico.normal')}: ${numero(f[grafico.normal], 1)}`]));
      g.addEventListener('mouseleave', () => ayuda.ocultar());
      s.append(g);
    });
    // Curva normal continua con la media y la DE de la variable (casos
    // esperados por intervalo = n · ancho · densidad); si el motor no las
    // trae, una línea por los esperados de cada intervalo.
    const media = datos[0].media, de = datos[0].de;
    let puntos;
    if (typeof media === 'number' && typeof de === 'number' && de > 0) {
      const n = datos.reduce((a, f) => a + f[grafico.y], 0);
      const anchoIntervalo = datos[0][grafico.hasta] - datos[0][grafico.x];
      const densidad = v => Math.exp(-0.5 * ((v - media) / de) ** 2) / (de * Math.sqrt(2 * Math.PI));
      const pasos = 80;
      puntos = Array.from({ length: pasos + 1 }, (_, i) => {
        const v = x0 + (x1 - x0) * i / pasos;
        return `${X(v)},${Y(Math.min(tope, n * anchoIntervalo * densidad(v)))}`;
      }).join(' ');
    } else {
      puntos = datos.map(f => `${X((f[grafico.x] + f[grafico.hasta]) / 2)},${Y(f[grafico.normal])}`).join(' ');
    }
    s.append(svg('polyline', { points: puntos, fill: 'none', stroke: TINTA, 'stroke-width': 2, 'stroke-linejoin': 'round', 'pointer-events': 'none' }),
      svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(0), y2: Y(0), stroke: '#999' }));
    caja.append(s);
    contenedor.append(caja);
  }
  contenedor.append(el('div', { class: 'leyenda', style: 'flex-basis:100%' },
    el('span', { class: 'muestra', style: `background:${SERIE}` }), t('col.casos'),
    el('span', { class: 'muestra linea', style: `background:${TINTA}` }), t('grafico.normal')));
  return contenedor;
}

// Colores por categoría, en orden fijo (nunca rotados).
const CATEGORICOS = ['#257de0', '#f47230', '#00b894', '#f2a600', '#ee7fac', '#008a17', '#6a4ce2', '#ec4647'];

// Medias con su intervalo de confianza; un panel por variable si hay grupos.
export function dibujarMedias(grafico, tabla) {
  const filas = filasComoObjetos(tabla).filter(f => f[grafico.y] !== null && f[grafico.y] !== undefined);
  if (!filas.length || !(grafico.inferior in filas[0])) return null;
  const paneles = grafico.panel ? [...new Set(filas.map(f => f[grafico.panel]))] : [null];
  const contenedor = el('div', { class: 'paneles' });
  const propio = t(`grafico.${grafico.id}`, { categoria: grafico.categoria ?? '', variable: grafico.variable ?? '' });
  const titulo0 = grafico.id !== 'medias' && propio !== `grafico.${grafico.id}` ? propio : t('grafico.medias');
  // En porcentaje (una proporción con su intervalo) y con un grupo destacado
  // en color y los demás en gris.
  const fmt = (v, d) => (grafico.porcentaje ? porcentaje(v, d) : numero(v, d));
  const colorDe = f => (grafico.destacar == null || String(f[grafico.x]) === String(grafico.destacar) ? SERIE : '#a3abb5');
  const extra = grafico.referencia !== undefined && grafico.referencia !== null ? [grafico.referencia] : [];
  for (const panel of paneles) {
    const datos = filas.filter(f => panel === null || f[grafico.panel] === panel);
    const titulo = panel === null ? titulo0 : `${titulo0}: ${panel}`;
    const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
    const ayuda = globo(caja);
    const ancho = Math.max(260, Math.min(760, 80 + datos.length * 90));
    const m = { izq: 56, der: 16, arr: 12, aba: 48 };
    const eje = ejeCategorias(datos.map(f => f[grafico.x]), (ancho - m.izq - m.der) / datos.length);
    m.aba += eje.extra;
    const alto = 260 + eje.extra;
    const bajos = datos.map(f => f[grafico.inferior]), altos = datos.map(f => f[grafico.superior]);
    const { lista, paso } = marcas(Math.min(...bajos, ...extra), Math.max(...altos, ...extra), 5);
    const y0 = lista[0], y1 = lista[lista.length - 1];
    const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - (v - y0) / (y1 - y0));
    const banda = (ancho - m.izq - m.der) / datos.length;
    const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
    for (const v of lista) {
      s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
        svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, fmt(v, decimalesDe(grafico.porcentaje ? paso * 100 : paso))));
    }
    if (extra.length) {
      s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(extra[0]), y2: Y(extra[0]), stroke: TINTA_SUAVE, 'stroke-dasharray': '5 4' }));
    }
    const etiquetas = datos.map(f => String(f[grafico.x]));
    datos.forEach((f, i) => {
      const cx = m.izq + banda * (i + 0.5);
      const color = colorDe(f);
      const g = svg('g', {},
        svg('line', { x1: cx, x2: cx, y1: Y(f[grafico.inferior]), y2: Y(f[grafico.superior]), stroke: color, 'stroke-width': 2 }),
        svg('line', { x1: cx - 7, x2: cx + 7, y1: Y(f[grafico.inferior]), y2: Y(f[grafico.inferior]), stroke: color, 'stroke-width': 2 }),
        svg('line', { x1: cx - 7, x2: cx + 7, y1: Y(f[grafico.superior]), y2: Y(f[grafico.superior]), stroke: color, 'stroke-width': 2 }),
        svg('circle', { cx, cy: Y(f[grafico.y]), r: 5.5, fill: color, stroke: '#fff', 'stroke-width': 2 }),
        svg('rect', { x: cx - banda / 2, y: m.arr, width: banda, height: alto - m.arr - m.aba, fill: 'transparent' }));
      g.addEventListener('mousemove', e => ayuda.mostrar(e, [etiquetas[i], `${t(grafico.porcentaje ? 'col.porcentaje' : 'col.media')}: ${fmt(f[grafico.y])}`,
        `${t('grafico.intervalo')}: [${fmt(f[grafico.inferior])}, ${fmt(f[grafico.superior])}]`,
        f.casos !== undefined ? `${t('col.casos')}: ${entero(f.casos)}` : '']));
      g.addEventListener('mouseleave', () => ayuda.ocultar());
      s.append(g, rotuloEje(eje.lineas[i], cx, alto - m.aba + 16, eje.girar));
    });
    s.append(svg('line', { x1: m.izq, x2: m.izq, y1: m.arr, y2: alto - m.aba, stroke: '#999' }));
    caja.append(s);
    contenedor.append(caja);
  }
  contenedor.append(el('div', { class: 'leyenda', style: 'flex-basis:100%' },
    el('span', { class: 'muestra redonda', style: `background:${SERIE}` }), t(grafico.porcentaje ? 'col.porcentaje' : 'col.media'),
    el('span', { class: 'muestra linea', style: `background:${SERIE}` }), t('grafico.intervalo'),
    extra.length ? [el('span', { class: 'muestra linea-punteada' }), t('grafico.valor_prueba', { valor: numero(grafico.referencia, 2) })] : null));
  return contenedor;
}

// Barras agrupadas: categorías de x en el eje, una barra por categoría de color.
export function dibujarBarrasAgrupadas(grafico, tabla) {
  const filas = filasComoObjetos(tabla);
  if (!filas.length) return null;
  const xs = [...new Set(filas.map(f => f[grafico.x]))];
  const colores = [...new Set(filas.map(f => f[grafico.color]))];
  const titulo = t(`grafico.${grafico.id}`, { x: grafico.x, color: grafico.color });
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const porGrupo = Math.min(colores.length * 30 + 24, 200);
  const ancho = Math.max(320, Math.min(900, 70 + xs.length * porGrupo));
  const m = { izq: 52, der: 16, arr: 12, aba: 48 };
  const eje = ejeCategorias(xs, (ancho - m.izq - m.der) / xs.length);
  m.aba += eje.extra;
  const alto = 280 + eje.extra;
  const enPorcentaje = /^porcentaje/.test(grafico.y);
  const { lista, paso } = marcas(0, Math.max(...filas.map(f => f[grafico.y] ?? 0)), 5, !enPorcentaje);
  const tope = lista[lista.length - 1];
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - v / tope);
  const banda = (ancho - m.izq - m.der) / xs.length;
  const anchoBarra = Math.min(28, (banda - 16) / colores.length - 2);
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of lista) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, enPorcentaje ? porcentaje(v, decimalesDe(paso * 100)) : entero(v)));
  }
  xs.forEach((xv, i) => {
    const inicio = m.izq + banda * i + (banda - colores.length * (anchoBarra + 2)) / 2;
    colores.forEach((cv, j) => {
      const f = filas.find(r => r[grafico.x] === xv && r[grafico.color] === cv);
      if (!f) return;
      const x = inicio + j * (anchoBarra + 2);
      const yTop = Y(f[grafico.y]);
      const h = Y(0) - yTop;
      const r = Math.min(4, h, anchoBarra / 2);
      const d = h <= 0 ? `M${x},${Y(0)} H${x + anchoBarra}` : `M${x},${Y(0)} V${yTop + r} Q${x},${yTop} ${x + r},${yTop} H${x + anchoBarra - r} Q${x + anchoBarra},${yTop} ${x + anchoBarra},${yTop + r} V${Y(0)} Z`;
      const g = svg('g', {}, svg('path', { d, fill: CATEGORICOS[j % CATEGORICOS.length] }),
        svg('rect', { x: x - 1, y: m.arr, width: anchoBarra + 2, height: alto - m.arr - m.aba, fill: 'transparent' }));
      g.addEventListener('mousemove', e => ayuda.mostrar(e, [`${xv} · ${cv}`,
        enPorcentaje ? porcentaje(f[grafico.y]) : entero(f[grafico.y]),
        f.observada !== undefined ? `${t('col.observada')}: ${entero(f.observada)}` : '']));
      g.addEventListener('mouseleave', () => ayuda.ocultar());
      s.append(g);
    });
    s.append(rotuloEje(eje.lineas[i], m.izq + banda * (i + 0.5), alto - m.aba + 16, eje.girar));
  });
  s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(0), y2: Y(0), stroke: '#999' }),
    svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 8, 'text-anchor': 'middle', fill: TINTA_SUAVE }, grafico.x));
  caja.append(s, el('div', { class: 'leyenda' }, el('span', { style: 'color:#666;margin-right:4px' }, `${grafico.color}:`),
    colores.map((cv, j) => [el('span', { class: 'muestra', style: `background:${CATEGORICOS[j % CATEGORICOS.length]}` }), String(cv)])));
  return caja;
}

// Mapa de calor de correlaciones: matriz simétrica, azul positivo y rojo
// negativo, gris en cero.
function mezclar(a, b, k) {
  const h = x => [1, 3, 5].map(i => parseInt(x.slice(i, i + 2), 16));
  const [ra, ga, ba] = h(a), [rb, gb, bb] = h(b);
  const c = (x, y) => Math.round(x + (y - x) * k).toString(16).padStart(2, '0');
  return `#${c(ra, rb)}${c(ga, gb)}${c(ba, bb)}`;
}
export function dibujarMapaCalor(grafico, tabla) {
  // Cargas factoriales: x es la lista de factores (con un solo factor llega
  // como texto suelto); el mapa de correlaciones trae la columna del valor.
  if (Array.isArray(grafico.x) || !grafico.valor) return dibujarMatrizCargas({ ...grafico, x: [].concat(grafico.x) }, tabla);
  const filas = filasComoObjetos(tabla);
  if (!filas.length || typeof grafico.x !== 'string') return null;
  const variables = [...new Set(filas.flatMap(f => [f[grafico.x], f[grafico.y]]))];
  const valor = (a, b) => {
    if (a === b) return 1;
    const f = filas.find(r => (r[grafico.x] === a && r[grafico.y] === b) || (r[grafico.x] === b && r[grafico.y] === a));
    return f ? f[grafico.valor] : null;
  };
  const celda = Math.max(38, Math.min(64, 420 / variables.length));
  const izq = 110, arriba = 10;
  const ancho = izq + variables.length * celda + 10;
  const alto = arriba + variables.length * celda + 64;
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  variables.forEach((a, i) => {
    const corto = a.length > 15 ? a.slice(0, 14) + '…' : a;
    s.append(svg('text', { x: izq - 8, y: arriba + i * celda + celda / 2 + 4, 'text-anchor': 'end', fill: TINTA }, corto));
    const cx = izq + i * celda + celda / 2, cy = arriba + variables.length * celda + 10;
    s.append(svg('text', { x: cx, y: cy, 'text-anchor': 'end', transform: `rotate(-45 ${cx} ${cy})`, fill: TINTA }, corto));
    variables.forEach((b, j) => {
      const r = valor(a, b);
      const color = r === null ? '#fafafa' : mezclar('#efefef', r >= 0 ? '#257de0' : '#d64545', Math.min(1, Math.abs(r)));
      const x = izq + j * celda, y = arriba + i * celda;
      const rect = svg('rect', { x: x + 1, y: y + 1, width: celda - 2, height: celda - 2, rx: 3, fill: color });
      const fuerte = r !== null && Math.abs(r) > 0.55;
      const texto = svg('text', { x: x + celda / 2, y: y + celda / 2 + 4, 'text-anchor': 'middle', fill: fuerte ? '#fff' : TINTA, 'pointer-events': 'none' },
        r === null ? '' : numero(r, 2).replace(/^(−?)0\./, '$1.'));
      rect.addEventListener('mousemove', e => {
        const f = filas.find(q => (q[grafico.x] === a && q[grafico.y] === b) || (q[grafico.x] === b && q[grafico.y] === a));
        ayuda.mostrar(e, [`${a} · ${b}`, `r = ${numero(r, 3)}`, f && f.p !== undefined ? `p ${valorP(f.p).startsWith('<') ? valorP(f.p) : '= ' + valorP(f.p)}` : '',
          f && f.casos !== undefined ? `${t('col.casos')}: ${entero(f.casos)}` : '']);
      });
      rect.addEventListener('mouseleave', () => ayuda.ocultar());
      s.append(rect, texto);
    });
  });
  caja.append(s, el('div', { class: 'leyenda' },
    el('span', { class: 'muestra', style: 'background:#d64545' }), '−1',
    el('span', { class: 'muestra', style: 'background:#efefef;border:1px solid #ddd' }), '0',
    el('span', { class: 'muestra', style: 'background:#257de0' }), '+1'));
  return caja;
}

// Puntos en dos ejes. Sirve para los residuos de la regresión (con la línea
// del cero y los umbrales) y para el mapa del discriminante (un color por
// grupo y sus centroides). Con una sola función, cada grupo va en su franja.
export function dibujarDispersion(grafico, tabla, tablas) {
  // Un gráfico por panel (el Q-Q de cada variable).
  if (grafico.panel) {
    const iPanel = tabla.columnas.indexOf(grafico.panel);
    const paneles = [...new Set(tabla.filas.map(f => f[iPanel]))];
    const contenedor = el('div');
    for (const v of paneles) {
      const nodo = dibujarDispersion({ ...grafico, panel: null, panelValor: v },
        { ...tabla, filas: tabla.filas.filter(f => f[iPanel] === v) }, tablas);
      if (nodo) contenedor.append(nodo);
    }
    return contenedor.children.length ? contenedor : null;
  }
  const filas = filasComoObjetos(tabla).filter(f => typeof f[grafico.x] === 'number');
  if (!filas.length) return null;
  // Rectas de ajuste (a + b x): una, una por grupo o la de cada panel.
  const rectas = grafico.rectas && tablas?.get(grafico.rectas) ? filasComoObjetos(tablas.get(grafico.rectas))
    .filter(r => typeof r.a === 'number' && typeof r.b === 'number')
    .filter(r => grafico.panelValor === undefined || r.variable === grafico.panelValor) : [];
  const unEje = !grafico.y;
  const grupos = grafico.grupo ? [...new Set(filas.map(f => String(f[grafico.grupo])))].sort() : [];
  const color = g => (grupos.indexOf(g) < CATEGORICOS.length ? CATEGORICOS[grupos.indexOf(g)] : '#999999');
  const umbral = typeof grafico.umbral === 'number' ? grafico.umbral : null;
  const centros = grafico.centros && tablas?.get(grafico.centros) ? filasComoObjetos(tablas.get(grafico.centros)) : [];
  const titulo = t(`grafico.${grafico.id}`, { grupo: grafico.panelValor ?? '', x: grafico.x, y: grafico.y });
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const ancho = 560, alto = unEje ? Math.max(160, 70 + grupos.length * 46) : 380;
  const m = { izq: unEje ? 110 : 56, der: 18, arr: 14, aba: 46 };
  const xs = [...filas.map(f => f[grafico.x]), ...centros.map(f => f[grafico.x])];
  const ex = marcas(Math.min(...xs), Math.max(...xs), 6);
  const X = v => m.izq + (ancho - m.izq - m.der) * (v - ex.lista[0]) / (ex.lista[ex.lista.length - 1] - ex.lista[0]);
  let Y, ey = null;
  if (unEje) {
    const banda = (alto - m.arr - m.aba) / Math.max(1, grupos.length);
    // Desplazamiento vertical fijo por caso (no aleatorio) para que los
    // puntos no se encimen y el gráfico salga igual cada vez.
    Y = (f, i) => m.arr + banda * (grupos.indexOf(String(f[grafico.grupo])) + 0.5) + (((i * 0.618034) % 1) - 0.5) * banda * 0.6;
  } else {
    const xMin = Math.min(...filas.map(f => f[grafico.x])), xMax = Math.max(...filas.map(f => f[grafico.x]));
    const ys = [...filas.map(f => f[grafico.y]), ...centros.map(f => f[grafico.y]), ...(umbral !== null ? [umbral, -umbral] : []),
      ...rectas.flatMap(r => [r.a + r.b * xMin, r.a + r.b * xMax])];
    ey = marcas(Math.min(...ys), Math.max(...ys), 6);
    const y0 = ey.lista[0], y1 = ey.lista[ey.lista.length - 1];
    Y = f => m.arr + (alto - m.arr - m.aba) * (1 - ((typeof f === 'number' ? f : f[grafico.y]) - y0) / (y1 - y0));
  }
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of ex.lista) {
    s.append(svg('line', { x1: X(v), x2: X(v), y1: m.arr, y2: alto - m.aba, stroke: GUIA }),
      svg('text', { x: X(v), y: alto - m.aba + 16, 'text-anchor': 'middle', fill: TINTA_SUAVE }, numero(v, decimalesDe(ex.paso))));
  }
  if (ey) {
    for (const v of ey.lista) {
      s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
        svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, decimalesDe(ey.paso))));
    }
  } else {
    grupos.forEach((g, k) => {
      const yc = m.arr + (alto - m.arr - m.aba) / grupos.length * (k + 0.5);
      s.append(svg('text', { x: m.izq - 10, y: yc + 4, 'text-anchor': 'end', fill: TINTA }, g.length > 14 ? g.slice(0, 13) + '…' : g));
    });
  }
  if (umbral !== null && ey) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(0), y2: Y(0), stroke: '#999' }));
    for (const u of [umbral, -umbral]) {
      s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(u), y2: Y(u), stroke: TINTA_SUAVE, 'stroke-dasharray': '5 4' }));
    }
  }
  const FUERA = CATEGORICOS[1];
  const capa = svg('g', {});
  const capaRectas = svg('g', { 'pointer-events': 'none' });
  // Rectas (la diagonal del Q-Q, las de ajuste) encima de los puntos, con un
  // borde blanco para que se vean aun donde los puntos se juntan.
  if (ey) {
    for (const r of rectas) {
      const propios = grafico.rectas_por ? filas.filter(f => String(f[grafico.rectas_por]) === String(r.grupo)) : filas;
      if (!propios.length) continue;
      const x1 = Math.min(...propios.map(f => f[grafico.x])), x2 = Math.max(...propios.map(f => f[grafico.x]));
      const trazo = grafico.rectas_por ? color(String(r.grupo)) : '#1f2937';
      const extremos = { x1: X(x1), x2: X(x2), y1: Y(r.a + r.b * x1), y2: Y(r.a + r.b * x2) };
      capaRectas.append(svg('line', { ...extremos, stroke: '#ffffff', 'stroke-width': 5, 'stroke-opacity': 0.85, 'stroke-linecap': 'round' }),
        svg('line', { ...extremos, stroke: trazo, 'stroke-width': 2.5, 'stroke-linecap': 'round' }));
    }
  }
  filas.forEach((f, i) => {
    const fuera = umbral !== null && Math.abs(f[grafico.y]) > umbral;
    const relleno = grafico.grupo ? color(String(f[grafico.grupo])) : (fuera ? FUERA : SERIE);
    // Sin borde blanco: donde se juntan muchos puntos, el borde tapaba a los vecinos.
    const punto = svg('circle', { cx: X(f[grafico.x]), cy: Y(f, i), r: filas.length > 300 ? 3 : 4, fill: relleno, 'fill-opacity': 0.55, stroke: relleno, 'stroke-opacity': 0.9, 'stroke-width': 0.6 });
    punto.addEventListener('mousemove', e => ayuda.mostrar(e, [
      grafico.etiqueta ? `${t('col.caso')} ${f[grafico.etiqueta]}` : (grafico.grupo ? String(f[grafico.grupo]) : ''),
      grafico.grupo && grafico.etiqueta ? String(f[grafico.grupo]) : '',
      `${tituloEje(grafico.x)}: ${numero(f[grafico.x])}`, unEje ? '' : `${tituloEje(grafico.y)}: ${numero(f[grafico.y])}`]));
    punto.addEventListener('mouseleave', () => ayuda.ocultar());
    capa.append(punto);
  });
  s.append(capa, capaRectas);
  // Centroides: marca más grande con anillo y su nombre. Los nombres se
  // separan si quedarían encimados.
  const ubicados = centros.map(f => {
    const g = String(f[grafico.grupo]);
    const cx = X(f[grafico.x]);
    const cy = unEje ? m.arr + (alto - m.arr - m.aba) / grupos.length * (grupos.indexOf(g) + 0.5) : Y(f[grafico.y]);
    return { f, g, cx, cy, ty: cy - 10 };
  }).sort((a, b) => a.ty - b.ty);
  ubicados.forEach((u, k) => {
    for (const previo of ubicados.slice(0, k)) {
      if (Math.abs(previo.cx - u.cx) < 90 && u.ty - previo.ty < 15) u.ty = previo.ty + 15;
    }
  });
  ubicados.forEach(({ f, g, cx, cy, ty }) => {
    const marca = svg('g', {},
      svg('rect', { x: cx - 7, y: cy - 7, width: 14, height: 14, rx: 2, fill: color(g), stroke: '#fff', 'stroke-width': 2, transform: `rotate(45 ${cx} ${cy})` }),
      svg('text', { x: cx + 12, y: ty, fill: TINTA, 'font-weight': 600, stroke: '#fff', 'stroke-width': 3, 'paint-order': 'stroke' }, g));
    marca.addEventListener('mousemove', e => ayuda.mostrar(e, [`${t('grafico.centroide')}: ${g}`,
      `${tituloEje(grafico.x)}: ${numero(f[grafico.x])}`, unEje ? '' : `${tituloEje(grafico.y)}: ${numero(f[grafico.y])}`]));
    marca.addEventListener('mouseleave', () => ayuda.ocultar());
    s.append(marca);
  });
  s.append(svg('line', { x1: m.izq, x2: m.izq, y1: m.arr, y2: alto - m.aba, stroke: '#999' }),
    svg('line', { x1: m.izq, x2: ancho - m.der, y1: alto - m.aba, y2: alto - m.aba, stroke: '#999' }),
    svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 8, 'text-anchor': 'middle', fill: TINTA_SUAVE }, tituloEje(grafico.x)));
  if (!unEje) {
    const yc = m.arr + (alto - m.arr - m.aba) / 2;
    s.append(svg('text', { x: 14, y: yc, 'text-anchor': 'middle', fill: TINTA_SUAVE, transform: `rotate(-90 14 ${yc})` }, tituloEje(grafico.y)));
  }
  caja.append(s);
  if (grupos.length) {
    caja.append(el('div', { class: 'leyenda' }, grupos.flatMap(g => [el('span', { class: 'muestra redonda', style: `background:${color(g)}` }), g]),
      centros.length ? [el('span', { class: 'muestra rombo', style: `background:${TINTA_SUAVE}` }), t('grafico.centroides_leyenda')] : null));
  } else if (umbral !== null) {
    caja.append(el('div', { class: 'leyenda' }, el('span', { class: 'muestra redonda', style: `background:${SERIE}` }), t('grafico.dentro_umbral'),
      el('span', { class: 'muestra redonda', style: `background:${FUERA}` }), t('grafico.fuera_umbral_residuo', { umbral: numero(umbral, 0) }),
      el('span', { class: 'muestra linea-punteada' }), t('grafico.umbral_residuo', { umbral: numero(umbral, 0) })));
  }
  return caja;
}

// Curva de ganancias acumuladas: qué parte de los eventos se captura al
// contactar los primeros deciles, contra la diagonal del azar.
export function dibujarLineas(grafico, tabla, tablas) {
  if (grafico.futuro) return dibujarSerieTiempo(grafico, tabla, tablas);
  if (Array.isArray(grafico.y)) return dibujarSeries(grafico, tabla);
  const filas = filasComoObjetos(tabla).filter(f => typeof f[grafico.y] === 'number');
  if (!filas.length) return null;
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const ancho = 520, alto = 320;
  const m = { izq: 56, der: 18, arr: 14, aba: 46 };
  const n = filas.length;
  const X = k => m.izq + (ancho - m.izq - m.der) * k / n;
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - v);
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of [0, 0.25, 0.5, 0.75, 1]) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, porcentaje(v, 0)));
  }
  filas.forEach((f, k) => {
    s.append(svg('text', { x: X(k + 1), y: alto - m.aba + 16, 'text-anchor': 'middle', fill: TINTA_SUAVE }, String(f[grafico.x])));
  });
  s.append(svg('line', { x1: X(0), y1: Y(0), x2: X(n), y2: Y(1), stroke: TINTA_SUAVE, 'stroke-dasharray': '5 4' }));
  const puntos = [[X(0), Y(0)], ...filas.map((f, k) => [X(k + 1), Y(f[grafico.y])])];
  s.append(svg('path', { d: 'M' + puntos.map(p => p.join(',')).join(' L'), fill: 'none', stroke: SERIE, 'stroke-width': 2, 'stroke-linejoin': 'round' }));
  filas.forEach((f, k) => {
    const g = svg('g', {}, svg('circle', { cx: X(k + 1), cy: Y(f[grafico.y]), r: 4, fill: SERIE, stroke: '#fff', 'stroke-width': 2 }),
      svg('rect', { x: X(k + 0.5), y: m.arr, width: X(1) - X(0), height: alto - m.arr - m.aba, fill: 'transparent' }));
    g.addEventListener('mousemove', e => ayuda.mostrar(e, [`${tituloEje(grafico.x)} ${f[grafico.x]}`,
      `${tituloEje(grafico.y)}: ${porcentaje(f[grafico.y])}`, `${t('grafico.azar')}: ${porcentaje((k + 1) / n)}`,
      f.lift_acumulado !== undefined ? `${t('col.lift_acumulado')}: ${numero(f.lift_acumulado, 2)}` : '']));
    g.addEventListener('mouseleave', () => ayuda.ocultar());
    s.append(g);
  });
  s.append(svg('line', { x1: m.izq, x2: m.izq, y1: m.arr, y2: alto - m.aba, stroke: '#999' }),
    svg('line', { x1: m.izq, x2: ancho - m.der, y1: alto - m.aba, y2: alto - m.aba, stroke: '#999' }),
    svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 8, 'text-anchor': 'middle', fill: TINTA_SUAVE }, tituloEje(grafico.x)));
  caja.append(s, el('div', { class: 'leyenda' }, el('span', { class: 'muestra linea', style: `background:${SERIE}` }), t('grafico.modelo'),
    el('span', { class: 'muestra linea-punteada' }), t('grafico.azar')));
  return caja;
}

// Varias series sobre un eje x de números (sedimentación: valores propios
// de los datos y medias de los aleatorios del análisis paralelo).
function dibujarSeries(grafico, tabla) {
  const filas = filasComoObjetos(tabla).filter(f => typeof f[grafico.x] === 'number');
  if (!filas.length) return null;
  const series = grafico.y.filter(c => c in filas[0]);
  const referencia = typeof grafico.referencia === 'number' ? grafico.referencia : null;
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const ancho = Math.max(380, Math.min(620, 120 + filas.length * 34)), alto = 300;
  const m = { izq: 52, der: 18, arr: 14, aba: 46 };
  const valores = filas.flatMap(f => series.map(c => f[c])).filter(v => typeof v === 'number');
  const ey = marcas(Math.min(0, ...valores), Math.max(...valores, referencia ?? 0), 5);
  const y0 = ey.lista[0], y1 = ey.lista[ey.lista.length - 1];
  const xs = filas.map(f => f[grafico.x]);
  const xMin = Math.min(...xs), xMax = Math.max(...xs);
  const X = v => m.izq + 12 + (ancho - m.izq - m.der - 24) * (xMax === xMin ? 0.5 : (v - xMin) / (xMax - xMin));
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - (v - y0) / (y1 - y0));
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of ey.lista) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, decimalesDe(ey.paso))));
  }
  const textoX = v => (grafico.x_porcentaje ? porcentaje(v, 0) : String(v));
  filas.forEach(f => s.append(svg('text', { x: X(f[grafico.x]), y: alto - m.aba + 16, 'text-anchor': 'middle', fill: TINTA_SUAVE }, textoX(f[grafico.x]))));
  if (referencia !== null) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(referencia), y2: Y(referencia), stroke: TINTA_SUAVE, 'stroke-dasharray': '5 4' }));
  }
  series.forEach((c, k) => {
    const color = CATEGORICOS[k];
    const puntos = filas.filter(f => typeof f[c] === 'number').map(f => [X(f[grafico.x]), Y(f[c])]);
    s.append(svg('path', { d: 'M' + puntos.map(p => p.join(',')).join(' L'), fill: 'none', stroke: color, 'stroke-width': 2, 'stroke-linejoin': 'round' }));
    puntos.forEach(([px, py]) => s.append(svg('circle', { cx: px, cy: py, r: 4, fill: color, stroke: '#fff', 'stroke-width': 2, 'pointer-events': 'none' })));
  });
  // Una zona sensible por valor de x con todas las series.
  const paso = filas.length > 1 ? X(xs[1]) - X(xs[0]) : 40;
  filas.forEach(f => {
    const zona = svg('rect', { x: X(f[grafico.x]) - paso / 2, y: m.arr, width: paso, height: alto - m.arr - m.aba, fill: 'transparent' });
    zona.addEventListener('mousemove', e => ayuda.mostrar(e, [`${tituloEje(grafico.x)} ${textoX(f[grafico.x])}`,
      ...series.map(c => `${tituloEje(c)}: ${numero(f[c])}`)]));
    zona.addEventListener('mouseleave', () => ayuda.ocultar());
    s.append(zona);
  });
  s.append(svg('line', { x1: m.izq, x2: m.izq, y1: m.arr, y2: alto - m.aba, stroke: '#999' }),
    svg('line', { x1: m.izq, x2: ancho - m.der, y1: alto - m.aba, y2: alto - m.aba, stroke: '#999' }),
    svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 8, 'text-anchor': 'middle', fill: TINTA_SUAVE }, tituloEje(grafico.x)));
  caja.append(s, el('div', { class: 'leyenda' },
    series.flatMap((c, k) => [el('span', { class: 'muestra linea', style: `background:${CATEGORICOS[k]}` }), tituloEje(c)]),
    referencia !== null ? [el('span', { class: 'muestra linea-punteada' }), t(`grafico.referencia.${grafico.id}`, { valor: numero(referencia, 0) })] : null));
  return caja;
}

// Matriz de cargas: una fila por variable y una columna por factor, azul
// positivo y rojo negativo; las cargas bajo el umbral quedan en gris claro.
function dibujarMatrizCargas(grafico, tabla) {
  const filas = filasComoObjetos(tabla);
  const columnas = grafico.x.filter(c => filas.length && c in filas[0]);
  if (!columnas.length) return null;
  const umbral = typeof grafico.umbral === 'number' ? grafico.umbral : 0;
  const celda = 54, alto_celda = 26, izq = 120, arriba = 26;
  const ancho = izq + columnas.length * celda + 10;
  const alto = arriba + filas.length * alto_celda + 10;
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  columnas.forEach((c, j) => s.append(svg('text', { x: izq + j * celda + celda / 2, y: arriba - 8, 'text-anchor': 'middle', fill: TINTA, 'font-weight': 600 }, c)));
  filas.forEach((f, i) => {
    const nombre = String(f[grafico.y]);
    s.append(svg('text', { x: izq - 8, y: arriba + i * alto_celda + alto_celda / 2 + 4, 'text-anchor': 'end', fill: TINTA }, nombre.length > 16 ? nombre.slice(0, 15) + '…' : nombre));
    columnas.forEach((c, j) => {
      const v = f[c];
      const fuerte = typeof v === 'number' && Math.abs(v) >= umbral;
      const color = typeof v !== 'number' ? '#fafafa' : mezclar('#efefef', v >= 0 ? '#257de0' : '#d64545', Math.min(1, Math.abs(v)));
      const x = izq + j * celda, y = arriba + i * alto_celda;
      const rect = svg('rect', { x: x + 1, y: y + 1, width: celda - 2, height: alto_celda - 2, rx: 3, fill: color });
      const texto = svg('text', { x: x + celda / 2, y: y + alto_celda / 2 + 4, 'text-anchor': 'middle', 'pointer-events': 'none',
        fill: Math.abs(v) > 0.55 ? '#fff' : (fuerte ? TINTA : '#9a9a9a'), 'font-weight': fuerte ? 600 : 400 },
        typeof v === 'number' ? numero(Math.abs(v) < 0.005 ? 0 : v, 2).replace(/^(−?)0\./, '$1.') : '');
      rect.addEventListener('mousemove', e => ayuda.mostrar(e, [`${nombre} · ${c}`, `${t('col.carga')}: ${numero(v)}`,
        f.comunalidad !== undefined ? `${t('col.comunalidad')}: ${numero(f.comunalidad)}` : '']));
      rect.addEventListener('mouseleave', () => ayuda.ocultar());
      s.append(rect, texto);
    });
  });
  caja.append(s, el('div', { class: 'leyenda' },
    el('span', { class: 'muestra', style: 'background:#d64545' }), '−1',
    el('span', { class: 'muestra', style: 'background:#efefef;border:1px solid #ddd' }), '0',
    el('span', { class: 'muestra', style: 'background:#257de0' }), '+1',
    umbral ? el('span', { style: 'margin-left:10px' }, t('grafico.cargas_umbral', { umbral: numero(umbral, 2) })) : null));
  return caja;
}

// Una serie sobre un eje x de números (codo, silueta, alturas de las
// uniones), con el valor sugerido marcado.
export function dibujarLinea(grafico, tabla) {
  const filas = filasComoObjetos(tabla).filter(f => typeof f[grafico.x] === 'number' && typeof f[grafico.y] === 'number')
    .sort((a, b) => a[grafico.x] - b[grafico.x]);
  if (filas.length < 2) return null;
  const marcar = typeof grafico.marcar === 'number' ? grafico.marcar : null;
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const ancho = Math.max(360, Math.min(560, 120 + filas.length * 40)), alto = 280;
  const m = { izq: 60, der: 18, arr: 14, aba: 46 };
  const ys = filas.map(f => f[grafico.y]);
  const ey = marcas(Math.min(...ys), Math.max(...ys), 5);
  const y0 = ey.lista[0], y1 = ey.lista[ey.lista.length - 1];
  const xs = filas.map(f => f[grafico.x]);
  const X = v => m.izq + 14 + (ancho - m.izq - m.der - 28) * (v - xs[0]) / (xs[xs.length - 1] - xs[0]);
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - (v - y0) / (y1 - y0));
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of ey.lista) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, decimalesDe(ey.paso))));
  }
  const textoX = v => (grafico.x_porcentaje ? porcentaje(v, 0) : String(v));
  filas.forEach(f => s.append(svg('text', { x: X(f[grafico.x]), y: alto - m.aba + 16, 'text-anchor': 'middle', fill: TINTA_SUAVE }, textoX(f[grafico.x]))));
  s.append(svg('path', { d: 'M' + filas.map(f => `${X(f[grafico.x])},${Y(f[grafico.y])}`).join(' L'), fill: 'none', stroke: SERIE, 'stroke-width': 2, 'stroke-linejoin': 'round' }));
  const paso = X(xs[1]) - X(xs[0]);
  filas.forEach(f => {
    const elegido = marcar !== null && f[grafico.x] === marcar;
    const g = svg('g', {},
      svg('circle', { cx: X(f[grafico.x]), cy: Y(f[grafico.y]), r: elegido ? 6.5 : 4, fill: elegido ? CATEGORICOS[1] : SERIE, stroke: '#fff', 'stroke-width': 2 }),
      svg('rect', { x: X(f[grafico.x]) - paso / 2, y: m.arr, width: paso, height: alto - m.arr - m.aba, fill: 'transparent' }));
    g.addEventListener('mousemove', e => ayuda.mostrar(e, [`${tituloEje(grafico.x)}: ${f[grafico.x]}`, `${tituloEje(grafico.y)}: ${numero(f[grafico.y])}`,
      elegido ? t('grafico.sugerido') : '']));
    g.addEventListener('mouseleave', () => ayuda.ocultar());
    s.append(g);
  });
  s.append(svg('line', { x1: m.izq, x2: m.izq, y1: m.arr, y2: alto - m.aba, stroke: '#999' }),
    svg('line', { x1: m.izq, x2: ancho - m.der, y1: alto - m.aba, y2: alto - m.aba, stroke: '#999' }),
    svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 8, 'text-anchor': 'middle', fill: TINTA_SUAVE }, tituloEje(grafico.x)));
  const yc = m.arr + (alto - m.arr - m.aba) / 2;
  s.append(svg('text', { x: 14, y: yc, 'text-anchor': 'middle', fill: TINTA_SUAVE, transform: `rotate(-90 14 ${yc})` }, tituloEje(grafico.y)));
  caja.append(s);
  if (marcar !== null) {
    caja.append(el('div', { class: 'leyenda' }, el('span', { class: 'muestra redonda', style: `background:${CATEGORICOS[1]}` }),
      t('grafico.sugerido_con', { valor: marcar })));
  }
  return caja;
}

// Perfil de los grupos: una línea por grupo a lo largo de las variables
// (centros estandarizados), con el promedio general en cero.
export function dibujarPerfil(grafico, tabla) {
  const filas = filasComoObjetos(tabla);
  const variables = [].concat(grafico.y).filter(v => filas.length && v in filas[0]);
  if (!variables.length) return null;
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const ancho = Math.max(380, Math.min(820, 110 + variables.length * 90)), alto = 300;
  const m = { izq: 52, der: 24, arr: 14, aba: 58 };
  const valores = filas.flatMap(f => variables.map(v => f[v]));
  const ey = marcas(Math.min(...valores, 0), Math.max(...valores, 0), 6);
  const y0 = ey.lista[0], y1 = ey.lista[ey.lista.length - 1];
  const banda = (ancho - m.izq - m.der) / variables.length;
  const X = j => m.izq + banda * (j + 0.5);
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - (v - y0) / (y1 - y0));
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of ey.lista) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: v === 0 ? '#999' : GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, decimalesDe(ey.paso))));
  }
  const girar = hayQueGirar(variables.map(v => v.slice(0, 16)), banda);
  variables.forEach((v, j) => {
    const corto = v.length > 16 ? v.slice(0, 15) + '…' : v;
    s.append(svg('text', { x: X(j), y: alto - m.aba + 16, 'text-anchor': girar ? 'end' : 'middle', fill: TINTA,
      transform: girar ? `rotate(-30 ${X(j)} ${alto - m.aba + 16})` : null }, corto));
  });
  const color = k => (k < CATEGORICOS.length ? CATEGORICOS[k] : '#999999');
  filas.forEach((f, k) => {
    s.append(svg('path', { d: 'M' + variables.map((v, j) => `${X(j)},${Y(f[v])}`).join(' L'), fill: 'none', stroke: color(k), 'stroke-width': 2, 'stroke-linejoin': 'round' }));
    variables.forEach((v, j) => {
      const punto = svg('circle', { cx: X(j), cy: Y(f[v]), r: 4.5, fill: color(k), stroke: '#fff', 'stroke-width': 2 });
      punto.addEventListener('mousemove', e => ayuda.mostrar(e, [`${t('col.grupo')} ${f[grafico.x]}`, `${v}: ${numero(f[v], 2)}`]));
      punto.addEventListener('mouseleave', () => ayuda.ocultar());
      s.append(punto);
    });
  });
  const yc = m.arr + (alto - m.arr - m.aba) / 2;
  s.append(svg('text', { x: 12, y: yc, 'text-anchor': 'middle', fill: TINTA_SUAVE, transform: `rotate(-90 12 ${yc})` }, t('grafico.eje.centro_estandarizado')));
  caja.append(s, el('div', { class: 'leyenda' }, filas.flatMap((f, k) => [el('span', { class: 'muestra linea', style: `background:${color(k)}` }), `${t('col.grupo')} ${f[grafico.x]}`])));
  return caja;
}

// Dendrograma de las últimas uniones (el motor lo trunca): hojas h1, h2...
// con su número de casos y uniones u1, u2... con su altura.
export function dibujarDendrograma(grafico, tabla, tablas, contexto) {
  const filas = filasComoObjetos(tabla);
  if (!filas.length) return null;
  const porId = new Map(filas.map(f => [f.union, f]));
  const raiz = filas[filas.length - 1].union;
  const tamanos = new Map();
  for (const f of filas) { tamanos.set(f.izquierda, f.tamano_izquierda); tamanos.set(f.derecha, f.tamano_derecha); }
  const hojas = [];
  const recorrer = id => { const f = porId.get(id); if (!f) { hojas.push(id); return; } recorrer(f.izquierda); recorrer(f.derecha); };
  recorrer(raiz);
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const ancho = Math.max(420, Math.min(900, 90 + hojas.length * 26)), alto = 340;
  const m = { izq: 56, der: 16, arr: 14, aba: 54 };
  const alturas = filas.map(f => f.altura);
  const ey = marcas(0, Math.max(...alturas), 5);
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - v / ey.lista[ey.lista.length - 1]);
  const banda = (ancho - m.izq - m.der) / hojas.length;
  const posicion = new Map(hojas.map((h, i) => [h, { x: m.izq + banda * (i + 0.5), y: Y(0) }]));
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of ey.lista) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, decimalesDe(ey.paso))));
  }
  for (const f of filas) {
    const a = posicion.get(f.izquierda), b = posicion.get(f.derecha);
    const y = Y(f.altura);
    posicion.set(f.union, { x: (a.x + b.x) / 2, y });
    const g = svg('g', {},
      svg('path', { d: `M${a.x},${a.y} V${y} H${b.x} V${b.y}`, fill: 'none', stroke: SERIE, 'stroke-width': 1.6 }),
      svg('rect', { x: Math.min(a.x, b.x), y: y - 5, width: Math.abs(b.x - a.x), height: 10, fill: 'transparent' }));
    g.addEventListener('mousemove', e => ayuda.mostrar(e, [t('grafico.union'), `${t('col.altura')}: ${numero(f.altura, 2)}`,
      `${t('col.casos')}: ${entero(f.tamano_izquierda + f.tamano_derecha)}`]));
    g.addEventListener('mouseleave', () => ayuda.ocultar());
    s.append(g);
  }
  hojas.forEach((h, i) => {
    const x = m.izq + banda * (i + 0.5);
    s.append(svg('text', { x, y: Y(0) + 14, 'text-anchor': 'end', fill: TINTA_SUAVE, 'font-size': 11, transform: `rotate(-60 ${x} ${Y(0) + 14})` }, `(${entero(tamanos.get(h) ?? 1)})`));
  });
  // Corte para el número de grupos elegido.
  const k = contexto?.peticion?.opciones?.grupos;
  const ordenadas = [...alturas].sort((a, b) => a - b);
  if (typeof k === 'number' && k >= 2 && k <= ordenadas.length) {
    const corte = (ordenadas[ordenadas.length - k] + ordenadas[ordenadas.length - k + 1]) / 2;
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(corte), y2: Y(corte), stroke: CATEGORICOS[1], 'stroke-width': 1.5, 'stroke-dasharray': '6 4' }));
  }
  const yc = m.arr + (alto - m.arr - m.aba) / 2;
  s.append(svg('text', { x: 12, y: yc, 'text-anchor': 'middle', fill: TINTA_SUAVE, transform: `rotate(-90 12 ${yc})` }, t('col.altura')));
  caja.append(s, el('div', { class: 'leyenda' }, t('grafico.dendrograma_nota', { hojas: hojas.length }),
    typeof k === 'number' ? [el('span', { class: 'muestra linea-punteada', style: `border-top-color:${CATEGORICOS[1]};margin-left:12px` }), t('grafico.corte', { grupos: k })] : null));
  return caja;
}

// Mapa perceptual: los dos ejes con la misma escala (las distancias se leen
// a simple vista), cada punto con su nombre y, si hay, los vectores de los
// atributos desde el origen. Un color por tipo de punto (filas y columnas de
// las correspondencias).
export function dibujarMapaPerceptual(grafico, tabla, tablas, contexto) {
  const filas = filasComoObjetos(tabla).filter(f => typeof f[grafico.x] === 'number');
  if (!filas.length) return null;
  const unEje = !grafico.y;
  const vy = f => (unEje ? 0 : f[grafico.y]);
  const vectores = grafico.vectores && tablas?.get(grafico.vectores) ? filasComoObjetos(tablas.get(grafico.vectores)) : [];
  const tipos = grafico.color ? [...new Set(filas.map(f => f[grafico.color]))] : [];
  const nombreTipo = v => {
    const i = ['fila', 'columna'].indexOf(v);
    return i >= 0 && contexto?.peticion?.variables?.[i] ? contexto.peticion.variables[i] : String(v);
  };
  const color = f => (grafico.color ? CATEGORICOS[tipos.indexOf(f[grafico.color])] : SERIE);
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const lado = 460, m = { izq: 52, der: 20, arr: 16, aba: 44 };
  const ancho = lado + m.izq + m.der, alto = unEje ? 150 : lado + m.arr + m.aba;
  // Misma escala en los dos ejes, con lugar para los nombres.
  const xs = filas.map(f => f[grafico.x]), ys = filas.map(vy);
  const extremo = Math.max(...xs.map(Math.abs), ...ys.map(Math.abs), 1e-9) * 1.15;
  const ex = marcas(-extremo, extremo, 6);
  const lim = Math.max(Math.abs(ex.lista[0]), Math.abs(ex.lista[ex.lista.length - 1]));
  const X = v => m.izq + lado * (v + lim) / (2 * lim);
  const Y = v => (unEje ? m.arr + 50 : m.arr + lado * (1 - (v + lim) / (2 * lim)));
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of ex.lista) {
    if (Math.abs(v) > lim + 1e-9) continue;
    s.append(svg('text', { x: X(v), y: alto - m.aba + 16, 'text-anchor': 'middle', fill: TINTA_SUAVE }, numero(v, decimalesDe(ex.paso))));
    if (!unEje) {
      s.append(svg('line', { x1: X(v), x2: X(v), y1: m.arr, y2: m.arr + lado, stroke: GUIA }),
        svg('line', { x1: m.izq, x2: m.izq + lado, y1: Y(v), y2: Y(v), stroke: GUIA }),
        svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, decimalesDe(ex.paso))));
    }
  }
  s.append(svg('line', { x1: X(0), x2: X(0), y1: unEje ? Y(0) - 30 : m.arr, y2: unEje ? Y(0) + 30 : m.arr + lado, stroke: '#999' }),
    svg('line', { x1: m.izq, x2: m.izq + lado, y1: Y(0), y2: Y(0), stroke: '#999' }));
  // Vectores de atributos: su dirección es la correlación con las
  // dimensiones; se alargan al tamaño del mapa.
  const fijos = [], lineas = [];
  const cruza = (lista, c) => lista.some(o => c.x1 < o.x2 && c.x2 > o.x1 && c.y1 < o.y2 && c.y2 > o.y1);
  const marcasPuntos = filas.map(f => ({ x1: X(f[grafico.x]) - 6, x2: X(f[grafico.x]) + 6, y1: Y(vy(f)) - 6, y2: Y(vy(f)) + 6 }));
  if (vectores.length && !unEje) {
    const largo = lim * 0.85;
    s.append(svg('defs', {}, svg('marker', { id: 'flecha-mapa', viewBox: '0 0 10 10', refX: 9, refY: 5, markerWidth: 7, markerHeight: 7, orient: 'auto-start-reverse' },
      svg('path', { d: 'M0,0 L10,5 L0,10 z', fill: TINTA_SUAVE }))));
    for (const v of vectores) {
      const vx = v[grafico.x] * largo, vyv = v[grafico.y] * largo;
      const nombreV = String(v.atributo ?? ''), w = nombreV.length * 6.6, ancla = vx >= 0 ? 'start' : 'end';
      // El nombre del atributo va junto a la punta, del lado que no tape un punto.
      const opciones = [vyv >= 0 ? -6 : 14, vyv >= 0 ? 14 : -6, -16, 24].map(dy => {
        const tx = X(vx) + (vx >= 0 ? 6 : -6), ty = Y(vyv) + dy, x1 = vx >= 0 ? tx : tx - w;
        return { tx, ty, c: { x1, x2: x1 + w, y1: ty - 10, y2: ty + 2 } };
      });
      const { tx, ty, c } = opciones.find(o => !cruza(marcasPuntos, o.c)) ?? opciones[0];
      s.append(svg('line', { x1: X(0), y1: Y(0), x2: X(vx), y2: Y(vyv), stroke: TINTA_SUAVE, 'stroke-width': 1.5, 'marker-end': 'url(#flecha-mapa)' }),
        svg('text', { x: tx, y: ty, 'text-anchor': ancla, fill: TINTA_SUAVE, 'font-style': 'italic' }, nombreV));
      fijos.push(c);
      // La flecha, como una hilera de cajitas: los nombres la evitan si pueden.
      for (let k = 1; k <= 12; k++) {
        const px = X(vx * k / 12), py = Y(vyv * k / 12);
        lineas.push({ x1: px - 2, x2: px + 2, y1: py - 2, y2: py + 2 });
      }
    }
  }
  // Nombres: cada uno prueba cuatro lugares junto a su punto (derecha
  // arriba, derecha abajo, izquierda arriba, izquierda abajo) y toma el
  // primero que no tapa otro nombre ni otro punto. Si ninguno cabe, el
  // nombre se ve al pasar el ratón.
  const puntos = filas.map(f => ({ f, x: X(f[grafico.x]), y: Y(vy(f)) }));
  const ocupado = [...puntos.map(p => ({ x1: p.x - 5, x2: p.x + 5, y1: p.y - 5, y2: p.y + 5 })), ...fijos];
  let sinNombre = 0;
  const lugares = puntos.map(p => {
    const nombre = String(p.f[grafico.etiqueta] ?? '');
    const corto = nombre.length > 18 ? nombre.slice(0, 17) + '…' : nombre;
    const w = corto.length * 6.6, h = 12;
    // Primero se buscan lugares que tampoco crucen una flecha; si no hay,
    // basta con no tapar puntos ni nombres.
    for (const evitaFlechas of [true, false]) {
      for (const [dx, dy, ancla] of [[7, -7, 'start'], [7, 15, 'start'], [-7, -7, 'end'], [-7, 15, 'end']]) {
        const x1 = ancla === 'start' ? p.x + dx : p.x + dx - w;
        const c = { x1, x2: x1 + w, y1: p.y + dy - h + 2, y2: p.y + dy + 2 };
        if (c.x1 < m.izq - 40 || c.x2 > ancho - 2 || cruza(ocupado, c) || (evitaFlechas && cruza(lineas, c))) continue;
        ocupado.push(c);
        return { ...p, nombre, corto, tx: p.x + dx, ty: p.y + dy, ancla };
      }
    }
    sinNombre++;
    return { ...p, nombre, corto, tx: null };
  });
  for (const { f, x, y, nombre, corto, tx, ty, ancla } of lugares) {
    const g = svg('g', {},
      svg('circle', { cx: x, cy: y, r: 5, fill: color(f), stroke: '#fff', 'stroke-width': 2 }),
      tx === null ? null : svg('text', { x: tx, y: ty, 'text-anchor': ancla, fill: TINTA, stroke: '#fff', 'stroke-width': 3, 'paint-order': 'stroke' }, corto),
      svg('circle', { cx: x, cy: y, r: 10, fill: 'transparent' }));
    g.addEventListener('mousemove', e => ayuda.mostrar(e, [nombre, grafico.color ? nombreTipo(f[grafico.color]) : '',
      `${tituloEje(grafico.x)}: ${numero(f[grafico.x])}`, unEje ? '' : `${tituloEje(grafico.y)}: ${numero(f[grafico.y])}`,
      f.masa !== undefined ? `${t('col.masa')}: ${numero(f.masa)}` : '']));
    g.addEventListener('mouseleave', () => ayuda.ocultar());
    s.append(g);
  }
  s.append(svg('text', { x: m.izq + lado / 2, y: alto - 8, 'text-anchor': 'middle', fill: TINTA_SUAVE }, tituloEje(grafico.x)));
  if (!unEje) {
    const yc = m.arr + lado / 2;
    s.append(svg('text', { x: 14, y: yc, 'text-anchor': 'middle', fill: TINTA_SUAVE, transform: `rotate(-90 14 ${yc})` }, tituloEje(grafico.y)));
  }
  caja.append(s);
  if (tipos.length > 1 || vectores.length || sinNombre) {
    caja.append(el('div', { class: 'leyenda' },
      sinNombre ? el('span', { style: 'margin-right:10px' }, t('grafico.nombres_ocultos', { n: sinNombre })) : null,
      tipos.length > 1 ? tipos.flatMap((v, k) => [el('span', { class: 'muestra redonda', style: `background:${CATEGORICOS[k]}` }), nombreTipo(v)]) : null,
      vectores.length ? [el('span', { class: 'muestra linea', style: `background:${TINTA_SUAVE}` }), t('grafico.vectores_atributos')] : null));
  }
  return caja;
}

// Diagrama del modelo de ecuaciones estructurales con sus cifras, en el
// mismo lugar en que el usuario lo dibujó: coeficiente en cada flecha, R² en
// cada constructo endógeno y carga en cada indicador. Una flecha punteada no
// es significativa (su intervalo incluye el cero, o p ≥ alfa).
export function dibujarDiagramaTrayectorias(grafico, tabla, tablas, contexto) {
  const opciones = contexto?.peticion?.opciones || {};
  const indicadores = opciones.constructos || {};
  const nombres = Object.keys(indicadores);
  if (!nombres.length) return null;
  const filas = filasComoObjetos(tabla);
  const tr = filas.map(f => [f[grafico.x], f[grafico.y]]);
  const geo = geometriaModelo({ nombres, indicadores, trayectorias: tr, posiciones: contexto?.modelo?.posiciones });
  const pos = geo.posiciones;
  const r2 = Object.fromEntries((tablas.get('r2') ? filasComoObjetos(tablas.get('r2')) : []).map(f => [f.constructo, f.r2]));
  const tablaCargas = tablas.get('cargas') ? filasComoObjetos(tablas.get('cargas')) : [];
  const columnaCarga = tablas.get('cargas')?.columnas.includes('estandarizada') ? 'estandarizada' : 'carga';
  const carga = Object.fromEntries(tablaCargas.map(f => [`${f.constructo}\u0001${f.indicador}`, f[columnaCarga]]));
  const alfa = opciones.alfa ?? 0.05;
  const significativa = f => {
    if (typeof f.ic_inferior === 'number' && typeof f.ic_superior === 'number' && grafico.valor === 'original') return f.ic_inferior > 0 || f.ic_superior < 0;
    if (typeof f.p === 'number') return f.p < alfa;
    return null;
  };
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const marco = cajaDelDibujo(geo);
  const margen = 18;
  const vb = [marco.x - margen, marco.y - margen, marco.ancho + 2 * margen, marco.alto + 2 * margen];
  const ancho = Math.min(760, vb[2]);
  const s = svg('svg', { viewBox: vb.join(' '), width: ancho, height: ancho * vb[3] / vb[2], role: 'img', 'aria-label': titulo });
  s.append(svg('defs', {}, svg('marker', { id: 'punta-modelo', viewBox: '0 0 10 10', refX: 9, refY: 5, markerWidth: 7, markerHeight: 7, orient: 'auto-start-reverse' },
    svg('path', { d: 'M0,0 L10,5 L0,10 z', fill: TINTA_SUAVE }))));
  const halo = { stroke: '#fff', 'stroke-width': 4, 'paint-order': 'stroke' };
  // Indicadores con su carga.
  for (const i of geo.indicadores) {
    const v = carga[`${i.constructo}\u0001${i.nombre}`];
    const corto = i.nombre.length > 8 ? i.nombre.slice(0, 7) + '…' : i.nombre;
    const g = svg('g', {},
      svg('line', { x1: i.bx, y1: i.by, x2: i.ax, y2: i.ay, stroke: '#9aa3b2', 'stroke-width': 1, 'marker-end': 'url(#punta-modelo)' }),
      svg('rect', { x: i.x, y: i.y, width: i.w, height: i.h, rx: 2, fill: '#f3f5f8', stroke: '#b9c0cc' }),
      svg('text', { x: i.x + i.w / 2, y: i.y + i.h / 2 + 4, 'text-anchor': 'middle', 'font-size': 11, fill: TINTA }, corto),
      typeof v === 'number' ? svg('text', { x: (i.bx + i.ax) / 2, y: (i.by + i.ay) / 2 - 3, 'text-anchor': 'middle', 'font-size': 10, fill: TINTA_SUAVE, ...halo }, numero(v, 2)) : null);
    g.addEventListener('mousemove', e => ayuda.mostrar(e, [i.nombre, i.constructo, typeof v === 'number' ? `${t('col.carga')}: ${numero(v)}` : '']));
    g.addEventListener('mouseleave', () => ayuda.ocultar());
    s.append(g);
  }
  // Flechas entre constructos.
  for (const f of filas) {
    const a = f[grafico.x], b = f[grafico.y];
    if (!pos[a] || !pos[b]) continue;
    const [x1, y1] = bordeElipse(pos[a][0], pos[a][1], pos[b][0], pos[b][1]);
    const [x2, y2] = bordeElipse(pos[b][0], pos[b][1], pos[a][0], pos[a][1]);
    const sig = significativa(f);
    const v = f[grafico.valor];
    const texto = typeof v === 'number' ? numero(v, 3) + (sig ? '*' : '') : '';
    const g = svg('g', {},
      svg('line', { x1, y1, x2, y2, stroke: 'transparent', 'stroke-width': 12 }),
      svg('line', { x1, y1, x2, y2, stroke: sig === false ? '#9aa3b2' : TINTA_SUAVE, 'stroke-width': 1.8,
        'stroke-dasharray': sig === false ? '6 4' : null, 'marker-end': 'url(#punta-modelo)' }),
      svg('text', { x: (x1 + x2) / 2, y: (y1 + y2) / 2 - 5, 'text-anchor': 'middle', 'font-size': 12, 'font-weight': 600, fill: TINTA, ...halo }, texto));
    const ic = typeof f.ic_inferior === 'number' ? `${t('col.ic')}: [${numero(f.ic_inferior)}, ${numero(f.ic_superior)}]` : '';
    g.addEventListener('mousemove', e => ayuda.mostrar(e, [`${a} → ${b}`, typeof v === 'number' ? `${t('grafico.coeficiente')}: ${numero(v)}` : '', ic,
      typeof f.p === 'number' ? `p ${valorP(f.p).startsWith('<') ? '' : '= '}${valorP(f.p)}` : '']));
    g.addEventListener('mouseleave', () => ayuda.ocultar());
    s.append(g);
  }
  // Constructos, con R² si son endógenos.
  for (const c of geo.constructos) {
    const tieneR2 = typeof r2[c.nombre] === 'number';
    const g = svg('g', {},
      svg('ellipse', { cx: c.x, cy: c.y, rx: ELIPSE.rx, ry: ELIPSE.ry, fill: '#eaf2fc', stroke: SERIE, 'stroke-width': 1.6 }),
      svg('text', { x: c.x, y: c.y + (tieneR2 ? -1 : 4), 'text-anchor': 'middle', 'font-size': 13, 'font-weight': 600, fill: TINTA }, c.nombre),
      tieneR2 ? svg('text', { x: c.x, y: c.y + 13, 'text-anchor': 'middle', 'font-size': 11, fill: TINTA_SUAVE }, `R² = ${numero(r2[c.nombre], 3).replace(/^0\./, '.')}`) : null);
    g.addEventListener('mousemove', e => ayuda.mostrar(e, [c.nombre, tieneR2 ? `R²: ${numero(r2[c.nombre])}` : '',
      `${t('grafico.indicadores')}: ${(indicadores[c.nombre] || []).join(', ')}`]));
    g.addEventListener('mouseleave', () => ayuda.ocultar());
    s.append(g);
  }
  caja.append(s);
  const hayIc = filas.some(f => typeof f.ic_inferior === 'number') && grafico.valor === 'original';
  const nota = hayIc ? t('grafico.modelo_nota_ic', { nivel: Math.round((opciones.confianza ?? 0.95) * 100) })
    : filas.some(f => typeof f.p === 'number') ? t('grafico.modelo_nota_p', { alfa: String(alfa).replace(/^0\./, '.') }) : t('grafico.modelo_sin_pruebas');
  caja.append(el('div', { class: 'leyenda' }, el('span', {}, nota)));
  return caja;
}

// Serie de tiempo: lo observado, el ajuste del método y los pronósticos
// hacia adelante (punteados), con una guía vertical al pasar el ratón.
function dibujarSerieTiempo(grafico, tabla, tablas) {
  const filas = filasComoObjetos(tabla).filter(f => typeof f[grafico.x] === 'number');
  if (!filas.length) return null;
  const futuro = tablas?.get(grafico.futuro) ? filasComoObjetos(tablas.get(grafico.futuro)) : [];
  const [cObs, cAju] = grafico.y;
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const ancho = 640, alto = 300;
  const m = { izq: 60, der: 18, arr: 14, aba: 46 };
  const todos = [...filas, ...futuro];
  const valores = [...filas.flatMap(f => [f[cObs], f[cAju]]), ...futuro.flatMap(f => [f.pronostico, f.pronostico_ajustado, f.ip_inferior, f.ip_superior])].filter(v => typeof v === 'number');
  const ey = marcas(Math.min(...valores), Math.max(...valores), 5);
  const y0 = ey.lista[0], y1 = ey.lista[ey.lista.length - 1];
  const xMin = Math.min(...todos.map(f => f[grafico.x])), xMax = Math.max(...todos.map(f => f[grafico.x]));
  const X = v => m.izq + 8 + (ancho - m.izq - m.der - 16) * (xMax === xMin ? 0.5 : (v - xMin) / (xMax - xMin));
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - (v - y0) / (y1 - y0));
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of ey.lista) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, decimalesDe(ey.paso))));
  }
  const ex = marcas(xMin, xMax, 8);
  for (const v of ex.lista) {
    if (v < xMin || v > xMax) continue;
    s.append(svg('text', { x: X(v), y: alto - m.aba + 16, 'text-anchor': 'middle', fill: TINTA_SUAVE }, String(v)));
  }
  const camino = puntos => 'M' + puntos.map(p => p.join(',')).join(' L');
  const conPuntos = todos.length <= 60;
  const linea = (lista, color, punteada) => {
    const puntos = lista.filter(([, v]) => typeof v === 'number').map(([x, v]) => [X(x), Y(v)]);
    if (!puntos.length) return;
    s.append(svg('path', { d: camino(puntos), fill: 'none', stroke: color, 'stroke-width': 2, 'stroke-linejoin': 'round', 'stroke-dasharray': punteada ? '6 4' : null }));
    if (conPuntos) puntos.forEach(([px, py]) => s.append(svg('circle', { cx: px, cy: py, r: 3.5, fill: color, stroke: '#fff', 'stroke-width': 1.5, 'pointer-events': 'none' })));
  };
  // Banda del intervalo de predicción, debajo de las líneas.
  const conBanda = futuro.filter(f => typeof f.ip_inferior === 'number');
  if (conBanda.length) {
    const borde = [...conBanda.map(f => [X(f[grafico.x]), Y(f.ip_superior)]), ...[...conBanda].reverse().map(f => [X(f[grafico.x]), Y(f.ip_inferior)])];
    s.append(svg('path', { d: camino(borde) + ' Z', fill: CATEGORICOS[2], 'fill-opacity': 0.16, stroke: 'none', class: 'banda-prediccion' }));
  }
  const ajustado = futuro.some(f => typeof f.pronostico_ajustado === 'number');
  linea(filas.map(f => [f[grafico.x], f[cObs]]), SERIE);
  linea(filas.map(f => [f[grafico.x], f[cAju]]), CATEGORICOS[1]);
  // El pronóstico sale del último ajuste para que la línea no quede suelta.
  const ultimo = filas[filas.length - 1];
  if (futuro.length) linea([[ultimo[grafico.x], ultimo[cAju] ?? ultimo[cObs]], ...futuro.map(f => [f[grafico.x], f.pronostico])], CATEGORICOS[2], true);
  if (ajustado) linea(futuro.map(f => [f[grafico.x], f.pronostico_ajustado]), CATEGORICOS[3]);
  if (futuro.length) s.append(svg('line', { x1: X(ultimo[grafico.x]), x2: X(ultimo[grafico.x]), y1: m.arr, y2: alto - m.aba, stroke: '#bbb', 'stroke-dasharray': '2 3' }));
  const guia = svg('line', { y1: m.arr, y2: alto - m.aba, stroke: '#999', visibility: 'hidden', 'pointer-events': 'none' });
  s.append(guia);
  const zona = svg('rect', { x: m.izq, y: m.arr, width: ancho - m.izq - m.der, height: alto - m.arr - m.aba, fill: 'transparent' });
  zona.addEventListener('mousemove', e => {
    const caja2 = s.getBoundingClientRect();
    const xv = xMin + (((e.clientX - caja2.left) * ancho / caja2.width) - m.izq - 8) / (ancho - m.izq - m.der - 16) * (xMax - xMin);
    const f = todos.reduce((a, b) => (Math.abs(b[grafico.x] - xv) < Math.abs(a[grafico.x] - xv) ? b : a));
    guia.setAttribute('x1', X(f[grafico.x])); guia.setAttribute('x2', X(f[grafico.x])); guia.setAttribute('visibility', 'visible');
    ayuda.mostrar(e, [`${tituloEje(grafico.x)} ${f[grafico.x]}`,
      typeof f[cObs] === 'number' ? `${tituloEje(cObs)}: ${numero(f[cObs])}` : '',
      typeof f[cAju] === 'number' ? `${tituloEje(cAju)}: ${numero(f[cAju])}` : '',
      typeof f.pronostico === 'number' ? `${tituloEje('pronostico')}: ${numero(f.pronostico)}` : '',
      typeof f.ip_inferior === 'number' ? `${t('grafico.intervalo_prediccion')}: [${numero(f.ip_inferior)}, ${numero(f.ip_superior)}]` : '',
      typeof f.pronostico_ajustado === 'number' ? `${tituloEje('pronostico_ajustado')}: ${numero(f.pronostico_ajustado)}` : '']);
  });
  zona.addEventListener('mouseleave', () => { guia.setAttribute('visibility', 'hidden'); ayuda.ocultar(); });
  s.append(zona);
  s.append(svg('line', { x1: m.izq, x2: m.izq, y1: m.arr, y2: alto - m.aba, stroke: '#999' }),
    svg('line', { x1: m.izq, x2: ancho - m.der, y1: alto - m.aba, y2: alto - m.aba, stroke: '#999' }),
    svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 8, 'text-anchor': 'middle', fill: TINTA_SUAVE }, tituloEje(grafico.x)));
  caja.append(s, el('div', { class: 'leyenda' },
    el('span', { class: 'muestra linea', style: `background:${SERIE}` }), tituloEje(cObs),
    el('span', { class: 'muestra linea', style: `background:${CATEGORICOS[1]}` }), tituloEje(cAju),
    futuro.length ? [el('span', { class: 'muestra linea-punteada', style: `border-color:${CATEGORICOS[2]}` }), tituloEje('pronostico')] : null,
    conBanda.length ? [el('span', { class: 'muestra', style: `background:${CATEGORICOS[2]};opacity:.3` }), t('grafico.intervalo_prediccion')] : null,
    ajustado ? [el('span', { class: 'muestra linea', style: `background:${CATEGORICOS[3]}` }), tituloEje('pronostico_ajustado')] : null));
  return caja;
}

// Gráfico de interacción del ANOVA de dos factores: un factor en el eje x y
// una línea de medias por categoría del otro, con su intervalo de confianza.
// Líneas paralelas: sin interacción.
export function dibujarInteraccion(grafico, tabla) {
  const filas = filasComoObjetos(tabla).filter(f => typeof f[grafico.y] === 'number');
  if (!filas.length) return null;
  const xs = [...new Set(filas.map(f => f[grafico.x]))], grupos = [...new Set(filas.map(f => f[grafico.color]))];
  const titulo = t(`grafico.${grafico.id}`, { variable: rotulo(grafico.variable) });
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const ancho = Math.max(380, Math.min(820, 110 + xs.length * 110));
  const m = { izq: 60, der: 18, arr: 14, aba: 56 };
  const banda = (ancho - m.izq - m.der) / xs.length;
  const eje = ejeCategorias(xs, banda);
  m.aba += eje.extra;
  const alto = 310 + eje.extra;
  const ey = marcas(Math.min(...filas.map(f => f[grafico.inferior])), Math.max(...filas.map(f => f[grafico.superior])), 5);
  const y0 = ey.lista[0], y1 = ey.lista[ey.lista.length - 1];
  const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - (v - y0) / (y1 - y0));
  // Cada línea se corre un poco para que los intervalos no se encimen.
  const corre = Math.min(12, banda * 0.5 / grupos.length);
  const X = (i, k) => m.izq + banda * (i + 0.5) + (k - (grupos.length - 1) / 2) * corre;
  const color = k => (k < CATEGORICOS.length ? CATEGORICOS[k] : '#999999');
  const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': titulo });
  for (const v of ey.lista) {
    s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: GUIA }),
      svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, decimalesDe(ey.paso))));
  }
  xs.forEach((x, i) => s.append(rotuloEje(eje.lineas[i], m.izq + banda * (i + 0.5), alto - m.aba + 16, eje.girar)));
  grupos.forEach((g, k) => {
    const puntos = xs.map((x, i) => [i, filas.find(f => f[grafico.x] === x && f[grafico.color] === g)]).filter(([, f]) => f);
    s.append(svg('path', { d: 'M' + puntos.map(([i, f]) => `${X(i, k)},${Y(f[grafico.y])}`).join(' L'), fill: 'none', stroke: color(k), 'stroke-width': 2, 'stroke-linejoin': 'round' }));
    for (const [i, f] of puntos) {
      const nodo = svg('g', {}, svg('line', { x1: X(i, k), x2: X(i, k), y1: Y(f[grafico.inferior]), y2: Y(f[grafico.superior]), stroke: color(k), 'stroke-width': 1.5 }),
        svg('circle', { cx: X(i, k), cy: Y(f[grafico.y]), r: 5, fill: color(k), stroke: '#fff', 'stroke-width': 2 }));
      nodo.addEventListener('mousemove', e => ayuda.mostrar(e, [`${g} · ${f[grafico.x]}`, `${t('col.media')}: ${numero(f[grafico.y])}`,
        `${t('grafico.intervalo')}: [${numero(f[grafico.inferior])}, ${numero(f[grafico.superior])}]`, `${t('col.casos')}: ${entero(f.casos)}`]));
      nodo.addEventListener('mouseleave', () => ayuda.ocultar());
      s.append(nodo);
    }
  });
  s.append(svg('line', { x1: m.izq, x2: m.izq, y1: m.arr, y2: alto - m.aba, stroke: '#999' }),
    svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 8, 'text-anchor': 'middle', fill: TINTA_SUAVE }, rotulo(grafico.eje_x)));
  caja.append(s, el('div', { class: 'leyenda' }, el('span', { style: 'color:#666;margin-right:4px' }, `${rotulo(grafico.nombre_color)}:`),
    grupos.map((g, k) => [el('span', { class: 'muestra linea', style: `background:${color(k)}` }), String(g)])));
  return caja;
}

// Correlograma: una barra por rezago y los límites de ±1.96 errores
// estándar de Bartlett, uno por serie (original y primera diferencia), como
// la función de autocorrelación de Minitab.
export function dibujarCorrelograma(grafico, tabla, tablas, contexto) {
  const filas = filasComoObjetos(tabla).filter(f => typeof f[grafico.y] === 'number');
  if (!filas.length) return null;
  const titulo = t(`grafico.${grafico.id}`);
  const caja = el('div', { class: 'grafico' }, el('h3', {}, titulo));
  const ayuda = globo(caja);
  const paneles = grafico.panel ? [...new Set(filas.map(f => f[grafico.panel]))] : [null];
  const z = 1.959964;
  for (const panel of paneles) {
    const datos = filas.filter(f => panel === null || f[grafico.panel] === panel);
    const ancho = Math.max(360, Math.min(640, 110 + datos.length * 22)), alto = 220;
    const m = { izq: 52, der: 18, arr: 24, aba: 40 };
    const k = datos.length;
    const X = r => m.izq + (ancho - m.izq - m.der) * (r - 0.5) / k;
    const Y = v => m.arr + (alto - m.arr - m.aba) * (1 - (v + 1) / 2);
    const s = svg('svg', { viewBox: `0 0 ${ancho} ${alto}`, width: ancho, height: alto, role: 'img', 'aria-label': `${titulo}: ${panel ?? ''}` });
    // El panel lleva el nombre de la variable: "ventas_residuo: serie original".
    const variable = rotulo(contexto?.peticion?.variables?.[0]);
    const nombrePanel = panel === null ? null : variable ? `${variable}: ${traducirCodigo(panel).toLocaleLowerCase()}` : traducirCodigo(panel);
    if (panel !== null) s.append(svg('text', { x: m.izq, y: 14, fill: TINTA, 'font-weight': 600 }, nombrePanel));
    for (const v of [-1, -0.5, 0, 0.5, 1]) {
      s.append(svg('line', { x1: m.izq, x2: ancho - m.der, y1: Y(v), y2: Y(v), stroke: v === 0 ? '#999' : GUIA }),
        svg('text', { x: m.izq - 8, y: Y(v) + 4, 'text-anchor': 'end', fill: TINTA_SUAVE }, numero(v, 1)));
    }
    const paso = (ancho - m.izq - m.der) / k;
    const sube = datos.map(f => [X(f[grafico.x]), Y(z * f.error_estandar)]);
    const baja = datos.map(f => [X(f[grafico.x]), Y(-z * f.error_estandar)]);
    for (const lista of [sube, baja]) {
      s.append(svg('path', { d: 'M' + lista.map(([x, y]) => `${x - paso / 2},${y} L${x + paso / 2},${y}`).join(' L'), fill: 'none', stroke: '#ec4647', 'stroke-width': 1.3, 'stroke-dasharray': '4 3' }));
    }
    const grueso = Math.max(3, Math.min(12, paso * 0.45));
    datos.forEach(f => {
      const r = f[grafico.y];
      const fuera = Math.abs(r) > z * f.error_estandar;
      const g = svg('g', {},
        svg('rect', { x: X(f[grafico.x]) - grueso / 2, y: Math.min(Y(r), Y(0)), width: grueso, height: Math.abs(Y(r) - Y(0)), rx: 2, fill: fuera ? SERIE : '#9cc3f0' }),
        svg('rect', { x: X(f[grafico.x]) - paso / 2, y: m.arr, width: paso, height: alto - m.arr - m.aba, fill: 'transparent' }));
      g.addEventListener('mousemove', e => ayuda.mostrar(e, [`${tituloEje(grafico.x)} ${f[grafico.x]}`, `${tituloEje(grafico.y)}: ${numero(r)}`,
        `${t('col.error_estandar_bartlett')}: ${numero(f.error_estandar)}`, typeof f.ljung_box === 'number' ? `${t('col.ljung_box')}: ${numero(f.ljung_box, 2)}` : '',
        typeof f.p === 'number' ? `p ${valorP(f.p).startsWith('<') ? '' : '= '}${valorP(f.p)}` : '']));
      g.addEventListener('mouseleave', () => ayuda.ocultar());
      s.append(g);
    });
    const cada = Math.ceil(k / 12);
    datos.forEach((f, i) => { if (i % cada === 0 || i === k - 1) s.append(svg('text', { x: X(f[grafico.x]), y: alto - m.aba + 16, 'text-anchor': 'middle', fill: TINTA_SUAVE }, String(f[grafico.x]))); });
    s.append(svg('text', { x: m.izq + (ancho - m.izq - m.der) / 2, y: alto - 6, 'text-anchor': 'middle', fill: TINTA_SUAVE }, tituloEje(grafico.x)));
    caja.append(s);
  }
  caja.append(el('div', { class: 'leyenda' }, el('span', { class: 'muestra linea-punteada', style: 'border-color:#ec4647' }), t('grafico.limites_bartlett')));
  return caja;
}

function traducirCodigo(v) {
  const propio = t(`grafico.panel.${v}`);
  if (propio !== `grafico.panel.${v}`) return propio;
  const texto = t(`valor.${v}`);
  return texto === `valor.${v}` ? String(v) : texto;
}

export const DIBUJOS = {
  cajas: dibujarCajas, barras: dibujarBarras, mapa_patrones: dibujarPatrones,
  rango: dibujarRango, histograma: dibujarHistograma, medias_con_intervalo: dibujarMedias,
  barras_agrupadas: dibujarBarrasAgrupadas, mapa_calor: dibujarMapaCalor,
  dispersion: dibujarDispersion, lineas: dibujarLineas, linea: dibujarLinea, perfil: dibujarPerfil, interaccion: dibujarInteraccion,
  dendrograma: dibujarDendrograma, mapa_perceptual: dibujarMapaPerceptual,
  diagrama_trayectorias: dibujarDiagramaTrayectorias, barras_con_limites: dibujarCorrelograma
};
