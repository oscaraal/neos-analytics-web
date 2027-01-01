// Llevar resultados fuera de NEOS: tablas a Word o Excel (copiar y pegar),
// gráficos como imagen (PNG o SVG), todos los resultados en un .docx y la
// base con su bitácora de pasos y su libro de códigos (CSV o Excel).
// Todo se arma en la computadora, sin bibliotecas de fuera.
import { el, avisoFlotante } from './util.js';
import { t, entero, mensaje } from './i18n.js';
import { armarZip } from './zip.js';
import { describirPaso, resumenPaso } from './pasos.js';

export function descargar(blob, nombre) {
  const enlace = el('a', { href: URL.createObjectURL(blob), download: nombre });
  document.body.append(enlace);
  enlace.click();
  setTimeout(() => { URL.revokeObjectURL(enlace.href); enlace.remove(); }, 1500);
}

export function nombreArchivo(texto) {
  return String(texto).normalize('NFD').replace(/[\u0300-\u036f]/g, '').replace(/[^A-Za-z0-9._-]+/g, '_').replace(/^_+|_+$/g, '').slice(0, 80) || 'NEOS';
}

const escaparXml = s => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;')
  // Caracteres de control que XML no admite.
  .replace(/[\u0000-\u0008\u000B\u000C\u000E-\u001F]/g, '');
const escaparHtml = escaparXml;
const FUENTE = 'Times New Roman';
// El renglón resaltado en pantalla (el método de menor MAPE) sale igual fuera:
// en negritas, con el mismo fondo.
const FONDO_DESTACADO = 'F3F7FE';

// ---------- Leer lo que está en pantalla ----------
// Se exporta lo que el usuario ve: las mismas cifras con el mismo formato.

// Trozos de texto de un nodo, con cursiva donde la tiene (p, F, t, gl...).
function trozos(nodo, cursiva = false) {
  const lista = [];
  for (const h of nodo.childNodes) {
    if (h.nodeType === Node.TEXT_NODE) { if (h.textContent) lista.push({ texto: h.textContent, cursiva }); }
    else if (h.nodeType === Node.ELEMENT_NODE) lista.push(...trozos(h, cursiva || ['I', 'EM'].includes(h.tagName)));
  }
  return lista;
}

function leerTabla(nodo) {
  const tabla = nodo.querySelector('table');
  const leerFila = (tr, encabezado) => [...tr.children].map(c => ({
    trozos: trozos(c), texto: c.textContent, abarca: Number(c.getAttribute('colspan') || 1),
    derecha: !encabezado && !c.classList.contains('texto'), centrado: c.classList.contains('centrado')
  }));
  return {
    titulo: nodo.querySelector('.tabla-titulo')?.textContent || '',
    encabezados: tabla ? [...tabla.querySelectorAll('thead tr')].map(tr => leerFila(tr, true)) : [],
    filas: tabla ? [...tabla.querySelectorAll('tbody tr')].map(tr => ({ celdas: leerFila(tr, false), total: tr.classList.contains('total'), destacada: tr.classList.contains('destacada') })) : [],
    vacia: nodo.querySelector('.tabla-vacia')?.textContent || null,
    nota: nodo.querySelector('.nota')?.textContent || null
  };
}

// Los bloques de un análisis, en orden: tablas, gráficos y listas de avisos.
function leerAnalisis(articulo) {
  const bloques = [];
  const cuerpo = articulo.querySelector('.analisis-cuerpo');
  if (!cuerpo) return bloques;
  const recorrer = nodo => {
    for (const h of nodo.children) {
      if (h.classList.contains('tabla-apa')) bloques.push({ tipo: 'tabla', nodo: h, ...leerTabla(h) });
      else if (h.classList.contains('grafico')) {
        const svgs = svgsDe(h);
        if (svgs.length) bloques.push({ tipo: 'grafico', nodo: h, svgs, titulo: h.querySelector('h3')?.textContent || '' });
      } else if (h.classList.contains('avisos') || h.classList.contains('interpretacion')) {
        bloques.push({ tipo: 'lista', titulo: h.querySelector('h3')?.textContent || '', elementos: [...h.querySelectorAll('li')].map(li => li.textContent) });
      } else if (h.classList.contains('pendiente')) bloques.push({ tipo: 'parrafo', texto: h.textContent });
      else if (h.children.length && !h.classList.contains('exportar-acciones') && !h.classList.contains('calculando')) recorrer(h);
    }
  };
  recorrer(cuerpo);
  return bloques;
}

// ---------- Copiar una tabla (Word, Excel, Google Docs) ----------

// Cada párrafo lleva su formato completo (sangría 0, interlineado sencillo,
// sin espacio antes ni después): si no, Word le pone el estilo Normal del
// documento, que en una plantilla APA tiene doble espacio y sangría, y las
// columnas se angostan hasta partir las palabras.
// Con unidades y el interlineado "exacto": Word toma un 0 o un "normal" sin
// unidad como "lo del estilo" y deja el doble espacio y la sangría.
const PARRAFO_FIJO = 'margin:0cm;margin-bottom:.0001pt;mso-para-margin:0cm;text-indent:0cm;mso-char-indent-count:0;mso-line-height-rule:exactly;line-height:14.0pt;mso-pagination:none';
// Word (sobre todo en Mac) aplica el estilo Normal del documento a los
// párrafos de clase MsoNormal aunque traigan su formato. Por eso los párrafos
// llevan un estilo propio, "NEOS tabla", que no hereda de Normal.
const ESTILO_TABLA = `<style>p.NeosTabla, li.NeosTabla, div.NeosTabla {mso-style-name:"NEOS tabla"; mso-style-unhide:no; mso-style-qformat:yes; mso-style-parent:""; ${PARRAFO_FIJO}; font-family:"${FUENTE}"; mso-fareast-font-family:"${FUENTE}"; font-size:11.0pt;}</style>`;

function tablaHtml(tb, numero = null) {
  anchosColumnas(tb);
  const tamPt = tb.tam / 2;
  const borde = '1px solid #000';
  const celda = (c, k, ultimaFila, encabezado, primeraFila, destacada = false) => {
    const estilos = [`font-family:'${FUENTE}'`, `font-size:${tamPt}pt`, 'padding:2pt 6pt', 'vertical-align:top',
      `width:${(c.ancho / 20).toFixed(1)}pt`, 'white-space:nowrap',
      `text-align:${c.centrado ? 'center' : c.derecha ? 'right' : 'left'}`];
    if (encabezado && primeraFila) estilos.push(`border-top:${borde}`);
    if (encabezado && ultimaFila) estilos.push(`border-bottom:${borde}`);
    if (!encabezado && ultimaFila) estilos.push(`border-bottom:${borde}`);
    const contenido = c.trozos.map(x => x.cursiva ? `<i>${escaparHtml(x.texto)}</i>` : escaparHtml(x.texto)).join('');
    const etiqueta = encabezado ? 'th' : 'td';
    if (destacada) estilos.push(`background:#${FONDO_DESTACADO}`);
    const alinear = `text-align:${c.centrado ? 'center' : c.derecha ? 'right' : 'left'}`;
    return `<${etiqueta}${c.abarca > 1 ? ` colspan="${c.abarca}"` : ''} width="${Math.round(c.ancho / 15)}" style="${estilos.join(';')};font-weight:normal"><p class="NeosTabla" style="${PARRAFO_FIJO};${alinear};font-family:'${FUENTE}';font-size:${tamPt}pt">${destacada ? `<b>${contenido}</b>` : contenido}</p></${etiqueta}>`;
  };
  const cab = tb.encabezados.map((f, i) => `<tr>${f.map((c, k) => celda(c, k, i === tb.encabezados.length - 1, true, i === 0)).join('')}</tr>`).join('');
  const cuerpo = tb.filas.map((f, i) => `<tr>${f.celdas.map((c, k) => celda(c, k, i === tb.filas.length - 1, false, false, f.destacada)).join('')}</tr>`).join('');
  const p = (texto, extra = '') => `<p class="NeosTabla" style="${PARRAFO_FIJO};font-family:'${FUENTE}';font-size:12pt;margin:0 0 4pt;${extra}">${texto}</p>`;
  return [
    numero ? p(`<b>${escaparHtml(t('exportar.tabla_n', { n: numero }))}</b>`, 'margin-bottom:0') : '',
    tb.titulo ? p(`<i>${escaparHtml(tb.titulo)}</i>`) : '',
    `<table class="MsoNormalTable" border="0" cellspacing="0" cellpadding="0" style="border-collapse:collapse;border:none;mso-table-layout-alt:fixed">${cab}${cuerpo}</table>`,
    tb.nota ? p(notaHtml(tb.nota), 'margin-top:4pt;font-size:11pt') : ''
  ].join('');
}

// "Nota." en cursiva, como pide APA.
function notaHtml(nota) {
  const m = /^(Nota\.|Note\.)\s*/.exec(nota);
  return m ? `<i>${m[1]}</i> ${escaparHtml(nota.slice(m[0].length))}` : escaparHtml(nota);
}

function tablaTexto(tb) {
  const lineas = [];
  if (tb.numero) lineas.push(t('exportar.tabla_n', { n: tb.numero }));
  if (tb.titulo) lineas.push(tb.titulo);
  for (const f of tb.encabezados) lineas.push(f.flatMap(c => [c.texto, ...Array(c.abarca - 1).fill('')]).join('\t'));
  for (const f of tb.filas) lineas.push(f.celdas.flatMap(c => [c.texto, ...Array(c.abarca - 1).fill('')]).join('\t'));
  if (tb.nota) lineas.push(tb.nota);
  return lineas.join('\n');
}

// Número de la tabla dentro de su análisis (Tabla 1, Tabla 2...), el mismo que
// lleva en el Word del análisis.
function numeroTabla(nodo) {
  const analisis = nodo.closest('.analisis') || document;
  return [...analisis.querySelectorAll('.tabla-apa')].filter(x => x.querySelector('table')).indexOf(nodo) + 1 || null;
}

export async function copiarTabla(nodo) {
  const tb = leerTabla(nodo);
  tb.numero = numeroTabla(nodo);
  const html = `<html xmlns:o="urn:schemas-microsoft-com:office:office" xmlns:w="urn:schemas-microsoft-com:office:word"><head><meta charset="utf-8">${ESTILO_TABLA}</head><body>${tablaHtml(tb, tb.numero)}</body></html>`;
  try {
    if (window.ClipboardItem && navigator.clipboard?.write) {
      await navigator.clipboard.write([new ClipboardItem({
        'text/html': new Blob([html], { type: 'text/html' }), 'text/plain': new Blob([tablaTexto(tb)], { type: 'text/plain' })
      })]);
    } else {
      // Sin ClipboardItem: copiar la selección de una tabla armada fuera de la vista.
      const marco = el('div', { style: 'position:fixed;left:-10000px;top:0' });
      marco.innerHTML = tablaHtml(tb, tb.numero); // texto ya escapado arriba
      document.body.append(marco);
      const rango = document.createRange(); rango.selectNodeContents(marco);
      const sel = getSelection(); sel.removeAllRanges(); sel.addRange(rango);
      const ok = document.execCommand('copy');
      sel.removeAllRanges(); marco.remove();
      if (!ok) throw new Error();
    }
    avisoFlotante(t('exportar.tabla_copiada'), 7000);
  } catch {
    avisoFlotante(t('exportar.sin_portapapeles_tabla'), 5000);
  }
}

// ---------- Gráficos como imagen ----------

const PROPIEDADES = ['fill', 'fill-opacity', 'stroke', 'stroke-width', 'stroke-dasharray', 'stroke-opacity', 'opacity',
  'font-family', 'font-size', 'font-weight', 'font-style', 'text-anchor', 'dominant-baseline'];

// Copia de un SVG con los estilos de la hoja escritos en cada elemento.
function svgConEstilos(svgVivo) {
  const copia = svgVivo.cloneNode(true);
  const vivos = [svgVivo, ...svgVivo.querySelectorAll('*')];
  const copias = [copia, ...copia.querySelectorAll('*')];
  vivos.forEach((v, i) => {
    const cs = getComputedStyle(v);
    const estilos = PROPIEDADES.map(p => [p, cs.getPropertyValue(p)]).filter(([, x]) => x && x !== 'normal' && x !== 'auto');
    copias[i].setAttribute('style', estilos.map(([p, x]) => `${p}:${x}`).join(';'));
  });
  const caja0 = svgVivo.viewBox?.baseVal;
  const ancho = caja0?.width || svgVivo.clientWidth || 600;
  const alto = caja0?.height || svgVivo.clientHeight || 300;
  copia.setAttribute('viewBox', `${caja0?.x || 0} ${caja0?.y || 0} ${ancho} ${alto}`);
  copia.removeAttribute('class');
  return { copia, ancho, alto };
}

// Los SVG de un gráfico (uno, o uno por panel, como el correlograma de la serie
// original y de su primera diferencia).
export function svgsDe(caja) {
  return [...caja.querySelectorAll('svg')].filter(x => x.closest('.grafico') === caja && !x.closest('button') && !x.closest('.exportar-acciones'));
}

// La figura completa en un solo SVG: el título arriba (salvo en Word, donde va
// como pie de la figura), todos los paneles uno debajo de otro y la leyenda
// (que en pantalla es HTML) dibujada debajo.
function svgCompleto(svgs, caja, { conTitulo = true } = {}) {
  const NS = 'http://www.w3.org/2000/svg';
  const lista = [].concat(svgs).map(svgConEstilos);
  const ancho = Math.max(...lista.map(x => x.ancho));
  const raiz = document.createElementNS(NS, 'svg');
  let y = 0;
  const titulo = conTitulo ? caja?.querySelector(':scope > h3')?.textContent?.trim() : '';
  const texto = (contenido, x, yy, estilo) => {
    const tx = document.createElementNS(NS, 'text');
    Object.entries({ x, y: yy, style: estilo }).forEach(([k, v]) => tx.setAttribute(k, v));
    tx.textContent = contenido;
    return tx;
  };
  const grupoTitulo = document.createElementNS(NS, 'g');
  if (titulo) {
    // Partir el título en renglones que quepan.
    const porRenglon = Math.max(20, Math.floor((ancho - 16) / 7.4));
    const palabras = titulo.split(/\s+/);
    const renglones = [];
    let actual = '';
    for (const w of palabras) {
      if ((actual + ' ' + w).trim().length > porRenglon && actual) { renglones.push(actual); actual = w; } else actual = (actual + ' ' + w).trim();
    }
    if (actual) renglones.push(actual);
    y = 6;
    for (const r of renglones) { y += 17; grupoTitulo.append(texto(r, 8, y, 'font-family:Arial, Helvetica, sans-serif;font-size:13px;font-weight:600;fill:#1b2230')); }
    y += 8;
  }
  const cuerpo = document.createElementNS(NS, 'g');
  for (const { copia, ancho: a, alto: h } of lista) {
    copia.setAttribute('x', Math.round((ancho - a) / 2)); copia.setAttribute('y', y);
    copia.setAttribute('width', a); copia.setAttribute('height', h);
    cuerpo.append(copia);
    y += h + 4;
  }
  // Leyenda: muestras de color y textos en filas.
  // Un panel de un gráfico de varios paneles (histogramas por variable) lleva
  // también la leyenda común, que está en el gráfico que lo contiene.
  const padre = caja?.parentElement?.closest('.grafico');
  const leyendas = caja ? [...caja.querySelectorAll('.leyenda')].filter(l => l.closest('.grafico') === caja)
    .concat(padre ? [...padre.querySelectorAll(':scope > .leyenda')] : []) : [];
  y += 2;
  for (const l of leyendas) {
    let x = 8;
    const g = document.createElementNS(NS, 'g');
    for (const nodo of l.childNodes) {
      if (nodo.nodeType === Node.ELEMENT_NODE && nodo.classList.contains('muestra')) {
        const r = document.createElementNS(NS, 'rect');
        const cs = getComputedStyle(nodo);
        const color = cs.backgroundColor !== 'rgba(0, 0, 0, 0)' ? cs.backgroundColor : cs.borderTopColor;
        Object.entries({ x, y: y + 2, width: 10, height: 10, rx: 2, fill: color }).forEach(([k, v]) => r.setAttribute(k, v));
        g.append(r); x += 14;
      } else {
        const contenido = nodo.textContent.trim();
        if (!contenido) continue;
        g.append(texto(contenido, x, y + 11, 'font-family:Arial, Helvetica, sans-serif;font-size:11px;fill:#333'));
        x += contenido.length * 6.2 + 12;
        if (x > ancho - 60) { x = 8; y += 16; }
      }
    }
    cuerpo.append(g);
    y += 18;
  }
  const alto = Math.ceil(y + 4);
  raiz.setAttribute('xmlns', NS);
  raiz.setAttribute('viewBox', `0 0 ${ancho} ${alto}`);
  raiz.setAttribute('width', ancho); raiz.setAttribute('height', alto);
  const fondo = document.createElementNS(NS, 'rect');
  Object.entries({ x: 0, y: 0, width: ancho, height: alto, fill: '#ffffff' }).forEach(([k, v]) => fondo.setAttribute(k, v));
  raiz.append(fondo, grupoTitulo, cuerpo);
  return { texto: new XMLSerializer().serializeToString(raiz), ancho, alto };
}

// Marca la resolución del PNG (fragmento pHYs) para que Word lo inserte al
// tamaño de la pantalla y no tres veces más grande.
const TABLA_CRC = Array.from({ length: 256 }, (_, n) => { let c = n; for (let k = 0; k < 8; k++) c = c & 1 ? 0xedb88320 ^ (c >>> 1) : c >>> 1; return c >>> 0; });
function crc32(bytes) { let c = 0xffffffff; for (const b of bytes) c = TABLA_CRC[(c ^ b) & 0xff] ^ (c >>> 8); return (c ^ 0xffffffff) >>> 0; }
async function conResolucion(blobPromesa, ppp) {
  const blob = await blobPromesa;
  const png = new Uint8Array(await blob.arrayBuffer());
  const ppm = Math.round(ppp / 0.0254);
  const trozo = new Uint8Array(21);
  const v = new DataView(trozo.buffer);
  v.setUint32(0, 9); trozo.set([0x70, 0x48, 0x59, 0x73], 4); v.setUint32(8, ppm); v.setUint32(12, ppm); trozo[16] = 1;
  v.setUint32(17, crc32(trozo.subarray(4, 17)));
  const fin = 33; // firma (8) + IHDR (25)
  return new Blob([png.subarray(0, fin), trozo, png.subarray(fin)], { type: 'image/png' });
}

// PNG a 3 veces el tamaño en pantalla (cerca de 300 ppp a su tamaño en Word).
async function svgAPng(svgs, caja, escala = 3, opciones = {}) {
  const dibujo = svgCompleto(svgs, caja, opciones);
  return { blob: await textoSvgAPng(dibujo, escala), ancho: dibujo.ancho, alto: dibujo.alto };
}

// ---------- Tablas como imagen ----------

// La tabla APA dibujada en SVG: número, título en cursiva, líneas arriba, bajo
// el encabezado y abajo, y la nota. Para presentaciones; Copiar tabla sigue
// dando la tabla editable para Word.
function tablaSvg(tb) {
  const NS = 'http://www.w3.org/2000/svg';
  const fuente = 'Arial, Helvetica, sans-serif';
  const lienzo = document.createElement('canvas').getContext('2d');
  const medir = (texto, cursiva = false, negrita = false) => {
    lienzo.font = `${cursiva ? 'italic ' : ''}${negrita ? 'bold ' : ''}13px ${fuente}`;
    return lienzo.measureText(texto).width;
  };
  const medirTrozos = (c, negrita = false) => c.trozos.reduce((a, x) => a + medir(x.texto, x.cursiva, negrita), 0);
  const filas = [...tb.encabezados.map(f => ({ celdas: f, encabezado: true })), ...tb.filas.map(f => ({ celdas: f.celdas, encabezado: false, total: f.total, destacada: f.destacada }))];
  const columnas = Math.max(...filas.map(f => f.celdas.reduce((a, c) => a + c.abarca, 0)));
  const relleno = 10;
  const anchos = Array(columnas).fill(0);
  const derecha = Array(columnas).fill(false);
  for (const f of filas) {
    let k = 0;
    for (const c of f.celdas) {
      if (c.abarca === 1) {
        anchos[k] = Math.max(anchos[k], medirTrozos(c, f.destacada) + 2 * relleno);
        if (!f.encabezado && c.derecha) derecha[k] = true;
      }
      k += c.abarca;
    }
  }
  // Una celda que abarca varias columnas reparte lo que le falte.
  for (const f of filas) {
    let k = 0;
    for (const c of f.celdas) {
      if (c.abarca > 1) {
        const tiene = anchos.slice(k, k + c.abarca).reduce((a, b) => a + b, 0);
        const falta = medirTrozos(c) + 2 * relleno - tiene;
        if (falta > 0) for (let j = k; j < k + c.abarca; j++) anchos[j] += falta / c.abarca;
      }
      k += c.abarca;
    }
  }
  const anchoTabla = Math.ceil(anchos.reduce((a, b) => a + b, 0));
  const margen = 12;
  const ancho = Math.max(anchoTabla, 260) + 2 * margen;
  const raiz = document.createElementNS(NS, 'svg');
  const texto = (trozosTexto, x, y, alinear, extra = '') => {
    const tx = document.createElementNS(NS, 'text');
    tx.setAttribute('x', x); tx.setAttribute('y', y);
    tx.setAttribute('text-anchor', alinear === 'right' ? 'end' : alinear === 'center' ? 'middle' : 'start');
    tx.setAttribute('style', `font-family:${fuente};font-size:13px;fill:#000;${extra}`);
    for (const z of trozosTexto) {
      const ts = document.createElementNS(NS, 'tspan');
      if (z.cursiva) ts.setAttribute('font-style', 'italic');
      ts.textContent = z.texto;
      tx.append(ts);
    }
    return tx;
  };
  const linea = (y, grosor = 1) => {
    const l = document.createElementNS(NS, 'line');
    Object.entries({ x1: margen, x2: margen + anchoTabla, y1: y, y2: y, stroke: '#000', 'stroke-width': grosor }).forEach(([k, v]) => l.setAttribute(k, v));
    return l;
  };
  // Texto largo (título, nota) en renglones que quepan en el ancho.
  const renglones = (contenido, cursiva) => {
    const salida = []; let actual = '';
    for (const w of contenido.split(/\s+/)) {
      const prueba = actual ? `${actual} ${w}` : w;
      if (medir(prueba, cursiva) > ancho - 2 * margen && actual) { salida.push(actual); actual = w; } else actual = prueba;
    }
    if (actual) salida.push(actual);
    return salida;
  };
  const cuerpo = [];
  let y = 8;
  if (tb.numero) { y += 16; cuerpo.push(texto([{ texto: t('exportar.tabla_n', { n: tb.numero }) }], margen, y, 'left', 'font-weight:bold')); y += 4; }
  if (tb.titulo) for (const r of renglones(tb.titulo, true)) { y += 17; cuerpo.push(texto([{ texto: r, cursiva: true }], margen, y, 'left')); }
  y += 10;
  cuerpo.push(linea(y));
  const alto = 22;
  filas.forEach((f, i) => {
    let k = 0, x = margen;
    if (f.destacada) {
      const fondo = document.createElementNS(NS, 'rect');
      Object.entries({ x: margen, y, width: anchoTabla, height: alto, fill: `#${FONDO_DESTACADO}` }).forEach(([a, v]) => fondo.setAttribute(a, v));
      cuerpo.push(fondo);
    }
    for (const c of f.celdas) {
      const w = anchos.slice(k, k + c.abarca).reduce((a, b) => a + b, 0);
      const alinear = c.abarca > 1 || c.centrado ? 'center' : (derecha[k] ? 'right' : 'left');
      const tx = alinear === 'right' ? x + w - relleno : alinear === 'center' ? x + w / 2 : x + relleno;
      cuerpo.push(texto(c.trozos, tx, y + 15, alinear, f.total || f.destacada ? 'font-weight:bold' : ''));
      x += w; k += c.abarca;
    }
    y += alto;
    const ultimoEncabezado = f.encabezado && !(filas[i + 1]?.encabezado);
    if (ultimoEncabezado) cuerpo.push(linea(y));
  });
  cuerpo.push(linea(y));
  if (tb.nota) {
    y += 4;
    const m = /^(Nota\.|Note\.)\s*/.exec(tb.nota);
    renglones(tb.nota, false).forEach((r, j) => {
      y += 16;
      const z = j === 0 && m ? [{ texto: m[1], cursiva: true }, { texto: '\u00a0' + r.slice(m[0].length) }] : [{ texto: r }];
      cuerpo.push(texto(z, margen, y, 'left', 'font-size:12px'));
    });
  }
  const altoTotal = Math.ceil(y + 10);
  raiz.setAttribute('xmlns', NS);
  raiz.setAttribute('viewBox', `0 0 ${ancho} ${altoTotal}`);
  raiz.setAttribute('width', ancho); raiz.setAttribute('height', altoTotal);
  const fondo = document.createElementNS(NS, 'rect');
  Object.entries({ x: 0, y: 0, width: ancho, height: altoTotal, fill: '#ffffff' }).forEach(([k, v]) => fondo.setAttribute(k, v));
  raiz.append(fondo, ...cuerpo);
  return { texto: new XMLSerializer().serializeToString(raiz), ancho, alto: altoTotal };
}

async function textoSvgAPng({ texto, ancho, alto }, escala = 3) {
  const url = URL.createObjectURL(new Blob([texto], { type: 'image/svg+xml;charset=utf-8' }));
  try {
    const img = new Image();
    await new Promise((ok, mal) => { img.onload = ok; img.onerror = mal; img.src = url; });
    const lienzo = document.createElement('canvas');
    lienzo.width = Math.round(ancho * escala); lienzo.height = Math.round(alto * escala);
    const ctx = lienzo.getContext('2d');
    ctx.fillStyle = '#fff'; ctx.fillRect(0, 0, lienzo.width, lienzo.height);
    ctx.drawImage(img, 0, 0, lienzo.width, lienzo.height);
    return await conResolucion(await new Promise(ok => lienzo.toBlob(ok, 'image/png')), 96 * escala);
  } finally {
    URL.revokeObjectURL(url);
  }
}

function tablaParaImagen(nodo) {
  const tb = leerTabla(nodo);
  tb.numero = numeroTabla(nodo);
  return tb;
}

export async function guardarTablaImagen(nodo, formato) {
  const tb = tablaParaImagen(nodo);
  const nombre = nombreArchivo(tb.titulo || 'tabla');
  const dibujo = tablaSvg(tb);
  if (formato === 'svg') descargar(new Blob([dibujo.texto], { type: 'image/svg+xml' }), nombre + '.svg');
  else descargar(await textoSvgAPng(dibujo), nombre + '.png');
}

export async function copiarTablaImagen(nodo) {
  try {
    const blob = await textoSvgAPng(tablaSvg(tablaParaImagen(nodo)));
    await navigator.clipboard.write([new ClipboardItem({ 'image/png': blob })]);
    avisoFlotante(t('exportar.tabla_imagen_copiada'));
  } catch {
    avisoFlotante(t('exportar.sin_portapapeles_grafico'), 5000);
  }
}

export async function guardarGrafico(caja, formato) {
  const titulo = caja?.querySelector('h3')?.textContent || 'grafico';
  if (formato === 'svg') {
    descargar(new Blob([svgCompleto(svgsDe(caja), caja).texto], { type: 'image/svg+xml' }), nombreArchivo(titulo) + '.svg');
  } else {
    descargar((await svgAPng(svgsDe(caja), caja)).blob, nombreArchivo(titulo) + '.png');
  }
}

export async function copiarGrafico(caja) {
  try {
    const { blob } = await svgAPng(svgsDe(caja), caja);
    await navigator.clipboard.write([new ClipboardItem({ 'image/png': blob })]);
    avisoFlotante(t('exportar.grafico_copiado'));
  } catch {
    avisoFlotante(t('exportar.sin_portapapeles_grafico'), 5000);
  }
}

// Botones de exportar debajo de cada tabla y de cada gráfico de un análisis.
export function ponerAcciones(cuerpo) {
  for (const tb of cuerpo.querySelectorAll('.tabla-apa')) {
    if (!tb.querySelector('table') || tb.querySelector(':scope > .exportar-acciones')) continue;
    const copiar = el('button', { type: 'button', class: 'accion', 'data-exportar': 'copiar-tabla', title: t('exportar.copiar_tabla_ayuda') }, t('exportar.copiar_tabla'));
    copiar.addEventListener('click', () => copiarTabla(tb));
    const boton = (clave, accion, fn, ayuda = null) => { const b = el('button', { type: 'button', class: 'accion', 'data-exportar': accion, title: ayuda }, t(clave)); b.addEventListener('click', fn); return b; };
    tb.append(el('div', { class: 'exportar-acciones' }, copiar,
      boton('exportar.copiar_imagen', 'copiar-tabla-imagen', () => copiarTablaImagen(tb), t('exportar.copiar_imagen_ayuda')),
      boton('exportar.png', 'tabla-png', () => guardarTablaImagen(tb, 'png')),
      boton('exportar.svg', 'tabla-svg', () => guardarTablaImagen(tb, 'svg'))));
  }
  for (const g of cuerpo.querySelectorAll('.grafico')) {
    if (!svgsDe(g).length || g.querySelector(':scope > .exportar-acciones')) continue;
    const boton = (clave, accion, fn) => { const b = el('button', { type: 'button', class: 'accion', 'data-exportar': accion }, t(clave)); b.addEventListener('click', fn); return b; };
    g.append(el('div', { class: 'exportar-acciones' },
      boton('exportar.copiar_grafico', 'copiar-grafico', () => copiarGrafico(g)),
      boton('exportar.png', 'png', () => guardarGrafico(g, 'png')),
      boton('exportar.svg', 'svg', () => guardarGrafico(g, 'svg'))));
  }
}

// ---------- Word (.docx) ----------

const EMU = 9525; // por píxel a 96 ppp

function runXml(texto, { cursiva = false, negrita = false, tam = null } = {}) {
  const props = [cursiva ? '<w:i/>' : '', negrita ? '<w:b/>' : '', tam ? `<w:sz w:val="${tam}"/><w:szCs w:val="${tam}"/>` : ''].join('');
  // Saltos de línea dentro del texto.
  const partes = String(texto).split('\n');
  return partes.map((p, i) => `<w:r>${props ? `<w:rPr>${props}</w:rPr>` : ''}${i ? '<w:br/>' : ''}<w:t xml:space="preserve">${escaparXml(p)}</w:t></w:r>`).join('');
}

function parrafoXml(contenido, { estilo = null, alinear = null, antes = null, despues = null, mantener = false } = {}) {
  const props = [estilo ? `<w:pStyle w:val="${estilo}"/>` : '', mantener ? '<w:keepNext/>' : '',
    antes !== null || despues !== null ? `<w:spacing${antes !== null ? ` w:before="${antes}"` : ''}${despues !== null ? ` w:after="${despues}"` : ''}/>` : '',
    alinear ? `<w:jc w:val="${alinear}"/>` : ''].join('');
  return `<w:p>${props ? `<w:pPr>${props}</w:pPr>` : ''}${contenido}</w:p>`;
}

// Ancho de cada columna (en veinteavos de punto) según su texto más largo, sin
// pasar del ancho de la página (16.5 cm). Los encabezados van alineados como
// su columna.
function anchosColumnas(tb) {
  const filas = tb.encabezados.concat(tb.filas.map(f => f.celdas));
  const n = Math.max(1, ...filas.map(f => f.reduce((s, c) => s + c.abarca, 0)));
  // Si a 11 puntos no cabe en la página, se prueba a 10 y a 9 antes de
  // angostar las columnas (que partiría las palabras).
  const medir = tam => {
    const anchos = Array(n).fill(500);
    for (const f of filas) {
      let k = 0;
      for (const c of f) {
        if (c.abarca === 1) anchos[k] = Math.max(anchos[k], Math.min(4200, 330 + Math.ceil(c.texto.length * 125 * tam / 22)));
        k += c.abarca;
      }
    }
    return anchos;
  };
  const maximo = 9360;
  let tam = 22, anchos = medir(tam);
  while (tam > 18 && anchos.reduce((a, b) => a + b, 0) > maximo) { tam -= 2; anchos = medir(tam); }
  tb.tam = tam;
  const suma = anchos.reduce((a, b) => a + b, 0);
  const ajustados = suma > maximo ? anchos.map(a => Math.floor(a * maximo / suma)) : anchos;
  for (const f of filas) {
    let k = 0;
    for (const c of f) { c.ancho = ajustados.slice(k, k + c.abarca).reduce((a, b) => a + b, 0); k += c.abarca; }
  }
  // Encabezado alineado como la columna que encabeza.
  const ultimo = tb.encabezados[tb.encabezados.length - 1];
  if (ultimo && tb.filas.length) {
    let k = 0;
    for (const c of ultimo) {
      if (c.abarca === 1) {
        const debajo = tb.filas.map(f => { let j = 0; for (const d of f.celdas) { if (j === k) return d; j += d.abarca; } return null; }).filter(Boolean);
        c.derecha = debajo.length > 0 && debajo.filter(d => d.texto).every(d => d.derecha);
      }
      k += c.abarca;
    }
  }
  return ajustados;
}

function tablaXml(tb) {
  const anchos = anchosColumnas(tb);
  const borde = (lado, si) => si ? `<w:${lado} w:val="single" w:sz="6" w:space="0" w:color="000000"/>` : `<w:${lado} w:val="nil"/>`;
  const filaXml = (celdas, { arriba = false, abajo = false, encabezado = false, destacada = false } = {}) => `<w:tr>${encabezado ? '<w:trPr><w:tblHeader/></w:trPr>' : ''}${celdas.map(c =>
    `<w:tc><w:tcPr>${c.ancho ? `<w:tcW w:w="${c.ancho}" w:type="dxa"/>` : ''}${c.abarca > 1 ? `<w:gridSpan w:val="${c.abarca}"/>` : ''}<w:tcBorders>${borde('top', arriba)}${borde('left', false)}${borde('bottom', abajo)}${borde('right', false)}</w:tcBorders>${destacada ? `<w:shd w:val="clear" w:color="auto" w:fill="${FONDO_DESTACADO}"/>` : ''}</w:tcPr>${
      parrafoXml(c.trozos.length ? c.trozos.map(x => runXml(x.texto, { cursiva: x.cursiva, negrita: destacada, tam: tb.tam })).join('') : runXml('', { tam: tb.tam }),
        { alinear: c.centrado ? 'center' : c.derecha ? 'right' : 'left', antes: 0, despues: 0 })}</w:tc>`).join('')}</w:tr>`;
  const filas = [
    ...tb.encabezados.map((f, i) => filaXml(f, { arriba: i === 0, abajo: i === tb.encabezados.length - 1, encabezado: true })),
    ...tb.filas.map((f, i) => filaXml(f.celdas, { abajo: i === tb.filas.length - 1, destacada: f.destacada }))
  ];
  const total = anchos.reduce((a, b) => a + b, 0);
  return `<w:tbl><w:tblPr><w:tblW w:w="${total}" w:type="dxa"/><w:tblLayout w:type="fixed"/><w:tblCellMar><w:left w:w="80" w:type="dxa"/><w:right w:w="80" w:type="dxa"/></w:tblCellMar></w:tblPr><w:tblGrid>${anchos.map(a => `<w:gridCol w:w="${a}"/>`).join('')}</w:tblGrid>${filas.join('')}</w:tbl>`;
}

function notaXml(nota) {
  const m = /^(Nota\.|Note\.)\s*/.exec(nota);
  const contenido = m ? runXml(m[1], { cursiva: true, tam: 22 }) + runXml(' ' + nota.slice(m[0].length), { tam: 22 }) : runXml(nota, { tam: 22 });
  return parrafoXml(contenido, { antes: 60, despues: 240 });
}

function imagenXml(id, rid, ancho, alto, nombre) {
  // Cabe en el ancho de la página (16 cm).
  const maximo = 16 * 360000;
  let cx = Math.round(ancho * EMU), cy = Math.round(alto * EMU);
  if (cx > maximo) { cy = Math.round(cy * maximo / cx); cx = maximo; }
  return `<w:r><w:drawing><wp:inline distT="0" distB="0" distL="0" distR="0"><wp:extent cx="${cx}" cy="${cy}"/><wp:docPr id="${id}" name="${escaparXml(nombre)}"/>` +
    `<a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture">` +
    `<pic:pic xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"><pic:nvPicPr><pic:cNvPr id="${id}" name="${escaparXml(nombre)}"/><pic:cNvPicPr/></pic:nvPicPr>` +
    `<pic:blipFill><a:blip r:embed="${rid}"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill>` +
    `<pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="${cx}" cy="${cy}"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r>`;
}

const ESTILOS_DOCX = `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="${FUENTE}" w:hAnsi="${FUENTE}" w:cs="${FUENTE}" w:eastAsia="${FUENTE}"/><w:sz w:val="24"/><w:szCs w:val="24"/><w:lang w:val="es-MX"/></w:rPr></w:rPrDefault><w:pPrDefault><w:pPr><w:spacing w:after="120" w:line="240" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults>
<w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/><w:qFormat/></w:style>
<w:style w:type="paragraph" w:styleId="Ttulo"><w:name w:val="Title"/><w:basedOn w:val="Normal"/><w:qFormat/><w:pPr><w:jc w:val="center"/><w:spacing w:after="240"/></w:pPr><w:rPr><w:b/><w:sz w:val="28"/></w:rPr></w:style>
<w:style w:type="paragraph" w:styleId="Ttulo1"><w:name w:val="heading 1"/><w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/><w:pPr><w:keepNext/><w:spacing w:before="360" w:after="120"/><w:outlineLvl w:val="0"/></w:pPr><w:rPr><w:b/><w:sz w:val="26"/></w:rPr></w:style>
<w:style w:type="paragraph" w:styleId="Ttulo2"><w:name w:val="heading 2"/><w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/><w:pPr><w:keepNext/><w:spacing w:before="200" w:after="80"/><w:outlineLvl w:val="1"/></w:pPr><w:rPr><w:b/><w:sz w:val="24"/></w:rPr></w:style>
<w:style w:type="table" w:default="1" w:styleId="TablaNormal"><w:name w:val="Normal Table"/><w:tblPr><w:tblInd w:w="0" w:type="dxa"/><w:tblCellMar><w:top w:w="0" w:type="dxa"/><w:left w:w="108" w:type="dxa"/><w:bottom w:w="0" w:type="dxa"/><w:right w:w="108" w:type="dxa"/></w:tblCellMar></w:tblPr></w:style>
</w:styles>`;

// Documento de Word con los bloques dados. secciones: [{ titulo, bloques }].
async function armarDocx({ titulo, subtitulo, secciones }) {
  const cuerpo = [];
  const imagenes = [];
  let nTabla = 0, nFigura = 0;
  cuerpo.push(parrafoXml(runXml(titulo), { estilo: 'Ttulo' }));
  if (subtitulo) cuerpo.push(parrafoXml(runXml(subtitulo), { alinear: 'center', despues: 360 }));
  for (const s of secciones) {
    cuerpo.push(parrafoXml(runXml(s.titulo), { estilo: 'Ttulo1' }));
    for (const b of s.bloques) {
      if (b.tipo === 'tabla') {
        nTabla++;
        cuerpo.push(parrafoXml(runXml(t('exportar.tabla_n', { n: nTabla }), { negrita: true }), { mantener: true, antes: 240, despues: 0 }));
        cuerpo.push(parrafoXml(runXml(b.titulo || '', { cursiva: true }), { mantener: true, despues: 120 }));
        if (b.vacia) cuerpo.push(parrafoXml(runXml(b.vacia)));
        else { cuerpo.push(tablaXml(b)); }
        if (b.nota) cuerpo.push(notaXml(b.nota)); else cuerpo.push(parrafoXml('', { despues: 120 }));
      } else if (b.tipo === 'grafico') {
        const png = await svgAPng(b.svgs, b.nodo, 3, { conTitulo: false }).catch(() => null);
        if (!png) continue;
        nFigura++;
        const rid = `rIdImg${nFigura}`;
        imagenes.push({ rid, nombre: `media/figura${nFigura}.png`, bytes: new Uint8Array(await png.blob.arrayBuffer()) });
        cuerpo.push(parrafoXml(runXml(t('exportar.figura_n', { n: nFigura }), { negrita: true }), { mantener: true, antes: 240, despues: 0 }));
        cuerpo.push(parrafoXml(runXml(b.titulo || '', { cursiva: true }), { mantener: true, despues: 120 }));
        cuerpo.push(parrafoXml(imagenXml(nFigura, rid, png.ancho, png.alto, `figura${nFigura}`), { despues: 240 }));
      } else if (b.tipo === 'lista') {
        cuerpo.push(parrafoXml(runXml(b.titulo), { estilo: 'Ttulo2' }));
        for (const e of b.elementos) cuerpo.push(parrafoXml(runXml('• ' + e), { despues: 60 }));
      } else if (b.tipo === 'parrafo') {
        cuerpo.push(parrafoXml(runXml(b.texto)));
      }
    }
  }
  const documento = `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"><w:body>${cuerpo.join('')}<w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440" w:header="708" w:footer="708" w:gutter="0"/></w:sectPr></w:body></w:document>`;
  const relaciones = `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rIdEstilos" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/><Relationship Id="rIdAjustes" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/settings" Target="settings.xml"/>${imagenes.map(i => `<Relationship Id="${i.rid}" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="${i.nombre}"/>`).join('')}</Relationships>`;
  return armarZip([
    { nombre: '[Content_Types].xml', contenido: `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Default Extension="png" ContentType="image/png"/><Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/><Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/><Override PartName="/word/settings.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml"/><Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/></Types>` },
    { nombre: '_rels/.rels', contenido: `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/><Relationship Id="rId2" Type="http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/></Relationships>` },
    { nombre: 'docProps/core.xml', contenido: `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties" xmlns:dc="http://purl.org/dc/elements/1.1/" xmlns:dcterms="http://purl.org/dc/terms/" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"><dc:title>${escaparXml(titulo)}</dc:title><dc:creator>NEOS Analytics</dc:creator><dcterms:created xsi:type="dcterms:W3CDTF">${new Date().toISOString().replace(/\.\d+Z$/, 'Z')}</dcterms:created></cp:coreProperties>` },
    { nombre: 'word/document.xml', contenido: documento },
    { nombre: 'word/styles.xml', contenido: ESTILOS_DOCX },
    // Modo de Word 2013 en adelante: sin "Modo de compatibilidad" al abrirlo.
    { nombre: 'word/settings.xml', contenido: `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:settings xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:defaultTabStop w:val="708"/><w:compat><w:compatSetting w:name="compatibilityMode" w:uri="http://schemas.microsoft.com/office/word" w:val="15"/></w:compat></w:settings>` },
    { nombre: 'word/_rels/document.xml.rels', contenido: relaciones },
    ...imagenes.map(i => ({ nombre: `word/${i.nombre}`, contenido: i.bytes }))
  ]);
}

function hoy() { return new Date().toISOString().slice(0, 10); }

// Bitácora de los pasos de datos, como tabla (para Word y Excel).
function bitacora(app) {
  const filas = app.pasos.map((p, i) => [String(i + 1), describirPaso(p), resumenPaso(p, app.estadosPasos?.[i])]);
  return { columnas: [t('exportar.col_paso'), t('exportar.col_que'), t('exportar.col_resultado')], filas };
}

function tablaSimple(titulo, columnas, filas, nota = null) {
  const celda = (texto, derecha = false) => ({ trozos: [{ texto: String(texto ?? ''), cursiva: false }], texto: String(texto ?? ''), abarca: 1, derecha, centrado: false });
  return { tipo: 'tabla', titulo, encabezados: [columnas.map(c => celda(c))], filas: filas.map(f => ({ celdas: f.map((x, k) => celda(x, k > 0 && typeof x === 'number')) })), nota };
}

export async function exportarResultadosWord(app, soloId = null) {
  const lista = app.analisis.filter(a => a.nodo && (soloId === null || a.id === soloId));
  if (!lista.length && soloId === null && !app.pasos.length) { avisoFlotante(t('exportar.sin_resultados')); return; }
  avisoFlotante(t('exportar.armando'), 2500);
  const secciones = lista.map(a => ({ titulo: t(`tecnica.${a.tecnica}`), bloques: leerAnalisis(a.nodo) }));
  if (soloId === null && app.pasos.length) {
    const b = bitacora(app);
    secciones.unshift({ titulo: t('exportar.datos_titulo'), bloques: [
      tablaSimple(t('exportar.bitacora_titulo'), b.columnas, b.filas,
        t('exportar.bitacora_nota', { incluidas: entero(app.base.incluidas), filas: entero(app.base.filas), archivo: app.archivo.nombre }))] });
  }
  const docx = await armarDocx({
    titulo: t('exportar.doc_titulo'),
    subtitulo: t('exportar.doc_subtitulo', { archivo: app.archivo?.nombre || '', fecha: hoy() }),
    secciones
  });
  const base = nombreArchivo((app.archivo?.nombre || 'NEOS').replace(/\.[^.]+$/, ''));
  descargar(new Blob([docx], { type: 'application/vnd.openxmlformats-officedocument.wordprocessingml.document' }),
    soloId === null ? `${base}_resultados.docx` : `${base}_${nombreArchivo(t(`tecnica.${lista[0].tecnica}`))}.docx`);
}

// ---------- La base: CSV y Excel ----------

async function pedirBase(app) {
  const r = await app.motor.sesion('exportar_base', { nombre: 'base' });
  if (r.estado !== 'ok') throw new Error(r.avisos.map(mensaje).join(' '));
  const v = r.valor;
  v.nombres = [].concat(v.nombres ?? []);
  v.tipos = [].concat(v.tipos ?? []);
  v.columnas = [].concat(v.columnas ?? []).map(c => [].concat(c ?? []));
  if (v.nombres.length === 1 && v.columnas.length !== 1) v.columnas = [v.columnas.flat()];
  v.libro = [].concat(v.libro ?? []);
  return v;
}

function csvDe(v) {
  const celda = x => {
    if (x === null || x === undefined) return '';
    const s = String(x);
    return /[",\n\r]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s;
  };
  const lineas = [v.nombres.map(celda).join(',')];
  for (let i = 0; i < v.filas; i++) lineas.push(v.columnas.map(c => celda(c[i])).join(','));
  return '\ufeff' + lineas.join('\r\n') + '\r\n';
}

function libroFilas(v) {
  return v.libro.map(l => [l.variable, t(`exportar.tipo_${l.tipo}`), l.validos, l.ausentes, l.distintos, l.minimo ?? '', l.maximo ?? '', l.categorias || '']);
}
const columnasLibro = () => [t('exportar.col_variable'), t('exportar.col_tipo'), t('exportar.col_validos'), t('exportar.col_faltantes'),
  t('exportar.col_distintos'), t('exportar.col_minimo'), t('exportar.col_maximo'), t('exportar.col_categorias')];

// Hoja de Excel con cadenas en línea (sin tabla de cadenas compartidas).
function hojaXml(filas, { encabezado = true } = {}) {
  const letra = n => { let s = ''; n++; while (n > 0) { const m = (n - 1) % 26; s = String.fromCharCode(65 + m) + s; n = Math.floor((n - 1) / 26); } return s; };
  const fila = (valores, r) => `<row r="${r}">${valores.map((x, c) => {
    const ref = `${letra(c)}${r}`;
    if (x === null || x === undefined || x === '') return '';
    if (typeof x === 'number' && Number.isFinite(x)) return `<c r="${ref}"${encabezado && r === 1 ? ' s="1"' : ''}><v>${x}</v></c>`;
    return `<c r="${ref}" t="inlineStr"${encabezado && r === 1 ? ' s="1"' : ''}><is><t xml:space="preserve">${escaparXml(x)}</t></is></c>`;
  }).join('')}</row>`;
  return `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">${encabezado ? '<sheetViews><sheetView workbookViewId="0"><pane ySplit="1" topLeftCell="A2" activePane="bottomLeft" state="frozen"/></sheetView></sheetViews>' : ''}<sheetData>${filas.map((f, i) => fila(f, i + 1)).join('')}</sheetData></worksheet>`;
}

function armarXlsx(hojas) {
  const nombreHoja = s => s.replace(/[\\/?*[\]:]/g, ' ').slice(0, 31);
  return armarZip([
    { nombre: '[Content_Types].xml', contenido: `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/><Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/>${hojas.map((_, i) => `<Override PartName="/xl/worksheets/hoja${i + 1}.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>`).join('')}</Types>` },
    { nombre: '_rels/.rels', contenido: `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/></Relationships>` },
    { nombre: 'xl/workbook.xml', contenido: `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><sheets>${hojas.map((h, i) => `<sheet name="${escaparXml(nombreHoja(h.nombre))}" sheetId="${i + 1}" r:id="rId${i + 1}"/>`).join('')}</sheets></workbook>` },
    { nombre: 'xl/_rels/workbook.xml.rels', contenido: `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">${hojas.map((_, i) => `<Relationship Id="rId${i + 1}" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/hoja${i + 1}.xml"/>`).join('')}<Relationship Id="rIdEstilos" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/></Relationships>` },
    { nombre: 'xl/styles.xml', contenido: `<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<styleSheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><fonts count="2"><font><sz val="11"/><name val="Calibri"/></font><font><b/><sz val="11"/><name val="Calibri"/></font></fonts><fills count="2"><fill><patternFill patternType="none"/></fill><fill><patternFill patternType="gray125"/></fill></fills><borders count="1"><border><left/><right/><top/><bottom/><diagonal/></border></borders><cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs><cellXfs count="2"><xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0"/><xf numFmtId="0" fontId="1" fillId="0" borderId="0" xfId="0" applyFont="1"/></cellXfs></styleSheet>` },
    ...hojas.map((h, i) => ({ nombre: `xl/worksheets/hoja${i + 1}.xml`, contenido: hojaXml(h.filas, h) }))
  ]);
}

export async function exportarBase(app, formato) {
  try {
    const v = await pedirBase(app);
    const base = nombreArchivo((app.archivo?.nombre || 'base').replace(/\.[^.]+$/, ''));
    const sufijo = app.pasos.length ? '_limpia' : '';
    if (formato === 'csv') {
      descargar(new Blob([csvDe(v)], { type: 'text/csv;charset=utf-8' }), `${base}${sufijo}.csv`);
    } else {
      const datos = [v.nombres];
      for (let i = 0; i < v.filas; i++) datos.push(v.columnas.map(c => c[i]));
      const b = bitacora(app);
      const resumen = [[t('exportar.col_archivo'), app.archivo?.nombre || ''], [t('exportar.col_fecha'), hoy()],
        [t('exportar.col_recibidos'), v.total], [t('exportar.col_incluidos'), v.filas]];
      const hojas = [
        { nombre: t('exportar.hoja_datos'), filas: datos },
        { nombre: t('exportar.hoja_bitacora'), filas: [b.columnas, ...b.filas, [], ...resumen] },
        { nombre: t('exportar.hoja_libro'), filas: [columnasLibro(), ...libroFilas(v)] }
      ];
      descargar(new Blob([armarXlsx(hojas)], { type: 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet' }), `${base}${sufijo}.xlsx`);
    }
    if (v.filas < v.total) avisoFlotante(t('exportar.solo_incluidos', { filas: entero(v.filas), total: entero(v.total) }), 5000);
  } catch (e) {
    avisoFlotante(t('exportar.error', { detalle: e.message }), 6000);
  }
}

// Bitácora y libro de códigos en Word, para el anexo del reporte.
export async function exportarAnexoWord(app) {
  try {
    const v = await pedirBase(app);
    const b = bitacora(app);
    const bloques = [];
    if (b.filas.length) bloques.push(tablaSimple(t('exportar.bitacora_titulo'), b.columnas, b.filas,
      t('exportar.bitacora_nota', { incluidas: entero(v.filas), filas: entero(v.total), archivo: app.archivo.nombre })));
    bloques.push(tablaSimple(t('exportar.libro_titulo'), columnasLibro(), libroFilas(v)));
    const docx = await armarDocx({ titulo: t('exportar.anexo_titulo'), subtitulo: t('exportar.doc_subtitulo', { archivo: app.archivo?.nombre || '', fecha: hoy() }),
      secciones: [{ titulo: t('exportar.datos_titulo'), bloques }] });
    const base = nombreArchivo((app.archivo?.nombre || 'base').replace(/\.[^.]+$/, ''));
    descargar(new Blob([docx], { type: 'application/vnd.openxmlformats-officedocument.wordprocessingml.document' }), `${base}_bitacora_y_libro_de_codigos.docx`);
  } catch (e) {
    avisoFlotante(t('exportar.error', { detalle: e.message }), 6000);
  }
}

// Menú Exportar de la barra superior.
export function menuExportar(app, item) {
  return [
    el('div', { class: 'grupo-menu' }, t('exportar.grupo_resultados')),
    item(t('exportar.resultados_word'), () => exportarResultadosWord(app), { 'data-exportar': 'resultados-word', disabled: !app.analisis.length && !app.pasos.length }),
    el('div', { class: 'grupo-menu' }, t('exportar.grupo_base')),
    item(t('exportar.base_excel'), () => exportarBase(app, 'xlsx'), { 'data-exportar': 'base-excel' }),
    item(t('exportar.base_csv'), () => exportarBase(app, 'csv'), { 'data-exportar': 'base-csv' }),
    item(t('exportar.anexo_word'), () => exportarAnexoWord(app), { 'data-exportar': 'anexo-word' })
  ];
}
