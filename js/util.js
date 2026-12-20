// Ayudas para construir la página sin marco.
// Todo texto entra con textContent (nunca como HTML): los nombres de
// variables y los valores de la base los escribió otra persona.

export function el(etiqueta, atributos = {}, ...hijos) {
  const nodo = document.createElement(etiqueta);
  for (const [k, v] of Object.entries(atributos)) {
    if (v === undefined || v === null || v === false) continue;
    if (k === 'class') nodo.className = v;
    else if (k === 'style') nodo.style.cssText = v;
    else nodo.setAttribute(k, v === true ? '' : v);
  }
  for (const h of hijos.flat(Infinity)) {
    if (h === null || h === undefined || h === false) continue;
    nodo.append(h instanceof Node ? h : document.createTextNode(String(h)));
  }
  return nodo;
}

const SVG = 'http://www.w3.org/2000/svg';
export function svg(etiqueta, atributos = {}, ...hijos) {
  const nodo = document.createElementNS(SVG, etiqueta);
  for (const [k, v] of Object.entries(atributos)) {
    if (v !== undefined && v !== null) nodo.setAttribute(k, v);
  }
  for (const h of hijos.flat(Infinity)) {
    if (h === null || h === undefined) continue;
    nodo.append(h instanceof Node ? h : document.createTextNode(String(h)));
  }
  return nodo;
}

// Icono del tipo de variable: regla para numérica, letras para texto.
export function iconoTipo(tipo) {
  const s = svg('svg', { viewBox: '0 0 16 16', class: `icono-tipo ${tipo}`, 'aria-hidden': 'true' });
  if (tipo === 'numerica') {
    s.append(svg('rect', { x: 1.5, y: 5, width: 13, height: 6, rx: 1, fill: 'none', stroke: 'currentColor', 'stroke-width': 1.3 }),
      ...[4, 6.5, 9, 11.5].map((x, i) => svg('line', { x1: x, x2: x, y1: 5, y2: i % 2 ? 7.5 : 8.5, stroke: 'currentColor', 'stroke-width': 1.1 })));
  } else {
    s.append(svg('circle', { cx: 4, cy: 5, r: 1.6, fill: 'currentColor' }), svg('circle', { cx: 4, cy: 11, r: 1.6, fill: 'currentColor' }),
      svg('line', { x1: 7.5, x2: 14.5, y1: 5, y2: 5, stroke: 'currentColor', 'stroke-width': 1.4 }),
      svg('line', { x1: 7.5, x2: 14.5, y1: 11, y2: 11, stroke: 'currentColor', 'stroke-width': 1.4 }));
  }
  return s;
}

export function avisoFlotante(texto, ms = 3200) {
  const nodo = el('div', { class: 'aviso-flotante', role: 'status' }, texto);
  document.body.append(nodo);
  setTimeout(() => nodo.remove(), ms);
}

export function retrasar(funcion, ms) {
  let reloj;
  return (...a) => { clearTimeout(reloj); reloj = setTimeout(() => funcion(...a), ms); };
}
