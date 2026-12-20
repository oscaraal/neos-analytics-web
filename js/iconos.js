// Iconos de la cinta de análisis (trazos simples, 24 × 24).
import { svg } from './util.js';

const TRAZOS = {
  tabla: [['rect', { x: 3, y: 4, width: 18, height: 16, rx: 1.5 }], ['line', { x1: 3, y1: 9, x2: 21, y2: 9 }], ['line', { x1: 3, y1: 14.5, x2: 21, y2: 14.5 }], ['line', { x1: 9, y1: 4, x2: 9, y2: 20 }], ['line', { x1: 15, y1: 4, x2: 15, y2: 20 }]],
  barras: [['rect', { x: 3, y: 12, width: 4, height: 9, rx: 1 }], ['rect', { x: 10, y: 6, width: 4, height: 15, rx: 1 }], ['rect', { x: 17, y: 9, width: 4, height: 12, rx: 1 }]],
  lupa: [['circle', { cx: 10, cy: 10, r: 6 }], ['line', { x1: 14.5, y1: 14.5, x2: 21, y2: 21 }]],
  balanza: [['line', { x1: 12, y1: 3, x2: 12, y2: 21 }], ['line', { x1: 4, y1: 7, x2: 20, y2: 7 }], ['path', { d: 'M4 7 L1.5 13 H6.5 Z' }], ['path', { d: 'M20 7 L17.5 13 H22.5 Z' }], ['line', { x1: 8, y1: 21, x2: 16, y2: 21 }]],
  recta: [['line', { x1: 3, y1: 20, x2: 21, y2: 5 }], ['circle', { cx: 6, cy: 15, r: 1.3 }], ['circle', { cx: 10, cy: 14, r: 1.3 }], ['circle', { cx: 14, cy: 9, r: 1.3 }], ['circle', { cx: 18, cy: 9, r: 1.3 }]],
  factores: [['circle', { cx: 12, cy: 5, r: 3 }], ['rect', { x: 2, y: 15, width: 5, height: 5, rx: 1 }], ['rect', { x: 9.5, y: 15, width: 5, height: 5, rx: 1 }], ['rect', { x: 17, y: 15, width: 5, height: 5, rx: 1 }], ['line', { x1: 11, y1: 8, x2: 5, y2: 15 }], ['line', { x1: 12, y1: 8, x2: 12, y2: 15 }], ['line', { x1: 13, y1: 8, x2: 19, y2: 15 }]],
  grupos: [['circle', { cx: 7, cy: 8, r: 4 }], ['circle', { cx: 17, cy: 7, r: 3 }], ['circle', { cx: 13, cy: 17, r: 4 }]],
  mapa: [['path', { d: 'M3 6 L9 4 L15 6 L21 4 V18 L15 20 L9 18 L3 20 Z' }], ['line', { x1: 9, y1: 4, x2: 9, y2: 18 }], ['line', { x1: 15, y1: 6, x2: 15, y2: 20 }]],
  red: [['circle', { cx: 5, cy: 12, r: 3 }], ['circle', { cx: 19, cy: 6, r: 3 }], ['circle', { cx: 19, cy: 18, r: 3 }], ['line', { x1: 8, y1: 11, x2: 16, y2: 7 }], ['line', { x1: 8, y1: 13, x2: 16, y2: 17 }]],
  serie: [['path', { d: 'M3 17 L7 12 L11 14 L15 7 L21 10' }], ['line', { x1: 3, y1: 21, x2: 21, y2: 21 }]],
  cliente: [['circle', { cx: 12, cy: 8, r: 4 }], ['path', { d: 'M4 21 C4 15 20 15 20 21' }]],
  texto: [['path', { d: 'M4 5 H20 V16 H10 L6 20 V16 H4 Z' }], ['line', { x1: 8, y1: 9, x2: 16, y2: 9 }], ['line', { x1: 8, y1: 12, x2: 13, y2: 12 }]]
};

export function iconoCinta(nombre) {
  const s = svg('svg', { viewBox: '0 0 24 24', fill: 'none', stroke: '#1f6feb', 'stroke-width': 1.6, 'stroke-linecap': 'round', 'stroke-linejoin': 'round', 'aria-hidden': 'true' });
  for (const [etiqueta, atributos] of TRAZOS[nombre] || TRAZOS.barras) s.append(svg(etiqueta, atributos));
  return s;
}
