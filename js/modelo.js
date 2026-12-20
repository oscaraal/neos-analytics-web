// Geometría del diagrama de ecuaciones estructurales, compartida por el
// lienzo donde el usuario arma el modelo y por el diagrama de resultados:
// así los dos se ven en el mismo lugar, como en SmartPLS.

// Los indicadores de cada constructo se guardan como un recuadro más del
// formulario, con esta clave.
export const idConstructo = nombre => `constructo:${nombre}`;

export const LIENZO = { ancho: 680, alto: 440 };
export const ELIPSE = { rx: 46, ry: 23 };
export const INDICADOR = { ancho: 58, alto: 20, separacion: 5, distancia: 42 };

// Lugar de fábrica de los constructos que todavía no tienen uno: en capas
// según la cadena de flechas (los exógenos a la izquierda).
export function ubicarFaltantes(nombres, trayectorias, posiciones) {
  const capa = Object.fromEntries(nombres.map(n => [n, 0]));
  for (let i = 0; i < nombres.length; i++) {
    for (const [a, b] of trayectorias) if (capa[a] !== undefined && capa[b] !== undefined) capa[b] = Math.max(capa[b], capa[a] + 1);
  }
  const porCapa = {};
  for (const n of nombres) (porCapa[capa[n]] ??= []).push(n);
  const capas = Object.keys(porCapa).length;
  const salida = { ...posiciones };
  for (const n of nombres) {
    if (salida[n]) continue;
    const grupo = porCapa[capa[n]];
    const k = grupo.indexOf(n);
    const x = capas <= 1 ? 140 + k * 180 : 140 + capa[n] * ((LIENZO.ancho - 280) / Math.max(1, capas - 1));
    const y = capas <= 1 ? LIENZO.alto / 2 : LIENZO.alto * (k + 1) / (grupo.length + 1);
    salida[n] = [Math.round(x), Math.round(y)];
  }
  return salida;
}

// Punto del borde de la elipse en dirección a (tx, ty).
export function bordeElipse(cx, cy, tx, ty, rx = ELIPSE.rx, ry = ELIPSE.ry) {
  const dx = tx - cx, dy = ty - cy;
  if (dx === 0 && dy === 0) return [cx, cy];
  const k = 1 / Math.sqrt((dx * dx) / (rx * rx) + (dy * dy) / (ry * ry));
  return [cx + dx * k, cy + dy * k];
}

export function dentroElipse(cx, cy, x, y, holgura = 1) {
  const dx = (x - cx) / (ELIPSE.rx * holgura), dy = (y - cy) / (ELIPSE.ry * holgura);
  return dx * dx + dy * dy <= 1;
}

// Constructos con su lugar e indicadores alrededor, del lado que no ocupan
// las flechas del modelo.
export function geometriaModelo({ nombres, indicadores, trayectorias, posiciones }) {
  const pos = ubicarFaltantes(nombres, trayectorias, posiciones || {});
  const constructos = nombres.map(n => {
    const [x, y] = pos[n];
    // Los indicadores van del lado más alejado de las flechas: el que tiene
    // menor coseno máximo con la dirección de los constructos vecinos.
    const direcciones = [];
    for (const [a, b] of trayectorias) {
      const otro = a === n ? b : b === n ? a : null;
      if (!otro || !pos[otro]) continue;
      const dx = pos[otro][0] - x, dy = pos[otro][1] - y, d = Math.hypot(dx, dy) || 1;
      direcciones.push([dx / d, dy / d]);
    }
    let lado;
    if (!direcciones.length) lado = x < LIENZO.ancho / 2 ? 'izquierda' : 'derecha';
    else {
      const lados = [['izquierda', -1, 0], ['derecha', 1, 0], ['arriba', 0, -1], ['abajo', 0, 1]];
      let mejor = Infinity;
      for (const [nombre, ux, uy] of lados) {
        const peor = Math.max(...direcciones.map(([dx, dy]) => dx * ux + dy * uy));
        if (peor < mejor - 1e-9) { mejor = peor; lado = nombre; }
      }
    }
    return { nombre: n, x, y, lado };
  });
  const lista = [];
  for (const c of constructos) {
    const ind = indicadores[c.nombre] || [];
    const { ancho: w, alto: h, separacion: s, distancia: d } = INDICADOR;
    ind.forEach((nombre, i) => {
      const k = i - (ind.length - 1) / 2;
      let x, y, ax, ay;
      if (c.lado === 'izquierda' || c.lado === 'derecha') {
        y = c.y + k * (h + s) - h / 2;
        x = c.lado === 'izquierda' ? c.x - ELIPSE.rx - d - w : c.x + ELIPSE.rx + d;
        ax = c.lado === 'izquierda' ? x + w : x;
        ay = y + h / 2;
      } else {
        x = c.x + k * (w + s) - w / 2;
        y = c.lado === 'arriba' ? c.y - ELIPSE.ry - d - h : c.y + ELIPSE.ry + d;
        ax = x + w / 2;
        ay = c.lado === 'arriba' ? y + h : y;
      }
      const [bx, by] = bordeElipse(c.x, c.y, ax, ay);
      lista.push({ nombre, constructo: c.nombre, x, y, w, h, ax, ay, bx, by });
    });
  }
  return { posiciones: pos, constructos, indicadores: lista };
}

// Caja que encierra todo el dibujo, para recortar el diagrama de resultados.
export function cajaDelDibujo(geo) {
  const xs = [], ys = [];
  for (const c of geo.constructos) { xs.push(c.x - ELIPSE.rx, c.x + ELIPSE.rx); ys.push(c.y - ELIPSE.ry, c.y + ELIPSE.ry); }
  for (const i of geo.indicadores) { xs.push(i.x, i.x + i.w); ys.push(i.y, i.y + i.h); }
  if (!xs.length) return { x: 0, y: 0, ancho: LIENZO.ancho, alto: LIENZO.alto };
  const x = Math.min(...xs), y = Math.min(...ys);
  return { x, y, ancho: Math.max(...xs) - x, alto: Math.max(...ys) - y };
}

// Nombre sugerido para un constructo hecho con variables soltadas en el
// lienzo: la raíz común de sus nombres en mayúsculas (sat1, sat2 → SAT).
export function nombreSugerido(variables, ocupado) {
  const raices = variables.map(v => v.replace(/[\d_.\s-]+$/, ''));
  let raiz = raices[0] || '';
  for (const r of raices) { let i = 0; while (i < raiz.length && i < r.length && raiz[i].toLowerCase() === r[i].toLowerCase()) i++; raiz = raiz.slice(0, i); }
  raiz = raiz.normalize('NFD').replace(/[\u0300-\u036f]/g, '').replace(/[^A-Za-z0-9_]/g, '').toUpperCase().slice(0, 12);
  if (!/^[A-Za-z]/.test(raiz)) raiz = 'C';
  let nombre = raiz === 'C' ? 'C1' : raiz, k = raiz === 'C' ? 1 : 1;
  while (ocupado(nombre)) nombre = `${raiz}${++k}`;
  return nombre;
}
