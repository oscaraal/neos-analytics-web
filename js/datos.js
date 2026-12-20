// Panel de datos: bienvenida para abrir un archivo y rejilla con la base.
import { t } from './i18n.js';
import { el, iconoTipo } from './util.js';

const FILAS_POR_TRAMO = 200;

// Bytes del archivo listos para R. Un CSV que no es UTF-8 válido viene casi
// siempre de Excel en Windows (Windows-1252): se pasa a UTF-8.
export async function leerArchivo(archivo) {
  const bytes = new Uint8Array(await archivo.arrayBuffer());
  const extension = (archivo.name.split('.').pop() || '').toLowerCase();
  if (extension !== 'csv') return { bytes, recodificado: false };
  try {
    new TextDecoder('utf-8', { fatal: true }).decode(bytes);
    return { bytes, recodificado: false };
  } catch {
    const texto = new TextDecoder('windows-1252').decode(bytes);
    return { bytes: new TextEncoder().encode(texto), recodificado: true };
  }
}

export function dibujarBienvenida(contenedor, { alAbrir, alSoltar }) {
  contenedor.replaceChildren();
  const boton = el('button', { class: 'boton-principal', type: 'button' }, t('bienvenida.boton'));
  boton.addEventListener('click', alAbrir);
  const zona = el('div', { class: 'bienvenida' },
    el('h2', {}, t('bienvenida.titulo')),
    el('p', {}, t('bienvenida.texto')),
    boton,
    el('p', { style: 'margin:12px 0 0;font-size:12px' }, t('bienvenida.arrastre')));
  activarSoltar(zona, alSoltar);
  contenedor.append(zona);
}

export function activarSoltar(zona, alSoltar) {
  zona.addEventListener('dragover', e => {
    if (![...e.dataTransfer.types].includes('Files')) return;
    e.preventDefault();
    zona.classList.add('sobre');
  });
  zona.addEventListener('dragleave', () => zona.classList.remove('sobre'));
  zona.addEventListener('drop', e => {
    if (!e.dataTransfer.files.length) return;
    e.preventDefault();
    zona.classList.remove('sobre');
    alSoltar(e.dataTransfer.files[0]);
  });
}

// Rejilla de la base. Pide al motor tramos de filas a medida que se baja.
export class Rejilla {
  constructor(contenedor, motor) {
    this.contenedor = contenedor;
    this.motor = motor;
    this.base = null;
    this.cargadas = 0;
  }

  async mostrar(base) {
    this.base = base;
    this.cargadas = 0;
    this.contenedor.replaceChildren();
    const encabezados = el('tr', {}, el('th', { class: 'fila-num' }, ''),
      ...base.variables.map(v => el('th', { title: `${t('datos.tipo.' + v.tipo)} · ${t('datos.ausentes', { n: v.ausentes })}` },
        iconoTipo(v.tipo), v.nombre)));
    this.cuerpo = el('tbody');
    this.pie = el('div', { class: 'rejilla-pie' });
    this.marco = el('div', { class: 'rejilla' }, el('table', {}, el('thead', {}, encabezados), this.cuerpo), this.pie);
    this.contenedor.append(this.marco);
    this.marco.addEventListener('scroll', () => {
      const m = this.marco;
      if (m.scrollTop + m.clientHeight > m.scrollHeight - 300) this.siguienteTramo();
    });
    await this.siguienteTramo();
  }

  async siguienteTramo() {
    if (this.ocupada || !this.base || this.cargadas >= this.base.filas) return;
    this.ocupada = true;
    try {
      const r = await this.motor.sesion('vista_datos', { nombre: this.base.nombre, desde: this.cargadas + 1, cuantas: FILAS_POR_TRAMO });
      if (r.estado !== 'ok') return;
      const v = r.valor;
      const columnas = this.base.variables.map(x => v.columnas[x.nombre]);
      const tipos = this.base.variables.map(x => x.tipo);
      // Filas que el filtro deja fuera de los análisis: se ven en gris.
      const fuera = new Set([].concat(v.excluidas ?? []));
      const fragmento = document.createDocumentFragment();
      for (let i = 0; i <= v.hasta - v.desde; i++) {
        const excluida = fuera.has(v.desde + i);
        const fila = el('tr', { class: excluida ? 'excluida' : null, title: excluida ? t('datos.fila_excluida') : null },
          el('td', { class: 'fila-num' }, String(v.desde + i)));
        columnas.forEach((col, j) => {
          const valor = Array.isArray(col) ? col[i] : col;
          const vacio = valor === null || valor === undefined;
          fila.append(el('td', { class: (tipos[j] === 'numerica' ? 'num' : '') + (vacio ? ' na' : '') },
            vacio ? '·' : verValor(valor)));
        });
        fragmento.append(fila);
      }
      this.cuerpo.append(fragmento);
      this.cargadas = v.hasta;
      this.pie.replaceChildren();
      if (this.base.incluidas !== undefined && this.base.incluidas < this.base.filas) {
        this.pie.append(el('p', { class: 'rejilla-filtro' }, t('datos.filtro_resumen', { incluidas: this.base.incluidas.toLocaleString('en-US'), filas: this.base.filas.toLocaleString('en-US') })));
      }
      if (this.cargadas < this.base.filas) {
        const mas = el('button', { class: 'boton-secundario', type: 'button' },
          t('datos.mas_filas', { mostradas: this.cargadas, total: this.base.filas }));
        mas.addEventListener('click', () => this.siguienteTramo());
        this.pie.append(mas);
      }
    } finally {
      this.ocupada = false;
    }
  }
}

// En la rejilla, un número calculado (pronósticos, puntuaciones) se ve con a lo
// más 4 decimales; la base guarda el valor completo y así se exporta.
// Los negativos llevan el signo menos (−), como en los resultados.
function verValor(v) {
  if (typeof v !== 'number') return String(v);
  const texto = Number.isInteger(v) ? String(v) : String(+v.toFixed(4));
  return texto.replace(/^-/, '\u2212');
}
