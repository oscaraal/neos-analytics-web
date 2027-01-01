// Idiomas. Dos fuentes de texto:
//   textos/interfaz.<idioma>.json      botones, menús y etiquetas de la interfaz
//   vendor/motor/textos/<idioma>.json  avisos e interpretación del motor (claves)
// Cada idioma va por separado: nunca se mezclan.

const TEXTOS = new URL('../textos/', import.meta.url);
const TEXTOS_MOTOR = new URL('../vendor/motor/textos/', import.meta.url);

let idioma = 'es';
let interfaz = {};
let motor = {};

export async function cambiarIdioma(nuevo) {
  const [a, b] = await Promise.all([
    fetch(new URL(`interfaz.${nuevo}.json`, TEXTOS)).then(r => r.json()),
    fetch(new URL(`${nuevo}.json`, TEXTOS_MOTOR)).then(r => r.json())
  ]);
  idioma = nuevo;
  interfaz = a;
  motor = b;
  document.documentElement.lang = nuevo;
  try { localStorage.setItem('neos.idioma', nuevo); } catch { /* sin almacenamiento */ }
}

export function idiomaGuardado() {
  try { return localStorage.getItem('neos.idioma') || 'es'; } catch { return 'es'; }
}

export const idiomaActual = () => idioma;

// Etiquetas de variable ("Precio" para sat_precio), puestas en Preparar
// datos > Etiquetas y orden de categorías o traídas de SPSS. Los títulos, los
// ejes, las tablas y las frases muestran la etiqueta donde iría el nombre.
let rotulos = new Map();
let nombres = new Set();
export function ponerRotulos(variables = []) {
  rotulos = new Map(variables.filter(v => v.etiqueta).map(v => [v.nombre, String([].concat(v.etiqueta)[0])]));
  nombres = new Set(variables.map(v => v.nombre));
}
export const esVariable = v => typeof v === 'string' && nombres.has(v);
export const rotulo = v => (typeof v === 'string' && rotulos.get(v)) || v;

// Texto de la interfaz. Si la clave falta, se ve la clave (así se nota).
export function t(clave, valores = {}) {
  const plantilla = interfaz[clave];
  if (plantilla === undefined) return clave;
  return plantilla.replace(/\{(\w+)\}/g, (_, n) => (rotulo(valores[n]) ?? `{${n}}`));
}

// Texto opcional de un objeto {es, en} (los formularios de técnica).
export function local(objeto) {
  if (objeto == null) return '';
  if (typeof objeto === 'string') return objeto;
  return objeto[idioma] ?? objeto.es ?? '';
}

// ----- Números -----

export function numero(x, decimales = 3) {
  if (x === null || x === undefined || Number.isNaN(x)) return '';
  if (typeof x !== 'number') return String(x);
  if (!Number.isFinite(x)) return x > 0 ? '∞' : '−∞';
  // Miles separados con coma, como pide APA para 1,000 o más.
  const [ent, dec] = Math.abs(x).toFixed(decimales).split('.');
  const s = ent.replace(/\B(?=(\d{3})+(?!\d))/g, ',') + (dec !== undefined ? '.' + dec : '');
  return x < 0 && Number(s.replace(/,/g, '')) !== 0 ? '−' + s : s;
}

export function entero(x) {
  if (x === null || x === undefined) return '';
  return typeof x === 'number' ? numero(Math.round(x), 0) : String(x);
}

// Valor p en APA: sin cero inicial, tres decimales, "< .001" si es menor.
export function valorP(p) {
  if (p === null || p === undefined) return '';
  if (p < 0.001) return '< .001';
  if (p > 0.9995) return '> .999';
  return p.toFixed(3).replace(/^0/, '');
}

// Un nivel alfa o un criterio: sin cero inicial y sin ceros de más (.05, .001).
export function nivel(a) {
  if (a === null || a === undefined) return '';
  return String(+(+a).toFixed(4)).replace(/^0\./, '.');
}

export function porcentaje(x, decimales = 1) {
  if (x === null || x === undefined) return '';
  const s = Math.abs(x * 100).toFixed(decimales);
  return `${x < 0 && Number(s) !== 0 ? '−' : ''}${s}%`;
}

// Una lista de valores en prosa: "a, b y c" o "a, b and c".
function lista(valores) {
  const v = valores.map(x => (typeof x === 'number' ? numeroSuelto(x) : String(x)));
  if (v.length <= 1) return v.join('');
  const y = idioma === 'en' ? 'and' : 'y';
  return `${v.slice(0, -1).join(', ')} ${y} ${v[v.length - 1]}`;
}

// Un número dentro de una frase: entero tal cual; un criterio de uno o dos
// decimales (0.40, 2.50), con dos; lo calculado, con los tres de las tablas.
function numeroSuelto(x) {
  if (Number.isInteger(x)) return entero(x);
  return numero(x, Math.abs(x * 100 - Math.round(x * 100)) < 1e-9 ? 2 : 3);
}

// ----- Avisos e interpretación del motor -----
// {x} valor, {x:%} porcentaje, {x:p} valor p en APA, {x:a} nivel alfa,
// {x:codigo} texto de la clave codigo.<valor>. "= {x:p}" con p < .001 se
// escribe "< .001". {x|uno|varios} elige la forma singular o plural según
// cuántos elementos trae x (una lista) o cuánto vale (un número).
const ACOTADOS_FRASE = /^(r|r2|v|eta|kappa|ari|rand_ajustado|auc|auc_estimacion|cfi|tli|rmsea|srmr|kmo|estres|lambda|alfa|silueta)$/;

export function mensaje({ clave, valores = {} }) {
  let plantilla = motor[clave];
  if (plantilla === undefined) return clave;
  const valor = n => {
    const v = valores[n];
    return Array.isArray(v) && v.length === 1 ? v[0] : v;
  };
  plantilla = plantilla.replace(/\{(\w+)\|([^|}]*)\|([^}]*)\}/g, (_, n, uno, varios) => {
    const v = valores[n];
    const cuenta = Array.isArray(v) ? v.length : typeof v === 'number' ? v : v == null ? 0 : 1;
    return cuenta === 1 ? uno : varios;
  });
  plantilla = plantilla.replace(/=\s*\{(\w+):p\}/g, (todo, n) => {
    const p = valor(n);
    return typeof p === 'number' && p < 0.001 ? '< .001' : `= ${valorP(p)}`;
  });
  return plantilla.replace(/\{(\w+)(?::(%|p|a3|a|codigo|\.\d))?\}/g, (_, n, formato) => {
    const v = valor(n);
    if (v === undefined || v === null) return '';
    if (formato === 'a') return nivel(v);
    // {x:a3}: coeficiente que no pasa de 1 (alfa de Cronbach), tres decimales sin cero inicial.
    if (formato === 'a3' && typeof v === 'number') return numero(v, 3).replace(/^(−?)0\./, '$1.');
    // {x:.2}: número con esos decimales fijos.
    if (formato && formato.startsWith('.') && typeof v === 'number') {
      const x = numero(v, Number(formato.slice(1)));
      return ACOTADOS_FRASE.test(n) && Math.abs(v) < 1 ? x.replace(/^([−-]?)0\./, '$1.') : x;
    }
    // En una frase, "10%" y no "10.0%".
    const enFrase = x => porcentaje(x).replace(/\.0%$/, '%');
    if (formato === '%') return Array.isArray(v) ? lista(v.map(enFrase)) : enFrase(v);
    if (formato === 'p') return valorP(v);
    if (formato === 'codigo') {
      const unir = x => {
        // "promedio_movil:6" → codigo.promedio_movil_n con n = 6.
        const [base, n] = String(x).split(':');
        if (n !== undefined && motor[`codigo.${base}_n`]) return motor[`codigo.${base}_n`].replace('{n}', n.replace(/^0\./, '.'));
        return motor[`codigo.${x}`] ?? String(x);
      };
      return Array.isArray(v) ? lista(v.map(unir)) : unir(v);
    }
    if (Array.isArray(v)) return lista(v.map(rotulo));
    // APA: sin cero inicial en lo que no pasa de 1 (r = .67, V = .219).
    if (typeof v === 'number' && ACOTADOS_FRASE.test(n) && Math.abs(v) < 1) return numeroSuelto(v).replace(/^([−-]?)0\./, '$1.');
    return typeof v === 'number' ? numeroSuelto(v) : String(rotulo(v));
  });
}
