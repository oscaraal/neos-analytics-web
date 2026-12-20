// Reportar una falla o una mejora desde la app, con la plantilla que usan
// los Cowork de las materias (B_Reporte_de_mejoras). El reporte se copia o
// se guarda como archivo; nada sale de la computadora por sí solo.
import { VERSION } from './version.js';
import { el, avisoFlotante } from './util.js';
import { t, idiomaActual } from './i18n.js';
import { abrirDialogo } from './dialogo.js';
import { descargar } from './exportar.js';

export function plataforma() {
  const ua = navigator.userAgent;
  const so = /Windows/.test(ua) ? 'Windows' : /Mac OS X|Macintosh/.test(ua) ? 'Mac' : /Linux/.test(ua) ? 'Linux' : '';
  if (/Electron\//.test(ua)) return { tipo: 'escritorio', texto: `${t('reporte.app')} ${so}`.trim() };
  const nav = /Edg\//.test(ua) ? 'Edge' : /Chrome\//.test(ua) ? 'Chrome' : /Firefox\//.test(ua) ? 'Firefox' : /Safari\//.test(ua) ? 'Safari' : '';
  return { tipo: 'web', texto: `${t('reporte.web')} (${[nav, so].filter(Boolean).join(', ')})` };
}

export function abrirReporte(app) {
  const hoy = new Date().toISOString().slice(0, 10);
  const campo = (id, etiqueta, nodo) => el('label', { class: 'reporte-campo' }, el('span', {}, etiqueta), nodo);
  const area = (id, ayuda) => el('textarea', { id: `reporte-${id}`, rows: 3, placeholder: ayuda });
  const tipo = el('select', { id: 'reporte-tipo' }, ...['falla', 'confusa', 'falta', 'idea'].map(v => el('option', { value: v }, t(`reporte.tipo.${v}`))));
  const materia = el('input', { id: 'reporte-materia', type: 'text', placeholder: t('reporte.materia_ejemplo') });
  const hice = area('hice', t('reporte.hice_ayuda'));
  const esperaba = area('esperaba', t('reporte.esperaba_ayuda'));
  const paso = area('paso', t('reporte.paso_ayuda'));
  const activo = app.analisis.find(a => a.id === app.activo) || app.analisis[app.analisis.length - 1];
  // La técnica la elige quien reporta (antes se tomaba sola la del último
  // análisis, aunque el reporte fuera de un paso de datos).
  const tecnicas = [...new Set(app.analisis.map(a => a.tecnica))];
  const tecnica = el('select', { id: 'reporte-tecnica' },
    el('option', { value: '', selected: !activo && !app.pasos?.length }, t('reporte.tecnica_ninguna')),
    el('option', { value: 'datos', selected: !activo && !!app.pasos?.length }, t('grupo.datos')),
    ...tecnicas.map(x => el('option', { value: x, selected: activo?.tecnica === x }, t(`tecnica.${x}`))));
  const contexto = [
    `${t('reporte.version')}: NEOS ${VERSION}, ${plataforma().texto}`,
    `${t('reporte.motor')}: ${app.motor?.manifiesto?.motor ?? '?'} (webR ${app.motor?.manifiesto?.webr ?? '?'})`,
    `${t('reporte.base')}: ${app.archivo?.nombre ?? t('reporte.sin_base')}`,
    app.pasos.length ? `${t('reporte.pasos')}: ${app.pasos.length}` : null
  ].filter(Boolean);
  const texto = () => [
    `# ${t('reporte.titulo')}`, '',
    `${t('reporte.materia')}: ${materia.value}`,
    `${t('reporte.fecha')}: ${hoy}`,
    ...contexto,
    tecnica.value ? `${t('reporte.tecnica')}: ${tecnica.options[tecnica.selectedIndex].text}` : null,
    `${t('reporte.tipo')}: ${tipo.options[tipo.selectedIndex].text}`,
    `${t('reporte.idioma')}: ${idiomaActual().toUpperCase()}`, '',
    `## ${t('reporte.hice')}`, hice.value, '',
    `## ${t('reporte.esperaba')}`, esperaba.value, '',
    `## ${t('reporte.paso')}`, paso.value, ''
  ].filter(x => x !== null).join('\n');
  // Un reporte sin "Qué hice" ni "Qué pasó" no sirve: se pide antes de guardarlo.
  const completo = () => {
    if (hice.value.trim() && paso.value.trim()) return true;
    avisoFlotante(t('reporte.falta_texto'), 4000);
    (hice.value.trim() ? paso : hice).focus();
    return false;
  };
  const cuerpo = el('div', { class: 'reporte' },
    el('p', { class: 'reporte-nota' }, t('reporte.nota')),
    campo('materia', t('reporte.materia'), materia), campo('tipo', t('reporte.tipo'), tipo), campo('tecnica', t('reporte.tecnica'), tecnica),
    campo('hice', t('reporte.hice'), hice), campo('esperaba', t('reporte.esperaba'), esperaba), campo('paso', t('reporte.paso'), paso),
    el('div', { class: 'reporte-contexto' }, el('span', {}, t('reporte.se_agrega')), el('ul', {}, contexto.map(c => el('li', {}, c)))),
    el('p', { class: 'reporte-nota' }, t('reporte.como_enviar')));
  abrirDialogo({
    titulo: t('reporte.titulo'), cuerpo, clase: 'dialogo-reporte',
    botones: [
      { texto: t('reporte.guardar_proyecto'), accion: 'reporte-proyecto', cierra: false, alPulsar: () => { if (app.base) app.guardarProyecto(); else avisoFlotante(t('menu.sin_datos')); } },
      { texto: t('reporte.copiar'), accion: 'reporte-copiar', cierra: false, alPulsar: async () => {
        if (!completo()) return false;
        try { await navigator.clipboard.writeText(texto()); avisoFlotante(t('reporte.copiado')); } catch { avisoFlotante(t('exportar.sin_portapapeles'), 5000); }
      } },
      { texto: t('reporte.guardar'), accion: 'reporte-guardar', principal: true, alPulsar: () => {
        if (!completo()) return false;
        descargar(new Blob([texto()], { type: 'text/markdown;charset=utf-8' }), `Reporte_NEOS_${hoy}.md`);
      } }
    ]
  });
}
