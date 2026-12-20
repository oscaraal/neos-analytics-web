// Ventanas de diálogo dentro de la página (reportar una falla, avisos que
// piden elegir). Se cierran con Escape o con su botón; no bloquean el motor.
import { el } from './util.js';
import { t } from './i18n.js';

export function abrirDialogo({ titulo, cuerpo, botones = [], clase = '' }) {
  const fondo = el('div', { class: 'dialogo-fondo' });
  const caja = el('div', { class: 'dialogo ' + clase, role: 'dialog', 'aria-modal': 'true', 'aria-label': titulo });
  const cerrar = () => { fondo.remove(); document.removeEventListener('keydown', tecla); };
  const tecla = e => { if (e.key === 'Escape') cerrar(); };
  const x = el('button', { type: 'button', class: 'dialogo-cerrar', 'aria-label': t('dialogo.cerrar'), title: t('dialogo.cerrar') }, '✕');
  x.addEventListener('click', cerrar);
  const pie = el('div', { class: 'dialogo-pie' }, ...botones.map(b => {
    const boton = el('button', { type: 'button', class: b.principal ? 'principal' : '', 'data-accion': b.accion || null }, b.texto);
    boton.addEventListener('click', async () => { const r = await b.alPulsar?.(); if (r !== false && b.cierra !== false) cerrar(); });
    return boton;
  }));
  caja.append(el('div', { class: 'dialogo-cabecera' }, el('h2', {}, titulo), x), el('div', { class: 'dialogo-cuerpo' }, cuerpo), pie);
  fondo.append(caja);
  fondo.addEventListener('mousedown', e => { if (e.target === fondo) cerrar(); });
  document.addEventListener('keydown', tecla);
  document.body.append(fondo);
  caja.querySelector('textarea, input, select')?.focus();
  return { cerrar, caja };
}
