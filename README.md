# NEOS Analytics 1.0.1, versión web

Sitio armado de NEOS Analytics, el programa de análisis estadístico para marketing del Dr. Óscar Anaya López (UDLAP). R corre dentro del navegador con webR; nada sale de la computadora del usuario.

Se publica en https://oscaraal.github.io/neos-analytics-web/

El código fuente vive en el repositorio privado `neos-analytics`; este repositorio solo contiene el sitio armado con `interfaz/herramientas/armar_web.mjs`. Solo trae las bases de ejemplo de la carpeta `ejemplos/` (simuladas, sin datos personales).

`coi-serviceworker.js` (MIT, Guido Zuidhof) agrega las cabeceras de aislamiento que webR necesita para poder detener cálculos; véase `LICENSE.coi-serviceworker`.
