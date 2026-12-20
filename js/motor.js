// Cliente del motor: arranca R (webR) en su propio hilo, carga el código del
// motor validado y le pasa peticiones en la forma del contrato 1.0.
// La interfaz nunca ve código de R: solo JSON de ida y de vuelta.
import { WebR } from '../vendor/webr/webr.js';

const VENDOR = new URL('../vendor/', import.meta.url);

export class Motor {
  constructor({ alAvanzar = () => {} } = {}) {
    this.alAvanzar = alAvanzar;
    this.webR = null;
    this.instalados = new Set();
    this.cola = Promise.resolve();
    this.manifiesto = null;
  }

  async iniciar() {
    this.alAvanzar('arranque.r');
    this.manifiesto = await (await fetch(new URL('manifiesto.json', VENDOR))).json();
    this.webR = new WebR({
      baseUrl: new URL('webr/', VENDOR).href,
      repoUrl: new URL('repo/', VENDOR).href,
      interactive: false
    });
    await this.webR.init();
    this.alAvanzar('arranque.paquetes');
    await this.asegurarPaquetes(['jsonlite']);
    this.alAvanzar('arranque.motor');
    await this.webR.FS.mkdir('/neos');
    await this.webR.FS.mkdir('/neos/R');
    await this.webR.FS.mkdir('/datos');
    const codificar = new TextEncoder();
    for (const nombre of this.manifiesto.archivosR) {
      const texto = await (await fetch(new URL(`motor/R/${nombre}`, VENDOR))).text();
      await this.webR.FS.writeFile(`/neos/R/${nombre}`, codificar.encode(texto));
    }
    // Igual que en la validación: cada archivo con sys.source, en orden.
    await this.webR.evalRVoid(
      "neos <- new.env(); for (f in sort(list.files('/neos/R', full.names = TRUE))) sys.source(f, envir = neos)");
    this.alAvanzar('arranque.listo');
  }

  // Las llamadas a R van una detrás de otra.
  enCola(tarea) {
    const siguiente = this.cola.then(tarea, tarea);
    this.cola = siguiente.catch(() => {});
    return siguiente;
  }

  async asegurarPaquetes(paquetes) {
    const faltan = paquetes.filter(p => !this.instalados.has(p));
    if (faltan.length === 0) return;
    await this.webR.installPackages(faltan, { quiet: true });
    faltan.forEach(p => this.instalados.add(p));
  }

  // Funciones de sesión del motor (cargar_datos, describir_base, vista_datos).
  sesion(funcion, argumentos = {}) {
    return this.enCola(async () => {
      const json = await this.webR.evalRString(
        'as.character(do.call(neos$sesion_json, c(list(f), jsonlite::fromJSON(a, simplifyVector = TRUE))))',
        { env: { f: funcion, a: JSON.stringify(argumentos) } });
      return JSON.parse(json);
    });
  }

  // Agrega a la base las variables nuevas de un resultado (pronósticos,
  // propensión, grupo). Van sin simplificar para que cada variable siga
  // siendo una lista con nombre, filas y valores.
  incorporar(nombreBase, variablesNuevas) {
    return this.enCola(async () => {
      const json = await this.webR.evalRString(
        'as.character(neos$sesion_json("incorporar_variables", n, jsonlite::fromJSON(v, simplifyVector = FALSE)))',
        { env: { n: nombreBase, v: JSON.stringify(variablesNuevas) } });
      return JSON.parse(json);
    });
  }

  // Rehace la base desde el archivo abierto con los pasos de datos. Van sin
  // simplificar: cada paso es una lista con sus reglas y etiquetas.
  aplicarPasos(nombreBase, pasos) {
    return this.enCola(async () => {
      const json = await this.webR.evalRString(
        'as.character(neos$sesion_json("aplicar_pasos", n, jsonlite::fromJSON(v, simplifyVector = FALSE)))',
        { env: { n: nombreBase, v: JSON.stringify(pasos) } });
      return JSON.parse(json);
    });
  }

  // La base como queda con los pasos dados, sin cambiar la de trabajo.
  baseAntes(nombreBase, pasos) {
    return this.enCola(async () => {
      const json = await this.webR.evalRString(
        'as.character(neos$sesion_json("base_antes", n, jsonlite::fromJSON(v, simplifyVector = FALSE)))',
        { env: { n: nombreBase, v: JSON.stringify(pasos) } });
      return JSON.parse(json);
    });
  }

  quitar(nombreBase, nombres) {
    return this.sesion('quitar_variables', { nombre: nombreBase, variables: nombres });
  }

  // Guarda un archivo en el disco virtual de R y lo carga como base.
  cargarArchivo(nombreBase, nombreArchivo, bytes) {
    const extension = (nombreArchivo.split('.').pop() || '').toLowerCase();
    return this.enCola(async () => {
      if (extension === 'xlsx' || extension === 'xls') await this.asegurarPaquetes(['readxl']);
      if (extension === 'sav') await this.asegurarPaquetes(['haven']);
      const ruta = `/datos/${nombreBase}.${extension}`;
      await this.webR.FS.writeFile(ruta, bytes);
      return ruta;
    }).then(ruta => this.sesion('cargar_datos', { nombre: nombreBase, ruta }));
  }

  // dueño: quién pidió el cálculo, para poder detener solo el suyo.
  ejecutar(peticion, paquetes = [], dueno = null) {
    return this.enCola(async () => {
      await this.asegurarPaquetes(paquetes);
      this.enCurso = dueno;
      try {
        // Una interrupción llega a R como condición "interrupt": se atrapa
        // para que la llamada termine y la cola siga.
        const json = await this.webR.evalRString(
          'tryCatch(as.character(neos$ejecutar_json(p)), interrupt = function(e) "{\\"estado\\":\\"interrumpido\\"}")',
          { env: { p: JSON.stringify(peticion) } });
        return JSON.parse(json);
      } finally {
        this.enCurso = null;
      }
    });
  }

  // Detiene el cálculo en curso si es de ese dueño (un bootstrap largo que
  // ya no sirve porque el usuario cambió el modelo). Solo con aislamiento
  // entre orígenes: sin él, webR no puede interrumpir.
  detenerSiEs(dueno) {
    if (dueno !== null && this.enCurso === dueno && window.crossOriginIsolated) this.webR.interrupt();
  }

  detener() {
    if (this.webR) this.webR.interrupt();
  }
}
