// Reparte una lista de tareas entre varios hilos y anota cuándo empezó y terminó cada una.

export class Cuadrilla {
  constructor(cuantos, A, B, n) {
    this.hilos = Array.from({ length: cuantos }, () => new Worker(new URL("./obrero.js", import.meta.url), { type: "module" }));
    this.turno = Promise.all(this.hilos.map((hilo) => new Promise((listo) => {
      hilo.onmessage = listo;
      hilo.postMessage({ A, B, n });
    })));
  }

  /** Espera a que termine lo anterior, porque dos medidas a la vez se dañan entre ellas. */
  correr(lista, cuantos) {
    return (this.turno = this.turno.then(() => this.#repartir(lista, cuantos)));
  }

  #repartir(lista, cuantos) {
    return new Promise((listo) => {
      const hechas = [], partes = [];
      let sigue = 0;
      const dar = (hilo) => sigue < lista.length && hilo.postMessage({ id: sigue, ...lista[sigue++] });
      this.hilos.slice(0, cuantos).forEach((hilo, quien) => {
        hilo.onmessage = ({ data: { id, empieza, termina, C } }) => {
          partes[id] = C;
          hechas.push({ id, quien, empieza, termina });
          if (hechas.length < lista.length) return dar(hilo);
          const cero = Math.min(...hechas.map((h) => h.empieza));
          for (const h of hechas) { h.empieza -= cero; h.termina -= cero; }
          listo({ hechas, partes, total: Math.max(...hechas.map((h) => h.termina)) });
        };
        dar(hilo);
      });
    });
  }
}
