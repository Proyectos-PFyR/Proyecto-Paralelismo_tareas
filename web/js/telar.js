// Dibuja un telar. La tela terminada se pinta aparte y las navetas la van destapando.
import { CUARTOS } from "./tareas.js";
import { CELDAS, color } from "./tela.js";

export const LANAS = ["#e23a4e", "#ffc02e", "#18a99c", "#ff8a3c", "#f59ac0", "#8fd14f", "#7fc8ff", "#fbf4e4"];

/** Las celdas que teje una tarea, en orden. Una fila va y la siguiente vuelve. */
export function recorrido(tarea, id, n) {
  const salto = n / CELDAS, medio = CELDAS / 2, celdas = [];
  const pasar = (f0, f1, c0, c1, sirve) => {
    for (let i = f0; i < f1; i++) for (let k = 0; k < c1 - c0; k++) {
      const ida = (i - f0) % 2 === 0, j = ida ? c0 + k : c1 - 1 - k;
      if (!sirve || sirve(i, j)) celdas.push([i, j, ida]);
    }
  };
  if (!tarea.a) pasar(tarea.f0 / salto, tarea.f1 / salto, tarea.c0 / salto, tarea.c1 / salto);
  // En Strassen varios productos forman el mismo cuarto, y cada uno teje unas celdas salteadas.
  else for (const { f, c, de } of CUARTOS) {
    const cual = de.findIndex(([p]) => p === id);
    if (cual >= 0) pasar(f * medio, (f + 1) * medio, c * medio, (c + 1) * medio, (i, j) => (i * 3 + j * 5 + (i >> 1)) % de.length === cual);
  }
  return celdas;
}

export class Telar {
  constructor(lienzo) {
    this.lienzo = lienzo;
    this.g = lienzo.getContext("2d");
    this.tejida = document.createElement("canvas");
    this.entera = document.createElement("canvas");
    this.vaciar();
  }

  vaciar() { this.valores = null; this.hechas = []; this.medir(); this.pintar(0); }

  poner(valores, hechas) { this.valores = valores; this.hechas = hechas; this.medir(); }

  /** Ajusta los lienzos al tamaño de la pantalla y pinta la tela terminada. */
  medir() {
    const lado = Math.max(CELDAS, Math.round(this.lienzo.clientWidth * devicePixelRatio)), u = (this.u = lado / CELDAS);
    for (const c of [this.lienzo, this.tejida, this.entera]) c.width = c.height = lado;
    for (const h of this.hechas) h.van = 0;
    if (!this.valores) return;
    const g = this.entera.getContext("2d");
    for (let i = 0; i < CELDAS; i++) for (let j = 0; j < CELDAS; j++) {
      g.fillStyle = color(this.valores[i * CELDAS + j]);
      g.fillRect(j * u, i * u, u + 1, u + 1);
      const cruza = (i + j) % 2;
      g.fillStyle = cruza ? "rgb(0 0 0 / .2)" : "rgb(255 255 255 / .17)";
      if (cruza) g.fillRect(j * u, (i + 0.72) * u, u, u * 0.28);
      else g.fillRect(j * u, i * u, u * 0.3, u);
    }
  }

  /** La tela como va en el milisegundo t. */
  pintar(t) {
    const { g, u, tejida } = this, lado = tejida.width, destapa = tejida.getContext("2d"), navetas = [];
    for (const h of this.hechas) {
      if (t < h.empieza) continue;
      const parte = Math.min(1, (t - h.empieza) / (h.termina - h.empieza)), hasta = Math.floor(parte * h.celdas.length);
      for (; h.van < hasta; h.van++) {
        const [i, j] = h.celdas[h.van], x = Math.floor(j * u), y = Math.floor(i * u), w = Math.ceil((j + 1) * u) - x, a = Math.ceil((i + 1) * u) - y;
        destapa.drawImage(this.entera, x, y, w, a, x, y, w, a);
      }
      if (parte < 1) navetas.push([h.celdas[Math.min(hasta, h.celdas.length - 1)], h.quien]);
    }
    g.clearRect(0, 0, lado, lado);
    g.fillStyle = "#fbf4e4";
    for (let j = 0; j < CELDAS; j++) g.fillRect((j + 0.3) * u, 0, u * 0.4, lado);
    g.drawImage(tejida, 0, 0);
    for (const [celda, quien] of navetas) this.naveta(celda, LANAS[quien]);
  }

  naveta([i, j], lana) {
    const { g } = this, u = Math.max(this.u, 3.6 * devicePixelRatio), w = u * 6.4, a = u * 1.55;
    g.save();
    g.translate((j + 0.5) * this.u, (i + 0.5) * this.u);
    g.lineJoin = "round"; g.strokeStyle = "#1b1720"; g.lineWidth = u * 0.6;
    g.beginPath();
    for (const [x, y] of [[-w, 0], [-w * 0.55, -a], [w * 0.55, -a], [w, 0], [w * 0.55, a], [-w * 0.55, a]]) g.lineTo(x, y);
    g.closePath();
    g.fillStyle = "#ecc48a"; g.fill(); g.stroke();
    g.fillStyle = lana; g.lineWidth = u * 0.42;
    g.fillRect(-w * 0.42, -a * 0.55, w * 0.84, a * 1.1); g.strokeRect(-w * 0.42, -a * 0.55, w * 0.84, a * 1.1);
    g.restore();
  }
}
