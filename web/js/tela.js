// El dibujo de la tela es el producto. A guarda la forma de las filas y B la de las columnas.

export const CELDAS = 96;
const NEGRO = "#1b1720", COLORES = [NEGRO, "#d92f45", "#fbf4e4", "#ffb92b", "#12958b"];

/** Una onda en zigzag de 1 a 0 y otra vez a 1. */
const zigzag = (x, largo) => Math.abs(((x % largo) / largo) * 2 - 1);

/** Las dos matrices de n por n. Solo las primeras cuatro columnas de A hacen dibujo, el resto es relleno. */
export function matrices(n) {
  const A = new Float32Array(n * n), B = new Float32Array(n * n), salto = n / CELDAS;
  for (let i = 0; i < n; i++) {
    const x = Math.floor(i / salto / 2) * 2, onda = zigzag(x + 16, 64) * 2 - 1;
    for (let k = 4; k < n; k++) A[i * n + k] = 1e-4 * (((i * 7 + k) % 5) - 2);
    if (x % 48 >= 42) A[i * n + 3] = 7 + ((x % 48) - 42) / 2;
    else { A[i * n] = zigzag(x, 32); A[i * n + 1] = 1; A[i * n + 2] = onda; }
    B[i] = 1; B[n + i] = zigzag(x, 32); B[2 * n + i] = 0.55 * onda; B[3 * n + i] = 1;
  }
  return { A, B };
}

/** El color de lana de una entrada del resultado. */
export const color = (v) => (v > 5 ? (v > 7.5 && v < 8.5 ? COLORES[3] : NEGRO) : COLORES[Math.max(0, Math.floor((v + 0.6) * 4.4)) % 5]);
