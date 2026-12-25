// Cómo reparte el trabajo cada método, y cómo se juntan los pedazos al final.

/** Por filas. Cada tarea es una tira de `alto` filas. */
export function filas(n, alto) {
  const lista = [];
  for (let f0 = 0; f0 < n; f0 += alto) lista.push({ f0, f1: f0 + alto, c0: 0, c1: n });
  return lista;
}

/** Por bloques. Parte en cuatro y repite hasta llegar a bloques de `minimo`. */
export function bloques(n, minimo, f0 = 0, c0 = 0) {
  if (n <= minimo) return [{ f0, f1: f0 + n, c0, c1: c0 + n }];
  const m = n / 2;
  return [[0, 0], [0, m], [m, 0], [m, m]].flatMap(([f, c]) => bloques(m, minimo, f0 + f, c0 + c));
}

/** Strassen. Siete productos de sumas y restas de cuartos, los mismos p1 a p7 de Scala. */
export const strassen = () => [
  { a: [[0, 0, 1]], b: [[0, 1, 1], [1, 1, -1]] },
  { a: [[0, 0, 1], [0, 1, 1]], b: [[1, 1, 1]] },
  { a: [[1, 0, 1], [1, 1, 1]], b: [[0, 0, 1]] },
  { a: [[1, 1, 1]], b: [[1, 0, 1], [0, 0, -1]] },
  { a: [[0, 0, 1], [1, 1, 1]], b: [[0, 0, 1], [1, 1, 1]] },
  { a: [[0, 1, 1], [1, 1, -1]], b: [[1, 0, 1], [1, 1, 1]] },
  { a: [[0, 0, 1], [1, 0, -1]], b: [[0, 0, 1], [0, 1, 1]] },
];

/** Los cuartos del resultado de Strassen, con los productos que los forman y su signo. */
export const CUARTOS = [
  { f: 0, c: 0, de: [[4, 1], [3, 1], [1, -1], [5, 1]] },
  { f: 0, c: 1, de: [[0, 1], [1, 1]] },
  { f: 1, c: 0, de: [[2, 1], [3, 1]] },
  { f: 1, c: 1, de: [[4, 1], [0, 1], [2, -1], [6, -1]] },
];

/** Arma el resultado con lo que entregó cada tarea. Con `salto` toma una entrada de cada tantas. */
export function juntar(lista, partes, n, salto = 1) {
  const lado = n / salto, R = new Float32Array(lado * lado);
  if (lista[0].a) {
    const m = n / 2, medio = lado / 2;
    for (const { f, c, de } of CUARTOS)
      for (let i = 0; i < medio; i++) for (let j = 0; j < medio; j++) {
        let suma = 0;
        for (const [p, signo] of de) suma += signo * partes[p][i * salto * m + j * salto];
        R[(i + f * medio) * lado + j + c * medio] = suma;
      }
    return R;
  }
  lista.forEach(({ f0, f1, c0, c1 }, p) => {
    for (let i = f0; i < f1; i += salto) for (let j = c0; j < c1; j += salto)
      R[(i / salto) * lado + j / salto] = partes[p][(i - f0) * (c1 - c0) + j - c0];
  });
  return R;
}
