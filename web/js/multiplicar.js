// Las cuentas. Cada función hace una sola tarea y no sabe nada de las demás.

/** Las filas f0 a f1 y las columnas c0 a c1 del producto A por B. */
export function parte(A, B, n, { f0, f1, c0, c1 }) {
  const ancho = c1 - c0, C = new Float32Array((f1 - f0) * ancho);
  for (let i = f0; i < f1; i++) {
    const sale = (i - f0) * ancho;
    for (let k = 0; k < n; k++) {
      const a = A[i * n + k], entra = k * n + c0;
      for (let j = 0; j < ancho; j++) C[sale + j] += a * B[entra + j];
    }
  }
  return C;
}

/** Suma o resta cuartos de una matriz. Cada cuarto es [fila, columna, signo]. */
function sumar(M, n, cuartos) {
  const m = n / 2, S = new Float32Array(m * m);
  for (const [f, c, signo] of cuartos)
    for (let i = 0; i < m; i++) for (let j = 0; j < m; j++) S[i * m + j] += signo * M[(i + f * m) * n + j + c * m];
  return S;
}

/** Una de las siete multiplicaciones de Strassen. */
export function producto(A, B, n, { a, b }) {
  const m = n / 2;
  return parte(sumar(A, n, a), sumar(B, n, b), m, { f0: 0, f1: m, c0: 0, c1: m });
}
