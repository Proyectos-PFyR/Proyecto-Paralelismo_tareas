import assert from "node:assert/strict";
import test from "node:test";
import { parte, producto } from "../js/multiplicar.js";
import { bloques, filas, juntar, strassen } from "../js/tareas.js";
import { CELDAS, matrices } from "../js/tela.js";
import { recorrido } from "../js/telar.js";

const hacer = (A, B, n, lista) => lista.map((t) => (t.a ? producto(A, B, n, t) : parte(A, B, n, t)));
const metodos = (n, alto, minimo) => ({ filas: filas(n, alto), bloques: bloques(n, minimo), strassen: strassen() });

test("los tres métodos dan el producto fila por columna", () => {
  // Enteros de 0 a 9 como los de matrizAlAzar en Scala, para comparar sin redondeos.
  const n = 32;
  let semilla = 7;
  const azar = () => (semilla = (semilla * 1103515245 + 12345) % 2147483648) % 10;
  const A = Float32Array.from({ length: n * n }, azar), B = Float32Array.from({ length: n * n }, azar);
  const espera = new Float32Array(n * n);
  for (let i = 0; i < n; i++) for (let j = 0; j < n; j++) for (let k = 0; k < n; k++) espera[i * n + j] += A[i * n + k] * B[k * n + j];
  for (const [nombre, lista] of Object.entries(metodos(n, 4, 8))) assert.deepEqual(juntar(lista, hacer(A, B, n, lista), n), espera, nombre);
});

test("la tela sale igual con los tres métodos", () => {
  const n = 192, { A, B } = matrices(n);
  const telas = Object.values(metodos(n, 4, 24)).map((lista) => juntar(lista, hacer(A, B, n, lista), n, n / CELDAS));
  for (const tela of telas.slice(1)) tela.forEach((v, i) => assert.ok(Math.abs(v - telas[0][i]) < 1e-3));
});

test("cada celda de la tela se teje una sola vez", () => {
  for (const [nombre, lista] of Object.entries(metodos(960, 20, 120))) {
    const pasadas = new Uint8Array(CELDAS * CELDAS);
    lista.forEach((tarea, id) => recorrido(tarea, id, 960).forEach(([i, j]) => pasadas[i * CELDAS + j]++));
    assert.ok(pasadas.every((p) => p === 1), nombre);
  }
});

test("el reparto tiene las tareas que dice el README", () => {
  const { filas: f, bloques: b, strassen: s } = metodos(960, 20, 120);
  assert.deepEqual([f.length, b.length, s.length], [48, 64, 7]);
});
