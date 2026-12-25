// Un hilo del navegador. Guarda las dos matrices y hace las tareas que le van llegando.
import { parte, producto } from "./multiplicar.js";

const reloj = () => performance.timeOrigin + performance.now();
let A, B, n;

onmessage = ({ data }) => {
  if (data.A) {
    ({ A, B, n } = data);
    // Una vuelta corta para que el navegador ya tenga compilado el código antes de medir.
    parte(A, B, n, { f0: 0, f1: n / 16, c0: 0, c1: n });
    return postMessage("listo");
  }
  const empieza = reloj();
  const C = data.a ? producto(A, B, n, data) : parte(A, B, n, data);
  postMessage({ id: data.id, empieza, termina: reloj(), C }, [C.buffer]);
};
