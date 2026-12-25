// La página. Mide la multiplicación de verdad y después la repite en cámara lenta en los dos telares.
import { Cuadrilla } from "./cuadrilla.js";
import { bloques, filas, juntar, strassen } from "./tareas.js";
import { CELDAS, matrices } from "./tela.js";
import { LANAS, recorrido, Telar } from "./telar.js";
import { guardarIdioma, idiomaInicial, TEXTOS } from "./textos.js";

const N = 960, DURA = 6500;
const METODOS = { filas: () => filas(N, 20), bloques: () => bloques(N, 120), strassen };
const uno = (s) => document.querySelector(s), todos = (s) => [...document.querySelectorAll(s)];
const tope = Math.max(2, Math.min(LANAS.length, navigator.hardwareConcurrency || 4));
const { A, B } = matrices(N);
const cuadrilla = new Cuadrilla(tope, A, B, N);
const telares = todos("canvas").map((c) => new Telar(c));
const rotulos = todos(".viga span"), relojes = todos(".viga b"), [veces, dice] = uno(".veces").children;

let idioma = idiomaInicial(), modo = "filas", hilos = tope, vez = 0, estado = "", razon = 0, tiempos = {}, final = 0;

function escribir() {
  const t = TEXTOS[idioma];
  document.documentElement.lang = idioma;
  document.title = uno("h1 img").alt = t.titulo;
  todos("[data-t]").forEach((e) => (e.textContent = t[e.dataset.t]));
  todos("[data-idioma]").forEach((b) => b.setAttribute("aria-pressed", b.dataset.idioma === idioma));
  todos("[data-modo]").forEach((b) => {
    b.setAttribute("aria-pressed", b.dataset.modo === modo);
    b.querySelector("small").textContent = tiempos[b.dataset.modo] ? `${tiempos[b.dataset.modo]} ms` : "";
  });
  todos(".carretes button").forEach((b, i) => {
    b.classList.toggle("puesto", i < hilos);
    b.setAttribute("aria-label", t.hilos(i + 1));
    b.setAttribute("aria-pressed", i + 1 === hilos);
  });
  [1, hilos].forEach((n, i) => { rotulos[i].textContent = t.hilos(n); telares[i].lienzo.setAttribute("aria-label", t.telar(n)); });
  veces.textContent = estado === "listo" ? `${razon.toFixed(1)}×` : "";
  dice.textContent = estado === "listo" ? (razon >= 1.05 ? t.rapido : t.igual) : (t[estado] ?? "");
}
const pasarA = (nuevo) => { estado = nuevo; escribir(); };

async function tejer() {
  const esta = ++vez, metodo = modo, cuantos = hilos, lista = METODOS[metodo]();
  final = 0;
  uno("#tejer").classList.add("hundido");
  telares.forEach((t) => t.vaciar());
  relojes.forEach((r) => (r.textContent = ""));
  pasarA("midiendo");
  const medidas = [];
  for (const n of [1, cuantos]) {
    // Un respiro para que la pantalla alcance a pintarse antes de ocupar el procesador.
    await new Promise((sigue) => setTimeout(sigue, 60));
    if (esta !== vez) return;
    medidas.push(await cuadrilla.correr(lista, n));
    if (esta !== vez) return;
  }
  const recorridos = lista.map((tarea, id) => recorrido(tarea, id, N));
  medidas.forEach((m, i) => {
    m.hechas.forEach((h) => (h.celdas = recorridos[h.id]));
    telares[i].poner(juntar(lista, m.partes, N, N / CELDAS), m.hechas);
  });
  const [sola, junta] = medidas.map((m) => m.total), largo = Math.max(sola, junta);
  uno("#tejer").classList.remove("hundido");
  pasarA("lento");
  const freno = matchMedia("(prefers-reduced-motion: reduce)").matches ? 1 / largo : DURA / largo, arranca = performance.now();
  (function cuadro() {
    if (esta !== vez) return;
    const t = (performance.now() - arranca) / freno;
    [sola, junta].forEach((total, i) => { telares[i].pintar(t); relojes[i].textContent = `${Math.round(Math.min(t, total))} ms`; });
    if (t >= junta && estado !== "listo") {
      razon = sola / junta;
      tiempos[metodo] = Math.round(junta);
      pasarA("listo");
    }
    if (t < largo) requestAnimationFrame(cuadro);
    else final = largo;
  })();
}

uno(".carretes").innerHTML = LANAS.slice(0, tope).map((lana) => `<button><svg viewBox="0 0 34 42" stroke="#1b1720" stroke-width="4" stroke-linejoin="round"><path class="lana" fill="${lana}" d="M7 9h20v24H7z"/><path class="vuelta" d="M9 16l16 4M9 23l16 4" stroke-width="2.4" opacity=".45"/><path d="M2 3h30v7H2zM2 32h30v7H2z" fill="#ecc48a"/></svg></button>`).join("");
todos(".carretes button").forEach((b, i) => (b.onclick = () => { if (hilos !== i + 1) tiempos = {}; hilos = i + 1; tejer(); }));
todos("[data-modo]").forEach((b) => (b.onclick = () => { modo = b.dataset.modo; tejer(); }));
todos("[data-idioma]").forEach((b) => (b.onclick = () => { idioma = b.dataset.idioma; guardarIdioma(idioma); escribir(); }));
uno("#tejer").onclick = tejer;
new ResizeObserver(() => telares.forEach((t) => { t.medir(); t.pintar(final); })).observe(uno("main"));
tejer();
