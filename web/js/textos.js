export const TEXTOS = {
  es: {
    titulo: "Matrices en paralelo", filas: "Por filas", bloques: "Por bloques", strassen: "Strassen", tejer: "Tejer",
    midiendo: "Midiendo", lento: "Cámara lenta", rapido: "más rápido", igual: "casi igual",
    hilos: (n) => (n === 1 ? "1 hilo" : `${n} hilos`),
    telar: (n) => `Telar con ${n === 1 ? "un hilo" : `${n} hilos`}. La tela es el resultado de multiplicar dos matrices.`,
  },
  en: {
    titulo: "Parallel matrices", filas: "By rows", bloques: "By blocks", strassen: "Strassen", tejer: "Weave",
    midiendo: "Measuring", lento: "Slow motion", rapido: "faster", igual: "about the same",
    hilos: (n) => (n === 1 ? "1 thread" : `${n} threads`),
    telar: (n) => `Loom with ${n === 1 ? "one thread" : `${n} threads`}. The cloth is the result of multiplying two matrices.`,
  },
};

const guardado = () => { try { return localStorage.getItem("idioma"); } catch { return null; } };
export const idiomaInicial = () => (TEXTOS[guardado()] ? guardado() : navigator.language.startsWith("es") ? "es" : "en");
export const guardarIdioma = (idioma) => { try { localStorage.setItem("idioma", idioma); } catch { /* sin permiso, no pasa nada */ } };
