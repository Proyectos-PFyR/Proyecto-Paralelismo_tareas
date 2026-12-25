<h1><img src="web/nombre.svg" alt="Matrices en paralelo" width="420"></h1>

Tres formas de multiplicar matrices en Scala, cada una en versión normal y en versión paralela. Es un trabajo de la Universidad del Valle, de 2023.

## Página

Se puede ver en https://proyecto-paralelismotareas.vercel.app

En `web/` hay dos telares que multiplican las mismas dos matrices de 960 por 960. El de la izquierda usa un hilo y el de la derecha hasta ocho. Cada celda del resultado sale de cruzar una fila con una columna, así que el resultado se dibuja como una tela.

![Los dos telares, el de ocho hilos ya terminó](docs/telares.jpg)

Primero se hace la multiplicación completa y se anota cuándo empezó y terminó cada tarea. Después se repite en cámara lenta con esos tiempos. Los milisegundos son los de ese computador y ese navegador.

```bash
cd web
npm start
```

Queda en http://localhost:3175 y solo necesita Node. Las pruebas revisan que los tres métodos den el mismo resultado.

```bash
npm test
```

La página está escrita en JavaScript con Web Workers. Reparte igual que el código de Scala, pero en pedazos más grandes, porque mandar una tarea a otro hilo del navegador cuesta más.

| Método | En Scala | En la página |
|---|---|---|
| Por filas | Parte las filas a la mitad hasta quedar con una | 48 tiras de 20 filas |
| Por bloques | Parte en cuatro hasta bloques de 8 por 8 | 64 bloques de 120 por 120 |
| Strassen | Siete productos en cada nivel, hasta matrices de 1 por 1 | Siete productos en un solo nivel |

## Código en Scala

| Archivo | Qué tiene |
|---|---|
| `src/main/scala/Matrices` | Los tres métodos, normales y paralelos |
| `src/main/scala/common` | Las funciones `task` y `parallel` |
| `src/main/scala/Benchmark` | La comparación de tiempos con ScalaMeter |
| `src/test/scala/Pruebas.sc` | Las mediciones, desde 2 hasta 1024 filas |

## Autores

- Samuel Galindo, [SakyJoestar](https://github.com/SakyJoestar). La versión por filas y Strassen.
- Nicolás Herrera, [Herreran903](https://github.com/Herreran903). La versión por bloques y el arreglo de Strassen en paralelo.
