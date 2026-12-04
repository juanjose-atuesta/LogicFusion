# LogicFusion - Intérprete en Racket

**Materia:** Fundamentos de Interpretación y Compilación de Lenguajes de Programación - 01  
**Profesor:** Robinson Duque, Ph.D  
**Institución:** Universidad del Valle (Cali-Colombia) - Facultad de Ingeniería, Escuela de Ingeniería de Sistemas y Computación.

## Integrantes y Roles

| Integrante                         | Rol / Módulo                                                     |
| :--------------------------------- | :--------------------------------------------------------------- |
| **William Rooselbelt May Barreto** | I1 - Núcleo (Léxico, gramática base, ambientes, tipos)           |
| **Miguel Angel Martinez Eraso**    | I2 - Procedimientos y Control (clausuras, LOCALS, ciclos)        |
| **Juan Jose Atuesta Flor**         | I3 - Estructuras de Datos (listas, vectores, diccionarios)       |
| **Camilo Vivas Correa**            | I4 - SAT, Primitivas Básicas y QA (solver FNC, operadores, repo) |

## Descripción del Proyecto

**LogicFusion** es un lenguaje de programación que combina características de los paradigmas funcional e imperativo, con soporte para lógica booleana. El intérprete está construido en `#lang eopl` (DrRacket) usando la librería SLLGEN y se encuentra unificado en un solo archivo (`src/interpretador.rkt`) para facilitar la evaluación mutua de los módulos.

## Decisiones de Diseño

Durante el desarrollo se acordaron las siguientes adaptaciones para cumplir con SLLGEN y las restricciones del lenguaje:

1. **Asignación:** Se escribe `set a -> 9` en lugar de `a -> 9`, ya que SLLGEN es LL(1) y de otra forma chocaría con la lectura de un identificador.
2. **Tipos numéricos:** Se decidió que `float` acepte enteros (ej. `float a = 20;`), y `int` sea estricto con decimales (no acepta `3.0`).
3. **Retorno de SAT:** Aunque el enunciado menciona que `solve` retorna `void`, se siguió el ejemplo literal del PDF, retornando símbolos: `(satisfactible (True False True ...))` o `(insatisfactible ())`.
4. **Estructuras:** La instancia SAT es un `define-datatype` propio y no una cadena de texto, cumpliendo con los requisitos de validación de tipos.
5. **Módulo:** La primitiva `mod` representa la primitiva `%`, porque `%` es el comentario en el léxico.

## ¿Cómo ejecutar?

1. Abrir el archivo `src/interpretador.rkt` en DrRacket (versión 8.0 o superior).
2. Hacer clic en **Run**.
3. El archivo incluye al final una batería de pruebas automáticas (RackUnit manual) que imprimirá `OK` por consola por cada test superado.
4. Para ejecutar código manualmente, usar en la consola: `(eval-program (scan&parse "TU_CODIGO_AQUI"))` o usar el intérprete interactivo `-->`.

## Ejemplos `scan&parse` por producción

A continuación, ejemplos de cómo se crean las estructuras del lenguaje usando `scan&parse`.

### 1. Variables, Constantes y Tipos

```racket
(scan&parse "GLOBALS { int a = 10; const float pi = 3.1415; string nombre = \"Juan\"; } PROGRAM { proc main() { return a; } }")

(scan&parse "GLOBALS { proc fact = lambda(int n) { if (==(n, 0)) { return 1; } else { return *(n, call fact(-(n, 1))); } }; } PROGRAM { proc main() { return call fact(5); } }")

(scan&parse "GLOBALS { list<int> nums = make-list(10, make-list(20, empty)); } PROGRAM { proc main() { return head(nums); } }")

(scan&parse "GLOBALS { vector<int> v = [1, 2, 3]; } PROGRAM { proc main() { return BLOCK { set-vector(v, 1, 99); ref-vector(v, 1); }; } }")

(scan&parse "GLOBALS { dict<string, int> edades = {\"Juan\": 25, \"Ana\": 30}; } PROGRAM { proc main() { return ref-dict(edades, \"Juan\"); } }")

(scan&parse "GLOBALS { sat x = FNC 4 ((1 or -2 or 3 or 4) and (-2 or 3) and (-1 or -2 or -3) and (3 or 4) and (2)); } PROGRAM { proc main() { return solve(x); } }")
```
