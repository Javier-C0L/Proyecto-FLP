# LogicFusion

Interpretador del lenguaje **LogicFusion**, proyecto final de Fundamentos de Lenguajes de Programación (Universidad del Valle).

LogicFusion combina los paradigmas funcional e imperativo y añade instancias del problema de satisfacibilidad booleana (SAT) en forma normal conjuntiva (FNC). El interpretador está escrito en Racket con `#lang eopl` y la librería **SLLGEN**.

**Docente:** Robinson Duque, Ph.D.

## Integrantes

| Nombre | Código |
| Javier Castrillon | 2510139 - 3743 |
| Jhonnier Andres Becerra Ballesteros | 1940989 - 3743|
| María Fernanda González Ramírez | 2477325 - 3743|
| luis yair valencia rivas | 2313027 - 3743|

## Archivo principal

- `v5.rkt`: especificación léxica, gramática, ambientes, evaluación y pruebas.

## Requisitos

- [DrRacket](https://racket-lang.org/)
- Paquete `eopl` (incluye SLLGEN)

En DrRacket: **File → Install Package…** y escribe `eopl`.
O desde la terminal:

```bash
raco pkg install eopl
```

## Cómo ejecutarlo

1. Abre `v5.rkt` en DrRacket.
2. Pulsa **Run**.
3. En la ventana de interacciones:

```racket
(execute-logicfusion prueba-flujo)
(execute-logicfusion prueba-sat)
(execute-logicfusion prueba-sat-insat)
```

`execute-logicfusion` recibe el código fuente como string, lo analiza con `scan&parse` y ejecuta el procedimiento `main`.

Para ver solo el árbol sintáctico:

```racket
(scan&parse prueba-jav-1)
(just-scan prueba-jav-1)
```

El programa debe definir `proc main`. Su valor de retorno es el resultado de la ejecución.

## Estructura de un programa

Todo programa tiene dos bloques:

- **GLOBALS:** variables, constantes y procedimientos visibles en todo el programa.
- **PROGRAM:** procedimientos del programa, entre ellos `main`.

```logicfusion
GLOBALS {
  int a = 10;
  proc square = lambda (int x) { return (x * x) };
}
PROGRAM {
  proc main () {
    return square(a)
  }
}
```

Los comentarios van desde `%` hasta el final de la línea.

Los identificadores empiezan por una letra y pueden incluir letras, dígitos, `_` y `?`.

## Tipos

| Tipo | Ejemplo | Notas |
| --- | --- | --- |
| `int` | `int a = 10;` | Entero |
| `float` | `float pi = 3.1415;` | También acepta enteros |
| `string` | `string nombre = "LogicFusion";` | Comillas dobles |
| `bool` | `bool activo = True;` | `True` o `False` |
| `void` | `void x = 5;` | Sin chequeo de tipo; el valor puede cambiar de tipo |
| `sat` | `sat x = FNC 2 ( (1) and (-2) );` | Instancia SAT |
| `list<T>` | `list<int> nums = make-list(1, 2, 3);` | Inmutable |
| `vector<T>` | `vector<int> v = [1, 2, 3];` | Mutable |
| `dict<T, U>` | `dict<string, int> d = {"Ana" : 30};` | Claves únicas; valores mutables |
| `function` | `function doble = lambda (int z) { return (z * 2) };` | Procedimiento como valor |

`const` marca un enlace inmutable. Asignarle un valor produce un error.

```logicfusion
const int maximo = 100;
```

Al declarar una variable o constante se comprueba que el valor inicial coincida con el tipo. Lo mismo ocurre en cada asignación `->`. `void` no se valida. Una constante no se puede modificar.

## Operadores y asignación

Las operaciones aritméticas y relacionales van **entre paréntesis**.

```logicfusion
(x + 1)
(base * height)
(a / 2)
(n == 0)
(n != 1)
(i < 4)
(i <= num)
(i > 0)
(i >= 1)
```

`+`, `-`, `*` y `/` operan sobre `int` y `float`. La división por cero es un error. Las comparaciones relacionales devuelven `bool`.

La asignación usa `->` y no lleva paréntesis:

```logicfusion
a -> 9;
area -> (base * height);
```

## Secuencias, alcance y control

`BLOCK` evalúa expresiones en orden y devuelve la última. Lleva al menos una expresión. El `;` separa expresiones; la última no lleva `;`.

```logicfusion
BLOCK {
  print("Bienvenidos a LogicFusion");
  square(a)
}
```

`LOCALS` abre un ambiente nuevo. Exige al menos una declaración local. El cuerpo devuelve la última expresión.

```logicfusion
LOCALS {
  int area = 0;
  float b = base;
} {
  area -> (b * 2);
  area
}
```

La búsqueda de una variable empieza en el `LOCALS` más interno, sigue por los ambientes padres y termina en `GLOBALS`. Si no aparece, el programa falla con variable no declarada.

Los parámetros se pasan **por valor**. Los procedimientos de `PROGRAM` pueden llamarse entre sí y llamarse a sí mismos: primero se reservan todos los nombres y después se llenan las clausuras.

```logicfusion
proc factorial (int x) {
  return if ((x == 0)) { 1 } else { (x * factorial((x - 1))) }
}
```

En `if`, `while` y `for`, la condición es verdadera si no es cero. `False` cuenta como 0 y `True` como 1. Un valor que no es número ni booleano se trata como verdadero.

```logicfusion
if ((edad >= 18)) {
  "Mayor de edad"
} else {
  "Menor de edad"
}

while ((contador < 5)) {
  print("Iteracion", contador);
  contador -> (contador + 1)
}

for (i -> 1 ; (i <= 5) ; i -> (i + 1)) {
  resultado -> (resultado * i)
}
```

`while` y `for` devuelven `void` cuando la condición es falsa. `for` ejecuta la inicialización una vez, evalúa la condición, ejecuta el cuerpo y luego la actualización.

`switch` compara el discriminante con cada `case` y ejecuta el primero que coincida. `default` es obligatorio.

```logicfusion
switch (color) {
  case "rojo" : "Detente"
  case "verde" : "Sigue"
  default : "Color desconocido"
}
```

## Listas

Inmutables. `make-list`, `tail` y `append` construyen listas nuevas. Los índices empiezan en 0.

| Primitiva | Uso |
| --- | --- |
| `empty` | Lista vacía |
| `empty?(lst)` | `True` si está vacía |
| `make-list(e1, e2, ...)` | Crea una lista con esos elementos |
| `list?(x)` | `True` si `x` es una lista |
| `head(lst)` | Primer elemento. Error si está vacía |
| `tail(lst)` | Lista sin el primero. Error si está vacía |
| `append(a, b)` | Nueva lista con los elementos de ambas |
| `ref-list(lst, pos)` | Elemento en `pos`. Error si está fuera de rango |
| `length(lst)` | Cantidad de elementos. También acepta vectores |

```logicfusion
list<int> l = make-list(10, 20, 30);
list<int> vacia = empty;
head(l);          % 10
tail(l);          % (20 30)
ref-list(l, 1);   % 20
length(l);        % 3
```

## Vectores

Mutables. El literal usa corchetes. `make-vector` recibe el tamaño y el valor inicial de cada posición.

| Primitiva | Uso |
| --- | --- |
| `[e1, e2, ...]` | Literal |
| `make-vector(n, valor)` | Vector de tamaño `n` lleno con `valor` |
| `vector?(x)` | Predicado |
| `ref-vector(v, pos)` | Lee la posición |
| `set-vector(v, pos, valor)` | Escribe la posición |
| `append-vector(v, valor)` | Agrega al final |
| `delete-val-vector(v, pos)` | Elimina y corre a la izquierda |
| `insert-val-vector(v, valor, pos)` | Inserta y corre a la derecha |
| `length(v)` | Tamaño actual |

El valor nuevo debe coincidir con el tipo del vector, salvo que el vector sea `void`.

```logicfusion
vector<int> v = [10, 20, 30];
set-vector(v, 1, 50);
append-vector(v, 40);
delete-val-vector(v, 0);
insert-val-vector(v, 99, 1);
```

## Diccionarios

Las claves son únicas. `set-dict` solo cambia una clave que ya existe. `append-dict` solo agrega una clave nueva.

| Primitiva | Uso |
| --- | --- |
| `{k1 : v1, k2 : v2}` | Literal |
| `make-dict(k : v, ...)` | Construye un diccionario |
| `dict?(x)` | Predicado |
| `ref-dict(d, clave)` | Valor de la clave. Error si no existe |
| `set-dict(d, clave, valor)` | Actualiza una clave existente |
| `append-dict(d, clave, valor)` | Inserta una clave nueva |
| `keys-dict(d)` | Lista de claves |
| `values-dict(d)` | Lista de valores, en el mismo orden |

```logicfusion
dict<string, int> edades = {"Juan" : 25, "Ana" : 30};
ref-dict(edades, "Ana");
set-dict(edades, "Ana", 31);
append-dict(edades, "Luis", 20);
keys-dict(edades);
values-dict(edades);
```

## Cadenas

```logicfusion
longitud("Hola");                 % 4
concatenar("Hola", " Mundo");     % "Hola Mundo"
```

## SAT

Una instancia SAT es un valor del lenguaje. `FNC n` declara `n` variables booleanas, numeradas de 1 a `n`. Un entero positivo es la variable; el negativo es su negación. Las cláusulas se unen con `and` y los literales de una cláusula con `or`.

```logicfusion
GLOBALS {
  sat x = FNC 4 (
    (1 or -2 or 3 or 4) and
    (-2 or 3) and
    (-1 or -2 or -3) and
    (3 or 4) and
    (2)
  );
}
PROGRAM {
  proc main () { return solve(x) }
}
```

`solve` explora las `2^n` asignaciones y se detiene en la primera que hace verdaderas todas las cláusulas. Imprime el resultado y devuelve `void`. No modifica variables, listas, vectores ni diccionarios del programa.

- Satisfactible: `(satisfactible (False True True True))`
- Insatisfactible: `(insatisfactible ())`

La posición 0 de la lista corresponde a la variable 1. Si el argumento no es una instancia SAT, `solve` lanza un error. También es error un `n` que no sea entero positivo, una cláusula vacía o un literal `0` o fuera del rango `1..n`.

## Salida

`print` muestra sus argumentos separados por espacio, escribe un salto de línea y devuelve el último valor. Sin argumentos devuelve `void`.

```logicfusion
print("Cuenta:", count);
```

## Pruebas incluidas en `v5.rkt`

| Nombre | Qué cubre |
| --- | --- |
| `prueba-jav-1` | Globales, constantes, `proc` y llamada |
| `prueba-flujo` | Recursión, `BLOCK`, `LOCALS`, `if`, `while`, `for`, `switch`, paso por valor |
| `prueba_yair` | Listas, vectores y diccionarios literales |
| `prueba_yair_listas` | `head`, `tail`, `append`, `ref-list`, `length`, `empty?`, `list?` |
| `prueba_yair_vectores` | `set`, `append`, `delete`, `insert`, `ref`, `make-vector` |
| `prueba_yair_dicts` | `ref`, `set`, `append`, `keys`, `values` |
| `prueba-strings` | `longitud` y `concatenar` |
| `prueba-sat` | Instancia satisfactible del enunciado |
| `prueba-sat-insat` | Instancia insatisfactible `(x ∨ y) ∧ ¬x ∧ ¬y` |
| `error_yair_1` … `error_yair_6` | Errores de tipo, índice, lista vacía y clave repetida |

```racket
(execute-logicfusion prueba_yair_listas)
(execute-logicfusion prueba_yair_vectores)
(execute-logicfusion prueba_yair_dicts)
(execute-logicfusion prueba-strings)
(execute-logicfusion error_yair_1)   % debe fallar: tipos mezclados en la lista
```

## Ejemplos de `scan&parse`

Cada producción se puede comprobar con una cadena mínima:

```racket
(scan&parse
  "GLOBALS { int a = 10; } PROGRAM { proc main () { return a } }")

(scan&parse
  "GLOBALS { const float pi = 3.1415; } PROGRAM { proc main () { return pi } }")

(scan&parse
  "GLOBALS { bool b = True; } PROGRAM { proc main () { return b } }")

(scan&parse
  "GLOBALS { string s = \"FLP\"; } PROGRAM { proc main () { return longitud(s) } }")

(scan&parse
  "GLOBALS { void x = 5; } PROGRAM { proc main () { return BLOCK { x -> \"ahora\"; x } } }")

(scan&parse
  "GLOBALS { proc cuadrado = lambda (int x) { return (x * x) }; }
   PROGRAM { proc main () { return cuadrado(4) } }")

(scan&parse
  "GLOBALS { int a = 1; }
   PROGRAM { proc main () { return BLOCK { a -> (a + 2); a } } }")

(scan&parse
  "GLOBALS { list<int> xs = make-list(1, 2); }
   PROGRAM { proc main () { return head(xs) } }")

(scan&parse
  "GLOBALS { vector<int> v = [1, 2]; }
   PROGRAM { proc main () { return append-vector(v, 3) } }")

(scan&parse
  "GLOBALS { dict<string, int> d = {\"a\" : 1}; }
   PROGRAM { proc main () { return ref-dict(d, \"a\") } }")

(scan&parse
  "GLOBALS { int n = 1; }
   PROGRAM {
     proc factorial (int x) {
       return if ((x == 0)) { 1 } else { (x * factorial((x - 1))) }
     }
     proc main () { return factorial(n) }
   }")

(scan&parse
  "GLOBALS { sat x = FNC 2 ( (1 or 2) and (-1) ); }
   PROGRAM { proc main () { return solve(x) } }")
```
