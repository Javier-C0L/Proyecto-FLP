#lang eopl

;; =============================================================================
;; Parte 1 – Javier.
;; Parte corregida y ajustada.
;; =============================================================================

;; 1. Especificación léxica.

(define scanner-spec-logicfusion
  '(
    (white-sp (whitespace) skip)
    (comment ("%" (arbno (not #\newline))) skip)

    (identifier (letter (arbno (or letter digit "_" "?"))) symbol)

    (entero (digit (arbno digit)) number)
    (entero ("-" digit (arbno digit)) number)

    (flotante (digit (arbno digit) "." digit (arbno digit)) number)
    (flotante ("-" digit (arbno digit) "." digit (arbno digit)) number)

    (cadena (#\" (arbno (not #\")) #\") string)
  )
)

;; =============================================================================
;; 2. Especificación gramatical.

(define grammar-spec-logicfusion ;; Programa principal.
  '(
    (program
      ("GLOBALS" "{" (arbno global-decl) "}" "PROGRAM" "{" (arbno proc-decl) "}")
      un-programa)

    ;; Especificación de tipos de variable (no tocar).

    (type-spec ("int") int-type)
    (type-spec ("float") float-type)
    (type-spec ("string") string-type)
    (type-spec ("bool") bool-type)
    (type-spec ("void") void-type)
    (type-spec ("sat") sat-type)
    (type-spec ("list" "<" type-spec ">") list-type)
    (type-spec ("vector" "<" type-spec ">") vector-type)
    (type-spec ("dict" "<" type-spec "," type-spec ">") dict-type)
    (type-spec ("function") proc-type)

    ;; Parámetros tipados.

    (param-decl
      (type-spec identifier)
      un-param-decl)

    ;; Declaraciones globales.

    (global-decl
      (type-spec identifier "=" expression ";")
      var-global-decl)

    (global-decl
      ("const" type-spec identifier "=" expression ";")
      const-global-decl)

    (global-decl
      ("proc" identifier "=" "lambda" "(" (separated-list param-decl ",") ")" "{" "return" expression "}" ";")
      proc-global-decl)

    ;; Declaraciones de procedimientos

    (proc-decl
      ("proc" identifier "(" (separated-list param-decl ",") ")" "{" "return" expression "}")
      proc-header-decl)

    ;; =========================================================================
    ;; Expresiones separadas por tipo, mantener el orden para mejor lectura.
    ;; (No tocar a menos de que sea absolutamente necesario (🙏).

    ;; Literales

    (expression (entero) entero-lit)
    (expression (flotante) flotante-lit)
    (expression (cadena) cadena-lit)
    (expression ("True") true-exp)
    (expression ("False") false-exp)

    ;; Identificadores: variables, llamadas y asignaciones.
    ;; Se reúne en un solo lugar para evitar errores comunes al unir los aportes.
    ;; (Por favor, mantener el orden).

    (expression
      (identifier identifier-tail)
      identifier-exp)

    (identifier-tail
      ("(" (separated-list expression ",") ")")
      call-tail)

    (identifier-tail
      ("->" expression)
      assign-tail)

    (identifier-tail
      ()
      variable-tail)

    ;; Declaraciones locales.

    (local-decl
      (type-spec identifier "=" expression ";")
      var-local-decl)

    (local-decl
      ("const" type-spec identifier "=" expression ";")
      const-local-decl)

    (local-decl
      ("proc" identifier "=" "lambda"
       "(" (separated-list param-decl ",") ")"
       "{" "return" expression "}" ";")
      proc-local-decl)

    ;; Bloques de secuenciación.

    (expression
      ("BLOCK" "{" expression (arbno ";" expression) "}")
      block-exp)

    ;; Bloques con declaraciones locales.

    (expression
      ("LOCALS" "{"
       (arbno local-decl)
       "}" "{"
       expression (arbno ";" expression)
       "}")
      locals-exp)

    ;; Estructuras de control.
    ;; if siempre lleva else. switch siempre lleva default.
    ;;
    ;; if (cond) { exp; exp } else { exp }
    ;; switch (exp) { case exp : exp default : exp }
    ;; while (cond) { exp; exp }
    ;; for (inicio; cond; actualizacion) { exp }
    ;; lambda (tipo nombre, ...) { return exp }

    (expression
      ("if" "(" expression ")" "{"
       expression (arbno ";" expression)
       "}" "else" "{"
       expression (arbno ";" expression)
       "}")
      if-exp)

    (expression
      ("switch" "(" expression ")" "{"
       (arbno switch-case)
       switch-default
       "}")
      switch-exp)

    (switch-case
      ("case" expression ":" expression)
      un-case)

    (switch-default
      ("default" ":" expression)
      un-default)

    (expression
      ("while" "(" expression ")" "{"
       expression (arbno ";" expression)
       "}")
      while-exp)

    (expression
      ("for" "(" expression ";" expression ";" expression ")" "{"
       expression (arbno ";" expression)
       "}")
      for-exp)

    ;; lambda como expresión. Así el procedimiento es un valor.
    (expression
      ("lambda" "(" (separated-list param-decl ",") ")"
       "{" "return" expression "}")
      lambda-exp)

    ;; Operadores binarios. 
    ;; Si, por x o y razón, hay que manipular la estructura, avisar al grupo entero.

    (expression
      ("(" expression binary-operator expression ")")
      binary-exp)

    (binary-operator ("+") plus-op)
    (binary-operator ("-") minus-op)
    (binary-operator ("*") times-op)
    (binary-operator ("/") divide-op)
    (binary-operator ("==") equal-op)
    (binary-operator ("!=") not-equal-op)
    (binary-operator (">") greater-op)
    (binary-operator ("<") less-op)

    ;; Impresión por consola.

    (expression
      ("print" "(" (separated-list expression ",") ")")
      print-exp)
   


;; =============================================================================
;; Parte 4 – Yair: Tipos compuestos - Listas inmutables
;; Este se crea con make-lis poruqe el binario ya contiene el "(".
;; =============================================================================

;; 1. Listas inmutables
  (expression ("empty") empty-exp)
  (expression ("empty?" "(" expression ")") empty?-exp)
  (expression ("make-list" "(" (separated-list expression  ",") ")") make-list-exp)
  (expression ("list?" "(" expression ")") list?-exp)
  (expression ("head" "(" expression ")") head-exp)
  (expression ("tail" "(" expression ")") tail-exp)
  (expression ("append" "(" expression "," expression ")") append-exp)
  (expression ("ref-list" "(" expression "," expression ")") ref-list-exp)
  (expression ("length" "(" expression ")") length-exp)

 ;2. Vestores mutables
  ;estos se crean con [1 , 2 , 3] o con el mske-vector ( tamaño , valor )

  (expression ("[" (separated-list expression ",") "]") vector-lit-exp)  (expression ("make-vector" "(" expression "," expression ")") make-vector-exp)
  (expression ("vector?" "(" expression ")") vector?-exp)
  (expression ("ref-vector" "(" expression "," expression ")") ref-vector-exp)
  (expression ("set-vector" "(" expression "," expression "," expression ")") set-vector-exp)
  (expression ("append-vector" "(" expression "," expression ")") append-vector-exp)
  (expression ("delete-val-vector" "(" expression "," expression ")") delete-val-vector-exp)
  (expression ("insert-val-vector" "(" expression "," expression "," expression ")") insert-val-vector-exp)

  
 ;3. Diccionarios mutables
  ;se crean con {"Juan" : 25, "Ana" : 30} o con make-dict("Juan" : 25, "Ana" : 30)
  ;las claves no se repiten y los valores si se pueden cambiar

  (dict-entry (expression ":" expression) un-dict-entry) ; una pareja clave : valor
  (expression ("{" (separated-list dict-entry ",") "}") dict-lit-exp)
  (expression ("make-dict" "(" (separated-list dict-entry ",") ")") make-dict-exp)
  (expression ("dict?" "(" expression ")") dict?-exp)
  (expression ("ref-dict" "(" expression "," expression ")") ref-dict-exp)
  (expression ("set-dict" "(" expression "," expression "," expression ")") set-dict-exp)
  (expression ("append-dict" "(" expression "," expression "," expression ")") append-dict-exp)
  (expression ("keys-dict" "(" expression ")") keys-dict-exp)
  (expression ("values-dict" "(" expression ")") values-dict-exp)

  )
)
  
;; ===========================================================================
;; 3. Datatypes y parser (No crear redundancias).

(sllgen:make-define-datatypes
  scanner-spec-logicfusion
  grammar-spec-logicfusion)

(define show-the-datatypes
  (lambda ()
    (sllgen:list-define-datatypes
      scanner-spec-logicfusion
      grammar-spec-logicfusion)))

(define scan&parse
  (sllgen:make-string-parser
    scanner-spec-logicfusion
    grammar-spec-logicfusion))

(define just-scan
  (sllgen:make-string-scanner
    scanner-spec-logicfusion
    grammar-spec-logicfusion))

;; =============================================================================
;; 4. Pruebas de la parte 1.

(define prueba-jav-1
  "GLOBALS {
    int a = 10;
    float pi = 3.1415;
    string nombre = \"Robinson\";
    bool docente? = True;
    const int maximo = 100;
    proc square = lambda (int x) { return BLOCK { a; x } };
  }
  PROGRAM {
    proc main () { return square(a) }
  }")

;; =============================================================================
;; 5.Ejecución de prueba.
;; =============================================================================

;; Ejecutar:
;; (scan&parse prueba-jav-1)


;; =============================================================================
;; Parte 2 – Mafe.
;;
;; IMPORTANTE:
;; Cuidado con los datatypes. No los toquen (!).
;; =============================================================================


;; =============================================================================
;; 1. TAD ambientes.

(define-datatype environment environment?

  (empty-env-record)

  (extended-env-record
   (syms (list-of symbol?))
   (refs (list-of vector?))
   (types (list-of (lambda (x) #t)))
   (mutables (list-of boolean?))
   (amb-padre environment?))
)

(define empty-env
  (lambda ()
    (empty-env-record)))


;; =============================================================================
;; 2. Valores expresados.

(define-datatype exp-val exp-val?

  (num-val
   (val number?))

  (bool-val
   (val boolean?))

  (string-val
   (val string?))

  ;; El proc es un valor expresado.
  ;; Guardo los nombres de los parámetros (si guardo el param-decl, truena)
  ;; y el ambiente donde se creó, para que quede la clausura.
  (proc-val
   (params (list-of symbol?))
   (body expression?)
   (saved-env environment?))

  (void-val)

  
  ;; Parte 4 - Yair: valor de los diccionarios.
  ;; Tambien es mutable, asi que guarda una celda igual que el vector: #(parejas tipo-clave tipo-valor)
  ;; parejas es una lista de (clave . valor)
  (dict-val (celda_dict vector?))

  ;;Parte 4- Yair : tipos compuestos
  ;;Valor de las listas, este lo que hace es guardar los elementos
  ;;De cualquier exp-val (numero, booleanos, string)
  ;;Recordar que es inmutable: Ninguna primitiva lo puede cambiar, solo se crena las listas

  (list-val (component (list-of exp-val?)))
  
  ;; Parte 4 - Yair: valor de los vectores.
  ;; El vector es MUTABLE, por eso guarda una celda de Racket: #(elementos tipo).
  ;; Las primitivas cambian la celda con vector-set!.
  ;; tipo empieza como 'sin-tipo y se fija al declarar la variable (vector<int>).
  (vector-val (elegir_celda vector?))

  
)


;; ===============================================================================
;; 3. Tipos (NO tocar, deje eso quieto que ya funciona 😭).

(define type-spec->symbol
  (lambda (type)

    (cases type-spec type

      (int-type ()
        'int)

      (float-type ()
        'float)

      (string-type ()
        'string)

      (bool-type ()
        'bool)

      (void-type ()
        'void)

      (sat-type ()
        'sat)

      (list-type (inner)
        (list 'list (type-spec->symbol inner)))

      (vector-type (inner)
        (list 'vector (type-spec->symbol inner)))

      (dict-type (key-type value-type)
        (list 'dict
              (type-spec->symbol key-type)
              (type-spec->symbol value-type)))

      (proc-type ()
        'proc)
    )
  )
)


;; =============================================================================
;; 4. Verificación de tipos. No mover.

(define check-type-compat
  (lambda (expected-type val)

    (let ((type-sym
           (if (type-spec? expected-type)
               (type-spec->symbol expected-type)
               expected-type)))

      (cond

        ((eqv? type-sym 'void)
         #t)

        ((eqv? type-sym 'int)
         (cases exp-val val
           (num-val (n)
             (integer? n))
           (else #f))) ;; Corroboro usando booleanos.
        ((eqv? type-sym 'float)
         (cases exp-val val
           (num-val (n)
             (real? n))
           (else #f)))

        ((eqv? type-sym 'string)
         (cases exp-val val
           (string-val (s)
             #t)
           (else #f)))

        ((eqv? type-sym 'bool)
         (cases exp-val val
           (bool-val (b)
             #t)
           (else #f)))

        ((eqv? type-sym 'proc)
         (cases exp-val val
           (proc-val (p b e)
             #t)
           (else #f))) ;; Evaluación de procedimiento (revisar).

        ;;Parte 4 - yair - TIPOSCOMPUESTOS
        ; list<T>, vector<T> y dict<K,V> no llegan como un símbolo (int, bool),
        ;; sino como una lista: list<int> llega como (list int).
        ;; pair? pregunta si es una lista; si lo es, se revisa en mi función
        ;;verificar_tipo_compuesto (al final del archivo).
        ;; Va antes del else porque el else acepta todo sin revisar.}
        ; pair? def: ¿esto es una lista con al menos un elemento?"
        ((pair? type-sym)
         (verificar_tipo_compuesto type-sym val))

        (else #t)
      )

      
    )
  )
)


;; ===========================================================================
;; 5. Algunas funciones auxiliares para los ambientes (Cuidado con las redundancias).

;; Buscar la posición de un símbolo en una lista.
(define list-index
  (lambda (pred ls)
    (cond
      ((null? ls)
       #f)
      ((pred (car ls))
       0)
      (else
       (let ((result
              (list-index pred (cdr ls))))
         (if (number? result)
             (+ result 1)
             #f)))
    )
  )
)


(define list-find-position
  (lambda (sym los)

    (list-index
     (lambda (s)
       (eqv? s sym))
     los)
  )
)

;; Ambiente con una sola variable.

(define extend-env
  (lambda (id ref type mutable? env)

    (extended-env-record
     (list id)
     (list ref)
     (list type)
     (list mutable?)
     env)
  )
)

;; Buscar una variable en el ambiente actual y sus padres.

(define apply-env-ref
  (lambda (env search-var)

    (cases environment env

      (empty-env-record ()

        (eopl:error
         'apply-env-ref
         "Variable no declarada en el alcance: ~s"
         search-var)
      )

      (extended-env-record
       (syms refs types mutables amb-padre)

       (let ((pos
              (list-find-position search-var syms)))

         (if (number? pos)

             (list
              (list-ref refs pos)
              (list-ref types pos)
              (list-ref mutables pos))

             (apply-env-ref amb-padre search-var))
       )
      )
    )
  )
)


;; Obtener el valor almacenado en una variable.

(define lookup-var-val
  (lambda (env search-var)

    (let ((binding
           (apply-env-ref env search-var))) ;; (Revisar).

      (vector-ref
       (car binding)
       0)
    )
  )
)


;; Obtener los parámetros de una declaración.

(define get-param-symbols
  (lambda (params)

    (map
     (lambda (pd) ;; (Revisar).

       (cases param-decl pd

         (un-param-decl (type id)
           id)
       )
     )
     params)
  )
)


;; ====================================================================
;; 6. Evaluación de mutables.

(define eval-assign
  (lambda (id-sym expr env)

    (let ((binding
           (apply-env-ref env id-sym)))

      (let ((ref
             (car binding))
            (type
             (cadr binding))
            (mutable?
             (caddr binding)))

        (if (not mutable?)
            (eopl:error
             'eval-assign
             "No se puede modificar la constante inmutable: ~s"
             id-sym)

            (let ((val
                   (eval-expression expr env)))

              (if (check-type-compat type val)

                  (begin
                    (vector-set! ref 0 val)
                    val)

                  (eopl:error
                   'eval-assign
                   "Error de tipo: valor incompatible para la variable ~s"
                   id-sym)
              )
            )
        )
      )
    )
  )
)

;; =========================================================================
;; 7. Evaluación de declaraciones globales.

(define eval-global-decls
  (lambda (decls env)

    (if (null? decls)
        env
        (let ((decl
               (car decls)))
          (let ((new-env
                 (cases global-decl decl

                   ;; Variable global

                   (var-global-decl
                    (type id expr)

                    (let ((val
                           (eval-expression expr env)))
                      (if (check-type-compat type val)
                          (extend-env
                           id
                           (vector val)
                           type
                           #t
                           env)
                          (eopl:error
                           'eval-global-decls
                           "Error de tipo en variable global: ~s"
                           id)
                      )
                    )
                   )

                   ;; Constante global

                   (const-global-decl
                    (type id expr)

                    (let ((val
                           (eval-expression expr env)))

                      (if (check-type-compat type val)

                          (extend-env
                           id
                           (vector val)
                           type
                           #f
                           env)

                          (eopl:error
                           'eval-global-decls
                           "Error de tipo en constante global: ~s"
                           id)
                      )
                    )
                   )

                   ;; Procedimiento global

                   (proc-global-decl
                    (id params body)

                    (let* ((param-syms
                            (get-param-symbols params))

                           (ref
                            (vector #f))

                           (new-env
                            (extend-env
                             id ref 'proc #t env))

                           (proc
                            (proc-val
                             param-syms
                             body
                             new-env)))

                      ;; Permite que el procedimiento
                      ;; pueda reconocerse a sí mismo (Corrección de error omg).

                      (vector-set! ref 0 proc)

                      new-env
                    )
                   )
                 )
               ))

            (eval-global-decls
             (cdr decls)
             new-env)
          )
        )
    )
  )
)


;; ==========================================================================
;; 8. Evaluación de declaraciones locales.

(define eval-local-decl
  (lambda (decl env)
    (cases local-decl decl

      ;; Variable local

      (var-local-decl
       (type id expr)

       (let ((val
              (eval-expression expr env)))

         (if (check-type-compat type val)

             (extend-env
              id
              (vector val)
              type
              #t
              env)

             (eopl:error
              'eval-local-decl
              "Error de tipo en declaracion local: ~s"
              id)
         )
       )
      )

      ;; Constante local

      (const-local-decl
       (type id expr)

       (let ((val
              (eval-expression expr env)))

         (if (check-type-compat type val)

             (extend-env
              id
              (vector val)
              type
              #f
              env)

             (eopl:error
              'eval-local-decl
              "Error de tipo en constante local: ~s"
              id)
         )
       )
      )

      ;; Procedimiento local

      (proc-local-decl
       (id params body)

       (let* ((param-syms
               (get-param-symbols params))

              (ref
               (vector #f))

              (new-env
               (extend-env
                id ref 'proc #t env))

              (proc
               (proc-val
                param-syms
                body
                new-env)))

         (vector-set! ref 0 proc)

         new-env
       )
      )
    )
  )
)


;; =============================================================================
;; 9. Evaluación de secuencias y bloques (Revisar y juntar con mod 1).

(define eval-expression-sequence
  (lambda (exps env)

    (cond

      ((null? exps)
       (void-val))

      ((null? (cdr exps))
       (eval-expression (car exps) env))

      (else

       (begin

         (eval-expression (car exps) env)

         (eval-expression-sequence
          (cdr exps)
          env)
       )
      )
    )
  )
)


(define eval-locals-exp
  (lambda (decls exps env)

    (let loop ((rest-decls decls)
               (current-env env))

      (if (null? rest-decls)

          (eval-expression-sequence
           exps
           current-env)

          (loop
           (cdr rest-decls)

           (eval-local-decl
            (car rest-decls)
            current-env)
          )
      )
    )
  )
)

;; ===========================================================================
;; 10. Aplicación de procedimientos.

(define apply-procedure
  (lambda (proc args)

    (cases exp-val proc

      (proc-val
       (params body saved-env)

       (if (= (length params) (length args))

           ;; Paso por valor: cada argumento va a una celda nueva.
           ;; Si adentro se hace x -> algo, no se modifica la variable
           ;; de quien llamó. La referencia no se comparte.
           (let ((refs
                  (map
                   (lambda (arg)
                     (vector arg))
                   args))

                 (types
                  (map
                   (lambda (param)
                     'void)
                   params))

                 (mutables
                  (map
                   (lambda (param)
                     #t)
                   params)))

             (let ((new-env

                    (extended-env-record
                     params
                     refs
                     types
                     mutables
                     saved-env)))

               (eval-expression
                body
                new-env)
             )
           )

           (eopl:error
            'apply-procedure
            "Numero incorrecto de argumentos para la función.")
       )
      )

      (else

       (eopl:error
        'apply-procedure
        "Intento de aplicar un valor no funcional: ~s"
        proc)
      )
    )
  )
)


;; =====================================================================
;; 11. Funciones auxiliares (Ojo con la redundanciaaa).

;; Extraer un número de un valor expresado.

(define expval->number
  (lambda (val)

    (cases exp-val val

      (num-val (n)
        n)

      (else
       (eopl:error
        'expval->number
        "Se esperaba un valor numérico, ojo."))
    )
  )
)


;; Extraer un booleano de un valor expresado.

(define expval->boolean
  (lambda (val)

    (cases exp-val val

      (bool-val (b)
        b)

      (else
       (eopl:error
        'expval->boolean
        "Se esperaba un valor booleano."))
    )
  )
)


;; =============================================================================
;; 12. Conversión de valores a cadenas.

(define exp-val->string
  (lambda (val) 

    (cases exp-val val

      (num-val (n)
        (number->string n))

      (bool-val (b)
        (if b "True" "False"))

      (string-val (s)
        s)

      (proc-val (params body env)
        "#<procedimiento>")

      (void-val ()
        "void")


      ;Parte 4 - Yair TIPOS COMPUESTOS
      ;;Unna lista se muestr a como (0 1 2 3)
      ;1: map aplica exp-val->string a cada elemento "0" "1"
      ;2. unir-cvadenas los junta con espacios "0 1"
      ;;3 string-append le agrega los aprentesis "( 0 1)"
      

      (list-val (component)
                (string-append "(" (juntar-textos (map exp-val->string component) " ") ")"))

      
      ;; Un vector se muestra como [1, 2, 3]
      ;; (vector-ref celda 0) saca la lista de elementos de la celda.
      (vector-val (celda)
                  (string-append "[" (juntar-textos (map exp-val->string (vector-ref celda 0)) ", ") "]"))

      
      ;; Un diccionario se muestra como {"nombre": edad, "yair": 23}
      ;; a cada pareja le pega la clave, ": " y el valor, y despues las junta con ", "
      (dict-val (celda)
                (string-append "{"
                               (juntar-textos (map (lambda (pareja)
                                                     (string-append (exp-val->string (car pareja)) ": "
                                                                    (exp-val->string (cdr pareja))))
                                                   (vector-ref celda 0))
                                              ", ")
                               "}"))
    ) 
  )
)

;; =============================================================================
;; Evaluación del flujo de control.
;; La idea de la clase: solo se evalúa la rama que toca,
;; y 0 es falso. Cualquier otro número es verdadero.

;; True lo paso a 1 y False a 0 para usar la misma regla,
;; porque == y los otros comparadores devuelven bool, no un número.
(define valor-para-condicion
  (lambda (val)
    (cases exp-val val
      (num-val (n)
        n)
      (bool-val (b)
        (if b 1 0))
      (else 1))))

(define true-value?
  (lambda (val)
    (not (zero? (valor-para-condicion val)))))

(define eval-if
  (lambda (cond-exp then-exps else-exps env)
    (if (true-value? (eval-expression cond-exp env))
        (eval-expression-sequence then-exps env)
        (eval-expression-sequence else-exps env))))

;; No hay fall-through: en el primer case que coincida se devuelve ese
;; cuerpo y no se miran los demás. Si ninguno pega, se evalúa el default.
(define eval-switch
  (lambda (disc-val clausulas default-exp env)
    (if (null? clausulas)
        (eval-expression default-exp env)
        (cases switch-case (car clausulas)
          (un-case (exp body)
            (if (valores-iguales? disc-val (eval-expression exp env))
                (eval-expression body env)
                (eval-switch disc-val (cdr clausulas) default-exp env)))))))

(define valores-iguales?
  (lambda (v1 v2)
    (cases exp-val v1
      (num-val (n1)
        (cases exp-val v2
          (num-val (n2) (= n1 n2))
          (else #f)))
      (bool-val (b1)
        (cases exp-val v2
          (bool-val (b2) (eq? b1 b2))
          (else #f)))
      (string-val (s1)
        (cases exp-val v2
          (string-val (s2) (string=? s1 s2))
          (else #f)))
      (else #f))))

;; El while deja el mismo ambiente, si no el i -> (i - 1) se perdería
;; en la siguiente vuelta. El valor del ciclo es void.
(define eval-while
  (lambda (cond-exp body-exps env)
    (if (true-value? (eval-expression cond-exp env))
        (begin
          (eval-expression-sequence body-exps env)
          (eval-while cond-exp body-exps env))
        (void-val))))

;; for (inicio; condicion; actualizacion) { cuerpo }
;; El inicio se hace una vez. La actualización va después del cuerpo.
(define eval-for
  (lambda (init-exp cond-exp update-exp body-exps env)
    (eval-expression init-exp env)
    (eval-for-loop cond-exp update-exp body-exps env)))

(define eval-for-loop
  (lambda (cond-exp update-exp body-exps env)
    (if (true-value? (eval-expression cond-exp env))
        (begin
          (eval-expression-sequence body-exps env)
          (eval-expression update-exp env)
          (eval-for-loop cond-exp update-exp body-exps env))
        (void-val))))

;; =============================================================================
;; 13. Evaluación de expresiones.

(define eval-expression
  (lambda (exp env)

    (cases expression exp

      ;; -----------------------------------------------------------------------
      ;; Expresiones literales.

      (entero-lit (n)
        (num-val n))

      (flotante-lit (n)
        (num-val n))

      (cadena-lit (s)
        (string-val s))

      (true-exp ()
        (bool-val #t))

      (false-exp ()
        (bool-val #f))


      ;; -----------------------------------------------------------------------
      ;; Identificadores, variables, llamadas y asignaciones (Revisar asignaciones).

      (identifier-exp
       (id tail)

       (cases identifier-tail tail

         ;; Variable.

         (variable-tail ()
           (lookup-var-val env id)
         )
         ;; Asignación mutable

         (assign-tail (expr)

           (eval-assign
            id
            expr
            env)
         )

         ;; Llamada a procedimiento.

         (call-tail (args)
           (let ((proc
                  (lookup-var-val env id))

                 (arg-vals
                  (map
                   (lambda (arg)
                     (eval-expression arg env))
                   args)))

             (apply-procedure
              proc
              arg-vals)
           )
         )
       )
      )
      ;; -----------------------------------------------------------------------
      ;; Block

      (block-exp
       (first-exp rest-exps)

       (eval-expression-sequence
        (cons first-exp rest-exps)
        env)
      )


      ;; -----------------------------------------------------------------------
      ;; Bloque locals.

      (locals-exp
       (decls first-exp rest-exps)

       (eval-locals-exp
        decls
        (cons first-exp rest-exps)
        env)
      )

      ;; -----------------------------------------------------------------------
      ;; if / switch / while / for

      (if-exp
       (cond-exp then-exp then-rest else-exp else-rest)

       (eval-if
        cond-exp
        (cons then-exp then-rest)
        (cons else-exp else-rest)
        env)
      )

      (switch-exp
       (disc-exp clausulas def)

       (let ((disc-val (eval-expression disc-exp env)))
         (cases switch-default def
           (un-default (default-exp)
             (eval-switch disc-val clausulas default-exp env))))
      )

      (while-exp
       (cond-exp first-exp rest-exps)

       (eval-while
        cond-exp
        (cons first-exp rest-exps)
        env)
      )

      (for-exp
       (init-exp cond-exp update-exp first-exp rest-exps)

       (eval-for
        init-exp
        cond-exp
        update-exp
        (cons first-exp rest-exps)
        env)
      )

      ;; lambda suelto: clausura con el ambiente de ahora.
      ;; La recursión con nombre queda en los proc, porque ahí
      ;; la celda se llena después de armar el ambiente.
      (lambda-exp
       (params body)

       (proc-val
        (get-param-symbols params)
        body
        env)
      )


      ;; -----------------------------------------------------------------------
      ;; Operaciones aritméticas y relacionales (OJO CON LOS SÍMBOLOS).

      (binary-exp
       (left operator right)

       (let ((left-val (eval-expression left env))
             (right-val (eval-expression right env)))

         (cases binary-operator operator

           (plus-op ()
             (num-val
              (+ (expval->number left-val)
                 (expval->number right-val))))

           (minus-op ()
             (num-val
              (- (expval->number left-val)
                 (expval->number right-val))))

           (times-op ()
             (num-val
              (* (expval->number left-val)
                 (expval->number right-val))))

           (divide-op ()
             (let ((denominator (expval->number right-val)))
               (if (zero? denominator)
                   (eopl:error 'eval-expression
                               "No puedes dividir entre cero, u silly.") 
                   (num-val
                    (/ (expval->number left-val) denominator)))))

           (equal-op ()
             (bool-val (equal? left-val right-val)))

           (not-equal-op ()
             (bool-val (not (equal? left-val right-val))))

           (greater-op ()
             (bool-val
              (> (expval->number left-val)
                 (expval->number right-val))))

           (less-op ()
             (bool-val
              (< (expval->number left-val)
                 (expval->number right-val))))
         )
       )
       )


      ;; ---------------------------------------------------------------------
      ;; Consolaaaaa.

      (print-exp
       (args)

       (let ((vals
              (map
               (lambda (arg)
                 (eval-expression arg env))
               args)))

         (for-each
          (lambda (val)

            (display
             (exp-val->string val))

            (display " ")
          )

          vals
         )

         (newline)

         (if (null? vals)

             (void-val)

             (car (reverse vals))
         )
       )
      )

      ;; =========================================================================
;; Parte 4. Yair Tipos compuestos.
      
;;Listas, Por ahora solo avisan que no estan listasss; : se implemetan despues 

      
      (empty-exp () (list-val'())) ; lista vacia 

      
      (empty?-exp (l)
           (bool-val (null?
              (expval->lista (eval-expression l env)'empty?)))) ;;Tru si la losta no tiene elementois 
      
      (make-list-exp (args)
        (list-val (map (lambda (arg) (eval-expression arg env)) args))) ;Evalua cada elemento y los guarad en una lista
      
      
      (list?-exp (li)
           (cases exp-val (eval-expression li env)
             (list-val (component) (bool-val #t))
             (else (bool-val #f))))  ; True si li es una lista ,  false sino

      
      (head-exp (l)
                (let ((elemento (expval->lista (eval-expression l env) 'head)))
                  (if(null? elemento)
                   (eopl:error 'head "La lista esta vacia")
                    (car elemento)))) ; Pimer elemento y si esta vacia da error y mensaje

      
      (tail-exp (l)
                (let ((elemento (expval->lista (eval-expression l env) 'tail)))
                  (if(null? elemento)
                   (eopl:error 'tail "La lista esta vacia")
                    (list-val (cdr elemento ))))) ; Lista sin elprimer elemento solo elresto cdr
      


                    
      (append-exp (l1 l2) ; Crea una lista Nueva con L1 y depsues l2 
                  (list-val
                  (append (expval->lista (eval-expression l1 env) 'append)
                          (expval->lista (eval-expression l2 env) 'append))))

      
      (ref-list-exp (l pos);el elemento en laposicion (pos) este empieza en '0
            (let ((elemento (expval->lista (eval-expression l env) 'ref-list))
              (i(expval->number (eval-expression pos env))))
            (if (and (integer? i) (>= i 0) (< i (length elemento)))
                     (list-ref elemento i)
                     (eopl:error 'ref-list "Posicion invalida: ~s (la lista tiene ~s elementos)"
                                 i (length elemento)))))
              

           (length-exp (l) ; cuantos elementos tiene, sirve con listas y con vectores
               (let ((val (eval-expression l env)))
                 (cases exp-val val
                   (vector-val (celda) (num-val (length (vector-ref celda 0)))) ; si es vector, cuenta los de la celda
                   (else (num-val (length (expval->lista val 'length)))))))      ; si no, tiene que ser lista

      
      ;; =========================================================================
      ;; Parte 4 – Yair: vectores (mutables).

      ;; [1, 2, 3] -> evalúa cada elemento y crea el vector.
      (vector-lit-exp (args)
        (nuevo-vector (map (lambda (arg) (eval-expression arg env)) args)))

      ;; make-vector(n, v) -> vector de tamaño n, con v en todas las posiciones.
      (make-vector-exp (n v)
        (nuevo-vector (repetir (expval->number (eval-expression n env))
                               (eval-expression v env))))

      ;; vector?(x) -> True si x es un vector.
      (vector?-exp (x)
        (cases exp-val (eval-expression x env)
          (vector-val (celda) (bool-val #t))
          (else (bool-val #f))))

      
      
      
      (ref-vector-exp (v pos) ; saca el elemento que esta en la posicion pos
            (let ((celda (sacar-celda (eval-expression v env) 'ref-vector))
                  (i (expval->number (eval-expression pos env))))
              (revisar-posicion 'ref-vector i (length (vector-ref celda 0)))
              (list-ref (vector-ref celda 0) i)))


      (set-vector-exp (v pos x) ; cambia el valor de esa posicion por x, aqui se ve que es mutable
            (let ((celda (sacar-celda (eval-expression v env) 'set-vector))
                  (i (expval->number (eval-expression pos env)))
                  (nuevo (eval-expression x env)))
              (revisar-posicion 'set-vector i (length (vector-ref celda 0)))
              (revisar-tipo 'set-vector (vector-ref celda 1) nuevo) ; el nuevo valor tiene que ser del tipo del vector
              (vector-set! celda 0 (cambiar-en (vector-ref celda 0) i nuevo))
              (vector-val celda)))


      (append-vector-exp (v x) ; agrega x al final del vector
            (let ((celda (sacar-celda (eval-expression v env) 'append-vector))
                  (nuevo (eval-expression x env)))
              (revisar-tipo 'append-vector (vector-ref celda 1) nuevo) ; el nuevo valor tiene que ser del tipo del vector
              (vector-set! celda 0 (append (vector-ref celda 0) (list nuevo)))
              (vector-val celda)))


      (delete-val-vector-exp (v pos) ; borra el de esa posicion y los demas se corren a la izquierda
            (let ((celda (sacar-celda (eval-expression v env) 'delete-val-vector))
                  (i (expval->number (eval-expression pos env))))
              (revisar-posicion 'delete-val-vector i (length (vector-ref celda 0)))
              (vector-set! celda 0 (quitar-en (vector-ref celda 0) i))
              (vector-val celda)))


      (insert-val-vector-exp (v x pos) ; mete x en pos y los demas se corren a la derecha
            (let ((celda (sacar-celda (eval-expression v env) 'insert-val-vector))
                  (nuevo (eval-expression x env))
                  (i (expval->number (eval-expression pos env))))
              (revisar-posicion 'insert-val-vector i (+ (length (vector-ref celda 0)) 1)) ; +1 porque se puede meter al final
              (revisar-tipo 'insert-val-vector (vector-ref celda 1) nuevo) ; el nuevo valor tiene que ser del tipo del vector
              (vector-set! celda 0 (meter-en (vector-ref celda 0) nuevo i))
              (vector-val celda)))

      
      (dict-lit-exp (entradas) ; {"a" : 1, "b" : 2} -> crea el diccionario
            (nuevo-dict (evaluar-parejas entradas env)))

      (make-dict-exp (entradas) ; make-dict("a" : 1) -> hace lo mismo que con { }
            (nuevo-dict (evaluar-parejas entradas env)))

      (dict?-exp (x) ; True si x es un diccionario
            (cases exp-val (eval-expression x env)
              (dict-val (celda) (bool-val #t))
              (else (bool-val #f))))
      
            (ref-dict-exp (d k) ; saca el valor de la clave k, si no existe da error
            (let* ((celda (sacar-celda-dict (eval-expression d env) 'ref-dict))
                   (clave (eval-expression k env))
                   (pareja (buscar-pareja (vector-ref celda 0) clave)))
              (if pareja
                  (cdr pareja)
                  (eopl:error 'ref-dict "La clave ~a no existe" (exp-val->string clave)))))

      (set-dict-exp (d k v) ; cambia el valor de una clave que YA existe, aqui se ve que es mutable
            (let* ((celda (sacar-celda-dict (eval-expression d env) 'set-dict))
                   (clave (eval-expression k env))
                   (nuevo (eval-expression v env)))
              (revisar-tipo 'set-dict (vector-ref celda 2) nuevo) ; el valor nuevo tiene que ser del tipo de los valores
              
              (if (buscar-pareja (vector-ref celda 0) clave)
                  (begin
                    (vector-set! celda 0 (cambiar-valor (vector-ref celda 0) clave nuevo))
                    (dict-val celda))
                  (eopl:error 'set-dict "La clave ~a no existe, para agregarla use append-dict"
                              (exp-val->string clave)))))

            (append-dict-exp (d k v) ; agrega una clave NUEVA con su valor al final
            (let* ((celda (sacar-celda-dict (eval-expression d env) 'append-dict))
                   (clave (eval-expression k env))
                   (nuevo (eval-expression v env)))
              (if (buscar-pareja (vector-ref celda 0) clave)
                  (eopl:error 'append-dict "La clave ~a ya existe, para cambiarla use set-dict"
                              (exp-val->string clave))
                  (begin

                    (revisar-tipo 'append-dict (vector-ref celda 1) clave) ; la clave tiene que ser del tipo de las claves
                    (revisar-tipo 'append-dict (vector-ref celda 2) nuevo) ; el valor tiene que ser del tipo de los valores
                    
                    (vector-set! celda 0 (append (vector-ref celda 0) (list (cons clave nuevo))))
                    (dict-val celda)))))

      (keys-dict-exp (d) ; devuelve una lista con todas las claves (car de cada pareja)
            (list-val (map car (vector-ref (sacar-celda-dict (eval-expression d env) 'keys-dict) 0))))

      (values-dict-exp (d) ; devuelve una lista con todos los valores (cdr de cada pareja)
            (list-val (map cdr (vector-ref (sacar-celda-dict (eval-expression d env) 'values-dict) 0))))

     
         )
  )
) 
 

;; =========================================================================
;; 14. Evaluación de procedimientos de programa.
;;
;; Primero se reservan todas las celdas y después se guarda la clausura.
;; El ambiente que queda guardado ya tiene a todos los proc, entonces
;; uno puede llamarse a sí mismo y también a los otros del PROGRAM
;; (la misma idea del letrec, con la celda de la clase de asignación).

(define reservar-procs
  (lambda (decls env)
    (if (null? decls)
        env
        (cases proc-decl (car decls)
          (proc-header-decl (id params body)
            (reservar-procs
             (cdr decls)
             (extend-env id (vector #f) 'proc #t env)))))))

(define llenar-procs
  (lambda (decls env)
    (if (null? decls)
        env
        (cases proc-decl (car decls)
          (proc-header-decl (id params body)
            (let ((binding (apply-env-ref env id)))
              (vector-set!
               (car binding)
               0
               (proc-val (get-param-symbols params) body env))
              (llenar-procs (cdr decls) env)))))))

(define eval-proc-decls
  (lambda (decls env)
    (if (null? decls)
        env
        (let ((new-env (reservar-procs decls env)))
          (llenar-procs decls new-env)
          new-env))))


;; =============================================================================
;; 15. Ejecución del programa (🙏).

(define run-program
  (lambda (parsed-program)

    (cases program parsed-program

      (un-programa
       (global-decls proc-decls)

       (let* ((global-env
               (eval-global-decls
                global-decls
                (empty-env)))

              (program-env
               (eval-proc-decls
                proc-decls
                global-env)))

         ;; El procedimiento principal debe llamarse main
         ;; y no debe recibir argumentos, respetar la regla
         ;; al hacer pruebas POR FAVOR.

         (let ((main-proc
                (lookup-var-val
                 program-env
                 'main)))

           (apply-procedure
            main-proc
            '())
         )
       )
      )
    )
  )
)
;; =============================================================================
;; 16. Ejecución desde una cadena de texto.

(define execute-logicfusion
  (lambda (source-code)

    (run-program
     (scan&parse source-code))
  )
)

;; =============================================================================
;; Prueba del flujo de control y de los procedimientos.
;; Las comparaciones van entre paréntesis porque así está el binario.
;;
;; Ejecutar:
;; (execute-logicfusion prueba-flujo)

(define prueba-flujo
  "GLOBALS {
    int n = 5;
    int i = 0;
    int acc = 0;
    int a = 7;
    function duplicar = lambda (int z) { return (z * 2) };
  }
  PROGRAM {
    proc factorial (int x) {
      return if ((x == 0)) { 1 } else { (x * factorial((x - 1))) }
    }

    proc cambiar (int x) {
      return BLOCK {
        x -> 0;
        x
      }
    }

    proc suma_local (int base) {
      return LOCALS {
        proc suma = lambda (int y) { return (y + base) };
      } {
        suma(10)
      }
    }

    proc main () {
      return BLOCK {
        print(factorial(n));
        print(duplicar(5));
        print(cambiar(a));
        print(a);
        print(suma_local(4));
        if (0) { print(100) } else { print(200) };
        if (4) { print(400) } else { print(500) };
        if (False) { print(1) } else { print(2) };
        i -> 3;
        while (i) {
          print(i);
          i -> (i - 1)
        };
        acc -> 0;
        for (i -> 1 ; (i < 4) ; i -> (i + 1)) {
          acc -> (acc + i)
        };
        print(acc);
        switch (n) {
          case 1 : print(1)
          case 5 : print(55)
          default : print(0)
        };
        switch (0) {
          case 1 : print(1)
          default : print(99)
        };
        acc
      }
    }
  }")

;Parte 4 Yair
;;Tipós compuestos; listas, vecstgores y diccionarios
;; Lo que realiza es unir una lista de cadenas separandolas entre ellas
;, si no hay cadena devuelve ""
;; si hay una sola la devuelve tal cual


(define juntar-textos
  (lambda (cadenas sep)
    (cond
      ((null? cadenas) "")
      ((null? (cdr cadenas)) (car cadenas))
      (else (string-append (car cadenas) sep
                           (juntar-textos (cdr cadenas) sep))))))

;Quitaremos los textos u elementos de una lita de LogicFusion
;Si este valor no esuna losta,lanza un error econ el nombre dado en la primitiva

(define expval->lista
  (lambda (val nombre)
    (cases exp-val val
      (list-val (component) component)
      (else (eopl:error nombre "Se esperaba una lista y el resultado fue : ~s"
                        (exp-val->string val))))))

;;Revisa sii todoss los vlores de una lista cumplen un tipo
(define compatibilidad?
  (lambda (tipo valores)
  (cond
    ((null? valores) #t)
    ((check-type-compat tipo (car valores))
     (compatibilidad? tipo (cdr valores)))
    (else #f))))

;; Cuando el tipo es compuesto

(define verificar_tipo_compuesto
  (lambda (type_sym val)
    (cond
      ((eqv? (car type_sym) 'list)
       (cases exp-val val
         (list-val(component)
                  (compatibilidad? (cadr type_sym) component))
         (else #f)))
      
      ((eqv? (car type_sym) 'vector) ; vector<T>: revisa los elementos y le pone el tipo al vector
       (cases exp-val val
         (vector-val (celda)
                     (marcar-tipo celda (cadr type_sym)))
         (else #f)))

      
      ((eqv? (car type_sym) 'dict) ; dict<K,V>: igual que el vector pero con dos tipos (claves y valores)
       (cases exp-val val
         (dict-val (celda)
                   (marcar-tipo-dict celda (cadr type_sym) (caddr type_sym)))
         (else #f)))

      
      (else #t))))

;; Auxiliares de vectores 

;; Crea un vector. La celda guarda: posición 0 = lista de elementos,
;; posición 1 = tipo. Empieza 'sin-tipo; el tipo se fija al declarar (vector<int>).
(define nuevo-vector
  (lambda (elementos)
    (vector-val (vector elementos 'sin-tipo))))

;; Lista con n copias de v. Ejemplo: (repetir 3 x) -> (x x x)
(define repetir
  (lambda (n v)
    (if (<= n 0)
        '()
        (cons v (repetir (- n 1) v)))))


;; Saca la celda del vector, si no es vector da error (igual que expval->lista)
(define sacar-celda
  (lambda (val nombre)
    (cases exp-val val
      (vector-val (celda) celda)
      (else (eopl:error nombre "Se esperaba un vector y el resultado fue : ~s"
                        (exp-val->string val))))))

;; Revisa que la posicion exista, si no da error
(define revisar-posicion
  (lambda (nombre i limite)
    (if (and (integer? i) (>= i 0) (< i limite))
        #t
        (eopl:error nombre "Posicion invalida: ~s (el limite es ~s)" i limite))))

;; Cambia el elemento de la posicion i por v (va bajando hasta llegar a i)
(define cambiar-en
  (lambda (ls i v)
    (if (zero? i)
        (cons v (cdr ls))
        (cons (car ls) (cambiar-en (cdr ls) (- i 1) v)))))

;; Quita el elemento de la posicion i
(define quitar-en
  (lambda (ls i)
    (if (zero? i)
        (cdr ls)
        (cons (car ls) (quitar-en (cdr ls) (- i 1))))))

;; Mete v en la posicion i
;; Mete v en la posicion i
(define meter-en
  (lambda (ls v i)
    (if (zero? i)
        (cons v ls)
        (cons (car ls) (meter-en (cdr ls) v (- i 1))))))



;; Le pone el tipo al vector cuando se declara (vector<int> v = ...)
;; si el vector no tenia tipo, revisa que todos sus elementos sean de ese tipo y se lo guarda
;; si ya tenia tipo, tiene que ser el mismo (o void, que acepta todo)
(define marcar-tipo
  (lambda (celda tipo)
    (let ((tipo-actual (vector-ref celda 1)))
      (cond
        ((eqv? tipo-actual 'sin-tipo)
         (if (compatibilidad? tipo (vector-ref celda 0))
             (begin
               (vector-set! celda 1 tipo)
               #t)
             #f))
        ((equal? tipo-actual tipo) #t)
        ((eqv? tipo 'void) #t)
        (else #f)))))

;; Revisa que un valor nuevo sea del tipo del vector, si no da error
;; si el vector no tiene tipo o es void, deja meter cualquier cosa
(define revisar-tipo
  (lambda (nombre tipo nuevo)
    (if (or (eqv? tipo 'sin-tipo)
            (eqv? tipo 'void)
            (check-type-compat tipo nuevo))
        #t
        (eopl:error nombre "Error de tipo: ~a no es de tipo ~a"
                    (exp-val->string nuevo) tipo))))



;; Auxiliares de diccionarios

;; Evalua cada pareja clave : valor y devuelve una lista de parejas (clave . valor)
(define evaluar-parejas
  (lambda (entradas env)
    (map (lambda (entrada)
           (cases dict-entry entrada
             (un-dict-entry (k v)
                            (cons (eval-expression k env) (eval-expression v env)))))
         entradas)))

;; Busca la pareja de una clave, si no esta devuelve #f
;; las claves se comparan con valores-iguales? (el de Jhonnier)
(define buscar-pareja
  (lambda (parejas clave)
    (cond
      ((null? parejas) #f)
      ((valores-iguales? (car (car parejas)) clave) (car parejas))
      (else (buscar-pareja (cdr parejas) clave)))))

;; Revisa que no haya claves repetidas, si hay una da error
(define revisar-repetidas
  (lambda (parejas vistas)
    (cond
      ((null? parejas) #t)
      ((buscar-pareja vistas (car (car parejas)))
       (eopl:error 'dict "Clave repetida: ~a" (exp-val->string (car (car parejas)))))
      (else (revisar-repetidas (cdr parejas) (cons (car parejas) vistas))))))

;; Crea el diccionario: revisa que no haya claves repetidas y arma la celda
;; la celda guarda: 0 = parejas, 1 = tipo de las claves, 2 = tipo de los valores
(define nuevo-dict
  (lambda (parejas)
    (revisar-repetidas parejas '())
    (dict-val (vector parejas 'sin-tipo 'sin-tipo))))


;; Saca la celda del diccionario, si no es diccionario da error (igual que sacar-celda)
(define sacar-celda-dict
  (lambda (val nombre)
    (cases exp-val val
      (dict-val (celda) celda)
      (else (eopl:error nombre "Se esperaba un diccionario y el resultado fue : ~s"
                        (exp-val->string val))))))

;; Cambia el valor de la pareja que tiene esa clave, las demas quedan igual
(define cambiar-valor
  (lambda (parejas clave nuevo)
    (map (lambda (pareja)
           (if (valores-iguales? (car pareja) clave)
               (cons (car pareja) nuevo)
               pareja))
         parejas)))


;; Le pone los tipos al diccionario cuando se declara (dict<string, int> d = ...)
;; misma idea que marcar-tipo, pero revisa las claves (car) y los valores (cdr) por separado
(define marcar-tipo-dict
  (lambda (celda tipo-clave tipo-valor)
    (let ((parejas (vector-ref celda 0)))
      (cond
        ((eqv? (vector-ref celda 1) 'sin-tipo)
         (if (and (compatibilidad? tipo-clave (map car parejas))
                  (compatibilidad? tipo-valor (map cdr parejas)))
             (begin
               (vector-set! celda 1 tipo-clave)
               (vector-set! celda 2 tipo-valor)
               #t)
             #f))
        ((and (equal? (vector-ref celda 1) tipo-clave)
              (equal? (vector-ref celda 2) tipo-valor)) #t)
        ((and (eqv? tipo-clave 'void) (eqv? tipo-valor 'void)) #t)
        (else #f)))))



;;,PRUEBAS PARTE 4 YAIR (LISTAS, VESCTORES Y DICCIONARIO)

(define prueba_yair
  "GLOBALS {
    list<int> nums1 = make-list(1, 2, 3);
    list<float> nums2 = make-list(1.5, 2.3, 3.8);
    vector<int> nums3 = [1, 2, 3];
    vector<float> nums4 = [1.5, 2.3, 3.8];
    dict<string, int> edades = {\"Yair\" : 25, \"Javier\" : 58};
    dict<string, void> datos = {\"Nombre\" : \"Luis\", \"Edad\" : 58, \"Casado\" : True};
  }
  PROGRAM {
    proc main () {
      return BLOCK {
        print(nums1, nums2, nums3, nums4);
        print(edades, datos);
        nums3
      }
    }
  }")


;; Listas: todas las primitivas
;; Sale: 1 (2 3) (1 2 3 4 5) 3 3 / True False True False / (1 2 3)
;; la ultima linea muestra que l no cambio (es inmutable)
(define prueba_yair_listas
  "GLOBALS {
    list<int> l = make-list(1, 2, 3);
    list<int> vacia = empty;
  }
  PROGRAM {
    proc main () {
      return BLOCK {
        print(head(l), tail(l), append(l, make-list(4, 5)), ref-list(l, 2), length(l));
        print(empty?(vacia), empty?(l), list?(l), list?(5));
        print(l);
        l
      }
    }
  }")




;; Vectores: todas las primitivas y un for que recorre el vector
;; Sale: [10, 2, 3, 4] / [10, 3, 4] / [10, 99, 3, 4] 99 4 True ["x", "x"] / "suma" 116
(define prueba_yair_vectores
  "GLOBALS {
    vector<int> v = [1, 2, 3];
    vector<string> nombres = make-vector(2, \"x\");
    int i = 0;
    int suma = 0;
  }
  PROGRAM {
    proc main () {
      return BLOCK {
        set-vector(v, 0, 10);
        append-vector(v, 4);
        print(v);
        delete-val-vector(v, 1);
        print(v);
        insert-val-vector(v, 99, 1);
        print(v, ref-vector(v, 1), length(v), vector?(v), nombres);
        for (i -> 0 ; (i < length(v)) ; i -> (i + 1)) {
          suma -> (suma + ref-vector(v, i))
        };
        print(\"suma\", suma);
        v
      }
    }
  }")


;; Diccionarios: todas las primitivas
;; Sale: 30 / {"Juan": 25, "Ana": 31, "Luis": 20} {1: True, 2: False} True / ("Juan" "Ana" "Luis") (25 31 20)
(define prueba_yair_dicts
  "GLOBALS {
    dict<string, int> edades = {\"Juan\" : 25, \"Ana\" : 30};
    dict<int, bool> vistos = make-dict(1 : True);
  }
  PROGRAM {
    proc main () {
      return BLOCK {
        print(ref-dict(edades, \"Ana\"));
        set-dict(edades, \"Ana\", 31);
        append-dict(edades, \"Luis\", 20);
        append-dict(vistos, 2, False);
        print(edades, vistos, dict?(edades));
        print(keys-dict(edades), values-dict(edades));
        edades
      }
    }
  }")




;; Pruebas de errores: cada una tiene que dar su error
;; (execute-logicfusion error_yair_1) ... (execute-logicfusion error_yair_6)

;; 1. una list<int> con un elemento que no es entero
(define error_yair_1
  "GLOBALS { list<int> l = make-list(1, 2.5); }
   PROGRAM { proc main () { return l } }")

;; 2. cambiar un elemento de un vector<int> por un bool
(define error_yair_2
  "GLOBALS { vector<int> v = [1, 2]; }
   PROGRAM { proc main () { return set-vector(v, 0, True) } }")

;; 3. agregar a un dict<string, int> una clave que no es string
(define error_yair_3
  "GLOBALS { dict<string, int> d = {\"a\" : 1}; }
   PROGRAM { proc main () { return append-dict(d, 5, 2) } }")

;; 4. posicion que no existe en el vector
(define error_yair_4
  "GLOBALS { vector<int> v = [1, 2]; }
   PROGRAM { proc main () { return ref-vector(v, 5) } }")

;; 5. head de una lista vacia
(define error_yair_5
  "GLOBALS { list<int> l = empty; }
   PROGRAM { proc main () { return head(l) } }")

;; 6. claves repetidas al crear el diccionario
(define error_yair_6
  "GLOBALS { dict<string, int> d = {\"a\" : 1, \"a\" : 2}; }
   PROGRAM { proc main () { return d } }")




























