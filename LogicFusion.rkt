#lang eopl

;; =============================================================================
;; Parte 1 – Javier.
;; Parte corregida y ajustada.
;; =============================================================================

;; Antes de empezar (Corrección de limitaciones de EOPL).
;; andmap y ormap no están en #lang eopl.
(define andmap
  (lambda (pred . listas)
    (cond
      ((null? (car listas)) #t)
      ((apply pred (map car listas))
       (apply andmap pred (map cdr listas)))
      (else #f))))

(define ormap
  (lambda (pred . listas)
    (cond
      ((null? (car listas)) #f)
      ((apply pred (map car listas)) #t)
      (else (apply ormap pred (map cdr listas))))))

;; Racket no los reconoce, tocó ponerlos a mano.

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

(define grammar-spec-logicfusion
  '(
    (program
      ("GLOBALS" "{" (arbno global-decl) "}" "PROGRAM" "{" (arbno proc-decl) "}")
      un-programa)

    ;; Tipos de variable.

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

    ;; Declaraciones de procedimientos.

    (proc-decl
      ("proc" identifier "(" (separated-list param-decl ",") ")" "{" "return" expression "}")
      proc-header-decl)

    ;; Literales.

    (expression (entero) entero-lit)
    (expression (flotante) flotante-lit)
    (expression (cadena) cadena-lit)
    (expression ("True") true-exp)
    (expression ("False") false-exp)

    ;; Identificadores.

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

    ;; BLOCK.

    (expression
      ("BLOCK" "{" expression (arbno ";" expression) "}")
      block-exp)

    ;; LOCALS: (Errores corregidos).
    (expression
      ("LOCALS" "{"
       local-decl (arbno local-decl)
       "}" "{"
       expression (arbno ";" expression)
       "}")
      locals-exp)

    ;; Estructuras de control.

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

    (expression
      ("lambda" "(" (separated-list param-decl ",") ")"
       "{" "return" expression "}")
      lambda-exp)

    ;; Operadores binarios.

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
    (binary-operator (">=") greater-equal-op)
    (binary-operator ("<=") less-equal-op)

    ;; print.

    (expression
      ("print" "(" (separated-list expression ",") ")")
      print-exp)

    ;; =========================================================================
    ;; Parte 4 – Yair: listas inmutables.

    (expression ("empty") empty-exp)
    (expression ("empty?" "(" expression ")") empty?-exp)
    (expression ("make-list" "(" (separated-list expression ",") ")") make-list-exp)
    (expression ("list?" "(" expression ")") list?-exp)
    (expression ("head" "(" expression ")") head-exp)
    (expression ("tail" "(" expression ")") tail-exp)
    (expression ("append" "(" expression "," expression ")") append-exp)
    (expression ("ref-list" "(" expression "," expression ")") ref-list-exp)
    (expression ("length" "(" expression ")") length-exp)

    ;; Vectores mutables.

    (expression ("[" (separated-list expression ",") "]") vector-lit-exp)
    (expression ("make-vector" "(" expression "," expression ")") make-vector-exp)
    (expression ("vector?" "(" expression ")") vector?-exp)
    (expression ("ref-vector" "(" expression "," expression ")") ref-vector-exp)
    (expression ("set-vector" "(" expression "," expression "," expression ")") set-vector-exp)
    (expression ("append-vector" "(" expression "," expression ")") append-vector-exp)
    (expression ("delete-val-vector" "(" expression "," expression ")") delete-val-vector-exp)
    (expression ("insert-val-vector" "(" expression "," expression "," expression ")") insert-val-vector-exp)

    ;; Diccionarios mutables.

    (dict-entry (expression ":" expression) un-dict-entry)
    (expression ("{" (separated-list dict-entry ",") "}") dict-lit-exp)
    (expression ("make-dict" "(" (separated-list dict-entry ",") ")") make-dict-exp)
    (expression ("dict?" "(" expression ")") dict?-exp)
    (expression ("ref-dict" "(" expression "," expression ")") ref-dict-exp)
    (expression ("set-dict" "(" expression "," expression "," expression ")") set-dict-exp)
    (expression ("append-dict" "(" expression "," expression "," expression ")") append-dict-exp)
    (expression ("keys-dict" "(" expression ")") keys-dict-exp)
    (expression ("values-dict" "(" expression ")") values-dict-exp)

    ;; ;; (Corrección hecha a último momento) Primitivas de cadenas.
    (expression ("longitud" "(" expression ")") longitud-exp)
    (expression ("concatenar" "(" expression "," expression ")") concatenar-exp)

    ;; ;; (Corrección hecha a último momento) Instancias SAT.
    (expression ("FNC" entero "(" (separated-list sat-clause "and") ")") sat-exp)
    (sat-clause ("(" (separated-list sat-literal "or") ")") un-sat-clause)
    (sat-literal (entero) un-sat-literal)
    (expression ("solve" "(" expression ")") solve-exp)
  )
)

;; ===========================================================================
;; 3. Datatypes y parser (DEJAR QUIEEEEETO).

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
;; Parte 2 – Mafe.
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

;; 2. Valores expresados.

(define-datatype exp-val exp-val?

  (num-val
   (val number?))

  (bool-val
   (val boolean?))

  (string-val
   (val string?))

  (proc-val
   (params (list-of param-decl?))
   (body expression?)
   (saved-env environment?))

  (void-val)

  (dict-val (celda_dict vector?))
  (list-val (component (list-of exp-val?)))
  (vector-val (elegir_celda vector?))

  ;; SAT: cláusulas es list? para que EOPL genere los predicados. Cuidado con moverlo.
  (sat-val
   (n-vars number?)
   (clausulas list?))
)
;; 3. Tipos.

(define type-spec->symbol
  (lambda (type)
    (cases type-spec type
      (int-type () 'int)
      (float-type () 'float)
      (string-type () 'string)
      (bool-type () 'bool)
      (void-type () 'void)
      (sat-type () 'sat)
      (list-type (inner) (list 'list (type-spec->symbol inner)))
      (vector-type (inner) (list 'vector (type-spec->symbol inner)))
      (dict-type (key-type value-type)
        (list 'dict
              (type-spec->symbol key-type)
              (type-spec->symbol value-type)))
      (proc-type () 'proc))))

;; 4. Verificación de tipos.

;; Por alguna extraña razón, en este punto no procesó condicionales.
;; Se trabajó todo con cases.
(define check-type-compat
  (lambda (expected-type val)
    (let ((type-sym
           (if (type-spec? expected-type)
               (type-spec->symbol expected-type)
               expected-type)))
      (cond

        ((eqv? type-sym 'void) #t)

        ((eqv? type-sym 'int)
         (cases exp-val val
           (num-val (n) (integer? n))
           (bool-val (b) #f)
           (string-val (s) #f)
           (proc-val (p b e) #f)
           (void-val () #f)
           (dict-val (c) #f)
           (list-val (c) #f)
           (vector-val (c) #f)
           (sat-val (n c) #f)))

        ((eqv? type-sym 'float)
         (cases exp-val val
           (num-val (n) (real? n))
           (bool-val (b) #f)
           (string-val (s) #f)
           (proc-val (p b e) #f)
           (void-val () #f)
           (dict-val (c) #f)
           (list-val (c) #f)
           (vector-val (c) #f)
           (sat-val (n c) #f)))

        ((eqv? type-sym 'string)
         (cases exp-val val
           (num-val (n) #f)
           (bool-val (b) #f)
           (string-val (s) #t)
           (proc-val (p b e) #f)
           (void-val () #f)
           (dict-val (c) #f)
           (list-val (c) #f)
           (vector-val (c) #f)
           (sat-val (n c) #f)))

        ((eqv? type-sym 'bool)
         (cases exp-val val
           (num-val (n) #f)
           (bool-val (b) #t)
           (string-val (s) #f)
           (proc-val (p b e) #f)
           (void-val () #f)
           (dict-val (c) #f)
           (list-val (c) #f)
           (vector-val (c) #f)
           (sat-val (n c) #f)))

        ((eqv? type-sym 'proc)
         (cases exp-val val
           (num-val (n) #f)
           (bool-val (b) #f)
           (string-val (s) #f)
           (proc-val (p b e) #t)
           (void-val () #f)
           (dict-val (c) #f)
           (list-val (c) #f)
           (vector-val (c) #f)
           (sat-val (n c) #f)))

        ((eqv? type-sym 'sat)
         (cases exp-val val
           (num-val (n) #f)
           (bool-val (b) #f)
           (string-val (s) #f)
           (proc-val (p b e) #f)
           (void-val () #f)
           (dict-val (c) #f)
           (list-val (c) #f)
           (vector-val (c) #f)
           (sat-val (n c) #t)))

        ((pair? type-sym)
         (verificar_tipo_compuesto type-sym val))

        (else #t)))))

;; 5. Auxiliares de ambientes.

(define list-index
  (lambda (pred ls)
    (cond
      ((null? ls) #f)
      ((pred (car ls)) 0)
      (else
       (let ((result (list-index pred (cdr ls))))
         (if (number? result) (+ result 1) #f))))))

(define list-find-position
  (lambda (sym los)
    (list-index (lambda (s) (eqv? s sym)) los)))

(define extend-env
  (lambda (id ref type mutable? env)
    (extended-env-record
     (list id) (list ref) (list type) (list mutable?) env)))

(define apply-env-ref
  (lambda (env search-var)
    (cases environment env
      (empty-env-record ()
        (eopl:error 'apply-env-ref
                    "Variable no declarada en el alcance: ~s" search-var))
      (extended-env-record
       (syms refs types mutables amb-padre)
       (let ((pos (list-find-position search-var syms)))
         (if (number? pos)
             (list (list-ref refs pos)
                   (list-ref types pos)
                   (list-ref mutables pos))
             (apply-env-ref amb-padre search-var)))))))

(define lookup-var-val
  (lambda (env search-var)
    (let ((binding (apply-env-ref env search-var)))
      (vector-ref (car binding) 0))))

;; helpers de param-decl.
(define get-param-id
  (lambda (pd)
    (cases param-decl pd
      (un-param-decl (type id) id))))

(define get-param-type
  (lambda (pd)
    (cases param-decl pd
      (un-param-decl (type id) type))))

(define get-param-symbols
  (lambda (params)
    (map get-param-id params)))

;; 6. Evaluación de mutables.

(define eval-assign
  (lambda (id-sym expr env)
    (let ((binding (apply-env-ref env id-sym)))
      (let ((ref (car binding))
            (type (cadr binding))
            (mutable? (caddr binding)))
        (if (not mutable?)
            (eopl:error 'eval-assign
                        "No se puede modificar la constante inmutable: ~s" id-sym)
            (let ((val (eval-expression expr env)))
              (if (check-type-compat type val)
                  (begin (vector-set! ref 0 val) val)
                  (eopl:error 'eval-assign
                              "Error de tipo: valor incompatible para la variable ~s"
                              id-sym))))))))

;; 7. Declaraciones globales.

(define eval-global-decls
  (lambda (decls env)
    (if (null? decls)
        env
        (let ((decl (car decls)))
          (let ((new-env
                 (cases global-decl decl

                   (var-global-decl (type id expr)
                     (let ((val (eval-expression expr env)))
                       (if (check-type-compat type val)
                           (extend-env id (vector val) type #t env)
                           (eopl:error 'eval-global-decls
                                       "Error de tipo en variable global: ~s" id))))

                   (const-global-decl (type id expr)
                     (let ((val (eval-expression expr env)))
                       (if (check-type-compat type val)
                           (extend-env id (vector val) type #f env)
                           (eopl:error 'eval-global-decls
                                       "Error de tipo en constante global: ~s" id))))

                   (proc-global-decl (id params body)
                     (let* ((ref (vector #f))
                            (new-env (extend-env id ref 'proc #t env))
                            ;; params completos (Ojo, marcó error. Revisar).
                            (proc (proc-val params body new-env)))
                       (vector-set! ref 0 proc)
                       new-env)))))
            (eval-global-decls (cdr decls) new-env))))))

;; 8. Declaraciones locales.

(define eval-local-decl
  (lambda (decl env)
    (cases local-decl decl

      (var-local-decl (type id expr)
        (let ((val (eval-expression expr env)))
          (if (check-type-compat type val)
              (extend-env id (vector val) type #t env)
              (eopl:error 'eval-local-decl
                          "Error de tipo en declaracion local: ~s" id))))

      (const-local-decl (type id expr)
        (let ((val (eval-expression expr env)))
          (if (check-type-compat type val)
              (extend-env id (vector val) type #f env)
              (eopl:error 'eval-local-decl
                          "Error de tipo en constante local: ~s" id))))

      (proc-local-decl (id params body)
        (let* ((ref (vector #f))
               (new-env (extend-env id ref 'proc #t env))
               ;; params completos (Ojo, marcó error).
               (proc (proc-val params body new-env)))
          (vector-set! ref 0 proc)
          new-env)))))

;; 9. Secuencias y bloques.

(define eval-expression-sequence
  (lambda (exps env)
    (cond
      ((null? exps) (void-val))
      ((null? (cdr exps)) (eval-expression (car exps) env))
      (else
       (begin
         (eval-expression (car exps) env)
         (eval-expression-sequence (cdr exps) env))))))

(define eval-locals-exp
  (lambda (decls exps env)
    (let loop ((rest-decls decls)
               (current-env env))
      (if (null? rest-decls)
          (eval-expression-sequence exps current-env)
          (loop (cdr rest-decls)
                (eval-local-decl (car rest-decls) current-env))))))

;; 10. Aplicación de procedimientos.

(define apply-procedure
  (lambda (proc args)
    (cases exp-val proc
      (proc-val (params body saved-env)
        (if (= (length params) (length args))
            (let* ((param-syms  (map get-param-id params))
                   (param-types (map get-param-type params))
                   (refs        (map (lambda (arg) (vector arg)) args))
                   (mutables    (map (lambda (p) #t) params)))
              (for-each
               (lambda (ptype aval)
                 (when (not (check-type-compat ptype aval))
                   (eopl:error 'apply-procedure
                               "Error de tipo en argumento: se esperaba ~s"
                               (type-spec->symbol ptype))))
               param-types args)
              (let ((new-env
                     (extended-env-record
                      param-syms refs param-types mutables saved-env)))
                (eval-expression body new-env)))
            (eopl:error 'apply-procedure
                        "Numero incorrecto de argumentos para la función.")))
      
      ;; Enumerar TODOS los constructores.
      
      (num-val (n)
        (eopl:error 'apply-procedure
                    "Intento de aplicar un valor no funcional: ~s" proc))
      (bool-val (b)
        (eopl:error 'apply-procedure
                    "Intento de aplicar un valor no funcional: ~s" proc))
      (string-val (s)
        (eopl:error 'apply-procedure
                    "Intento de aplicar un valor no funcional: ~s" proc))
      (void-val ()
        (eopl:error 'apply-procedure
                    "Intento de aplicar un valor no funcional: ~s" proc))
      (dict-val (c)
        (eopl:error 'apply-procedure
                    "Intento de aplicar un valor no funcional: ~s" proc))
      (list-val (c)
        (eopl:error 'apply-procedure
                    "Intento de aplicar un valor no funcional: ~s" proc))
      (vector-val (c)
        (eopl:error 'apply-procedure
                    "Intento de aplicar un valor no funcional: ~s" proc))
      (sat-val (n c)
        (eopl:error 'apply-procedure
                    "Intento de aplicar un valor no funcional: ~s" proc)))))

;; 11. Auxiliares numéricos y booleanos.

(define expval->number
  (lambda (val)
    (cases exp-val val
      (num-val (n) n)
      (else (eopl:error 'expval->number "Se esperaba un valor numérico, ojo.")))))

(define expval->boolean
  (lambda (val)
    (cases exp-val val
      (bool-val (b) b)
      (else (eopl:error 'expval->boolean "Se esperaba un valor booleano.")))))

;; 12. Conversión a string.

(define exp-val->string
  (lambda (val)
    (cases exp-val val

      (num-val (n) (number->string n))
      (bool-val (b) (if b "True" "False"))
      (string-val (s) s)
      (proc-val (params body env) "#<procedimiento>")
      (void-val () "void")

      (list-val (component)
        (string-append "(" (juntar-textos (map exp-val->string component) " ") ")"))

      (vector-val (celda)
        (string-append "["
                       (juntar-textos
                        (map exp-val->string (vector-ref celda 0)) ", ")
                       "]"))

      (dict-val (celda)
        (string-append "{"
                       (juntar-textos
                        (map (lambda (pareja)
                               (string-append (exp-val->string (car pareja)) ": "
                                              (exp-val->string (cdr pareja))))
                             (vector-ref celda 0))
                        ", ")
                       "}"))

      ;; SAT (REVISAR, no garantizo correctitud).
      (sat-val (n clausulas)
        (string-append
         "FNC " (number->string n) " ("
         (juntar-textos
          (map (lambda (cl)
                 (string-append "("
                                (juntar-textos (map number->string cl) " or ")
                                ")"))
               clausulas)
          " and ")
         ")")))))

;; Flujo de control.

(define valor-para-condicion
  (lambda (val)
    (cases exp-val val
      (num-val (n) n)
      (bool-val (b) (if b 1 0))
      (else 1))))

(define true-value?
  (lambda (val)
    (not (zero? (valor-para-condicion val)))))

(define eval-if
  (lambda (cond-exp then-exps else-exps env)
    (if (true-value? (eval-expression cond-exp env))
        (eval-expression-sequence then-exps env)
        (eval-expression-sequence else-exps env))))

(define eval-switch
  (lambda (disc-val clausulas default-exp env)
    (if (null? clausulas)
        (eval-expression default-exp env)
        (cases switch-case (car clausulas)
          (un-case (exp body)
            (if (valores-iguales? disc-val (eval-expression exp env))
                (eval-expression body env)
                (eval-switch disc-val (cdr clausulas) default-exp env)))))))

;; Por alguna extraña razón no está agarrando los condicionales. Toca ponerlo a mano.
(define valores-iguales?
  (lambda (v1 v2)
    (cases exp-val v1
      (num-val (n1)
        (cases exp-val v2
          (num-val (n2) (= n1 n2))
          (bool-val (b) #f)
          (string-val (s) #f)
          (proc-val (p b e) #f)
          (void-val () #f)
          (dict-val (c) #f)
          (list-val (c) #f)
          (vector-val (c) #f)
          (sat-val (n c) #f)))
      (bool-val (b1)
        (cases exp-val v2
          (num-val (n) #f)
          (bool-val (b2) (eq? b1 b2))
          (string-val (s) #f)
          (proc-val (p b e) #f)
          (void-val () #f)
          (dict-val (c) #f)
          (list-val (c) #f)
          (vector-val (c) #f)
          (sat-val (n c) #f)))
      (string-val (s1)
        (cases exp-val v2
          (num-val (n) #f)
          (bool-val (b) #f)
          (string-val (s2) (string=? s1 s2))
          (proc-val (p b e) #f)
          (void-val () #f)
          (dict-val (c) #f)
          (list-val (c) #f)
          (vector-val (c) #f)
          (sat-val (n c) #f)))
      (proc-val (p1 b1 e1)
        (cases exp-val v2
          (num-val (n) #f)
          (bool-val (b) #f)
          (string-val (s) #f)
          (proc-val (p2 b2 e2) (eq? v1 v2))
          (void-val () #f)
          (dict-val (c) #f)
          (list-val (c) #f)
          (vector-val (c) #f)
          (sat-val (n c) #f)))
      (void-val ()
        (cases exp-val v2
          (num-val (n) #f)
          (bool-val (b) #f)
          (string-val (s) #f)
          (proc-val (p b e) #f)
          (void-val () #t)
          (dict-val (c) #f)
          (list-val (c) #f)
          (vector-val (c) #f)
          (sat-val (n c) #f)))
      (dict-val (c1)
        (cases exp-val v2
          (num-val (n) #f)
          (bool-val (b) #f)
          (string-val (s) #f)
          (proc-val (p b e) #f)
          (void-val () #f)
          (dict-val (c2)
            (let ((p1 (vector-ref c1 0))
                  (p2 (vector-ref c2 0)))
              (and (= (length p1) (length p2))
                   (andmap (lambda (par)
                             (let ((otro (buscar-pareja p2 (car par))))
                               (and otro (valores-iguales? (cdr par) (cdr otro)))))
                           p1))))
          (list-val (c) #f)
          (vector-val (c) #f)
          (sat-val (n c) #f)))
      (list-val (c1)
        (cases exp-val v2
          (num-val (n) #f)
          (bool-val (b) #f)
          (string-val (s) #f)
          (proc-val (p b e) #f)
          (void-val () #f)
          (dict-val (c) #f)
          (list-val (c2)
            (and (= (length c1) (length c2))
                 (andmap valores-iguales? c1 c2)))
          (vector-val (c) #f)
          (sat-val (n c) #f)))
      (vector-val (c1)
        (cases exp-val v2
          (num-val (n) #f)
          (bool-val (b) #f)
          (string-val (s) #f)
          (proc-val (p b e) #f)
          (void-val () #f)
          (dict-val (c) #f)
          (list-val (c) #f)
          (vector-val (c2)
            (let ((e1 (vector-ref c1 0))
                  (e2 (vector-ref c2 0)))
              (and (= (length e1) (length e2))
                   (andmap valores-iguales? e1 e2))))
          (sat-val (n c) #f)))
      (sat-val (n1 c1)
        (cases exp-val v2
          (num-val (n) #f)
          (bool-val (b) #f)
          (string-val (s) #f)
          (proc-val (p b e) #f)
          (void-val () #f)
          (dict-val (c) #f)
          (list-val (c) #f)
          (vector-val (c) #f)
          (sat-val (n2 c2)
            (and (= n1 n2) (equal? c1 c2))))))))

(define eval-while
  (lambda (cond-exp body-exps env)
    (if (true-value? (eval-expression cond-exp env))
        (begin
          (eval-expression-sequence body-exps env)
          (eval-while cond-exp body-exps env))
        (void-val))))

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

;; ==========================================================================
;; 13. Evaluación de expresiones.

(define eval-expression
  (lambda (exp env)

    (cases expression exp

      (entero-lit (n) (num-val n))
      (flotante-lit (n) (num-val n))
      (cadena-lit (s) (string-val s))
      (true-exp () (bool-val #t))
      (false-exp () (bool-val #f))

      (identifier-exp (id tail)
        (cases identifier-tail tail
          (variable-tail () (lookup-var-val env id))
          (assign-tail (expr) (eval-assign id expr env))
          (call-tail (args)
            (let ((proc (lookup-var-val env id))
                  (arg-vals (map (lambda (arg) (eval-expression arg env)) args)))
              (apply-procedure proc arg-vals)))))

      (block-exp (first-exp rest-exps)
        (eval-expression-sequence (cons first-exp rest-exps) env))

      (locals-exp (primera-decl resto-decls first-exp rest-exps)
  (eval-locals-exp (cons primera-decl resto-decls)
                   (cons first-exp rest-exps)
                   env))

      (if-exp (cond-exp then-exp then-rest else-exp else-rest)
        (eval-if cond-exp
                 (cons then-exp then-rest)
                 (cons else-exp else-rest)
                 env))

      (switch-exp (disc-exp clausulas def)
        (let ((disc-val (eval-expression disc-exp env)))
          (cases switch-default def
            (un-default (default-exp)
              (eval-switch disc-val clausulas default-exp env)))))

      (while-exp (cond-exp first-exp rest-exps)
        (eval-while cond-exp (cons first-exp rest-exps) env))

      (for-exp (init-exp cond-exp update-exp first-exp rest-exps)
        (eval-for init-exp cond-exp update-exp
                  (cons first-exp rest-exps) env))

      ;; lambda guarda param-decl.
      (lambda-exp (params body)
        (proc-val params body env))

      (binary-exp (left operator right)
        (let ((left-val (eval-expression left env))
              (right-val (eval-expression right env)))
          (cases binary-operator operator
            (plus-op ()
              (num-val (+ (expval->number left-val) (expval->number right-val))))
            (minus-op ()
              (num-val (- (expval->number left-val) (expval->number right-val))))
            (times-op ()
              (num-val (* (expval->number left-val) (expval->number right-val))))
            (divide-op ()
              (let ((denominator (expval->number right-val)))
                (if (zero? denominator)
                    (eopl:error 'eval-expression
                                "No puedes dividir entre cero, u silly.")
                    (num-val (/ (expval->number left-val) denominator)))))
            (equal-op ()
              (bool-val (valores-iguales? left-val right-val)))
            (not-equal-op ()
              (bool-val (not (valores-iguales? left-val right-val))))
            (greater-op ()
              (bool-val (> (expval->number left-val) (expval->number right-val))))
            (less-op ()
              (bool-val (< (expval->number left-val) (expval->number right-val))))
            (greater-equal-op ()
              (bool-val (>= (expval->number left-val) (expval->number right-val))))
            (less-equal-op ()
              (bool-val (<= (expval->number left-val) (expval->number right-val)))))))

      (print-exp (args)
        (let ((vals (map (lambda (arg) (eval-expression arg env)) args)))
          (for-each
           (lambda (val)
             (display (exp-val->string val))
             (display " "))
           vals)
          (newline)
          (if (null? vals) (void-val) (car (reverse vals)))))

      ;; =========================================================================
      ;; Parte 4 – Yair: listas.

      (empty-exp () (list-val '()))

      ;; paréntesis corregidos.
      (empty?-exp (l)
        (bool-val (null? (expval->lista (eval-expression l env) 'empty?))))

      (make-list-exp (args)
        (list-val (map (lambda (arg) (eval-expression arg env)) args)))

      ;; sin else en cases.
      (list?-exp (li)
        (let ((v (eval-expression li env)))
          (cases exp-val v
            (list-val (component) (bool-val #t))
            (num-val (n) (bool-val #f))
            (bool-val (b) (bool-val #f))
            (string-val (s) (bool-val #f))
            (proc-val (p b e) (bool-val #f))
            (void-val () (bool-val #f))
            (vector-val (c) (bool-val #f))
            (dict-val (c) (bool-val #f))
            (sat-val (n c) (bool-val #f)))))

      (head-exp (l)
        (let ((elemento (expval->lista (eval-expression l env) 'head)))
          (if (null? elemento)
              (eopl:error 'head "La lista esta vacia")
              (car elemento))))

      (tail-exp (l)
        (let ((elemento (expval->lista (eval-expression l env) 'tail)))
          (if (null? elemento)
              (eopl:error 'tail "La lista esta vacia")
              (list-val (cdr elemento)))))

      (append-exp (l1 l2)
        (list-val
         (append (expval->lista (eval-expression l1 env) 'append)
                 (expval->lista (eval-expression l2 env) 'append))))

      ;; ;; (Corrección hecha a último momento) let corregido.
      (ref-list-exp (l pos)
        (let ((elemento (expval->lista (eval-expression l env) 'ref-list))
              (i (expval->number (eval-expression pos env))))
          (if (and (integer? i) (>= i 0) (< i (length elemento)))
              (list-ref elemento i)
              (eopl:error 'ref-list
                          "Posicion invalida: ~s (la lista tiene ~s elementos)"
                          i (length elemento)))))

      ;; sin else en cases.
      (length-exp (l)
        (let ((val (eval-expression l env)))
          (cases exp-val val
            (vector-val (celda) (num-val (length (vector-ref celda 0))))
            (list-val (component) (num-val (length component)))
            (num-val (n) (eopl:error 'length "Se esperaba lista o vector"))
            (bool-val (b) (eopl:error 'length "Se esperaba lista o vector"))
            (string-val (s) (eopl:error 'length "Se esperaba lista o vector"))
            (proc-val (p b e) (eopl:error 'length "Se esperaba lista o vector"))
            (void-val () (eopl:error 'length "Se esperaba lista o vector"))
            (dict-val (c) (eopl:error 'length "Se esperaba lista o vector"))
            (sat-val (n c) (eopl:error 'length "Se esperaba lista o vector")))))

      ;; =========================================================================
      ;; Parte 4 – Yair: vectores.

      (vector-lit-exp (args)
        (nuevo-vector (map (lambda (arg) (eval-expression arg env)) args)))

      (make-vector-exp (n v)
        (nuevo-vector (repetir (expval->number (eval-expression n env))
                               (eval-expression v env))))

      (vector?-exp (x)
        (let ((v (eval-expression x env)))
          (cases exp-val v
            (vector-val (celda) (bool-val #t))
            (num-val (n) (bool-val #f))
            (bool-val (b) (bool-val #f))
            (string-val (s) (bool-val #f))
            (proc-val (p b e) (bool-val #f))
            (void-val () (bool-val #f))
            (list-val (c) (bool-val #f))
            (dict-val (c) (bool-val #f))
            (sat-val (n c) (bool-val #f)))))

      (ref-vector-exp (v pos)
        (let ((celda (sacar-celda (eval-expression v env) 'ref-vector))
              (i (expval->number (eval-expression pos env))))
          (revisar-posicion 'ref-vector i (length (vector-ref celda 0)))
          (list-ref (vector-ref celda 0) i)))

      (set-vector-exp (v pos x)
        (let ((celda (sacar-celda (eval-expression v env) 'set-vector))
              (i (expval->number (eval-expression pos env)))
              (nuevo (eval-expression x env)))
          (revisar-posicion 'set-vector i (length (vector-ref celda 0)))
          (revisar-tipo 'set-vector (vector-ref celda 1) nuevo)
          (vector-set! celda 0 (cambiar-en (vector-ref celda 0) i nuevo))
          (vector-val celda)))

      (append-vector-exp (v x)
        (let ((celda (sacar-celda (eval-expression v env) 'append-vector))
              (nuevo (eval-expression x env)))
          (revisar-tipo 'append-vector (vector-ref celda 1) nuevo)
          (vector-set! celda 0 (append (vector-ref celda 0) (list nuevo)))
          (vector-val celda)))

      (delete-val-vector-exp (v pos)
        (let ((celda (sacar-celda (eval-expression v env) 'delete-val-vector))
              (i (expval->number (eval-expression pos env))))
          (revisar-posicion 'delete-val-vector i (length (vector-ref celda 0)))
          (vector-set! celda 0 (quitar-en (vector-ref celda 0) i))
          (vector-val celda)))

      (insert-val-vector-exp (v x pos)
        (let ((celda (sacar-celda (eval-expression v env) 'insert-val-vector))
              (nuevo (eval-expression x env))
              (i (expval->number (eval-expression pos env))))
          (revisar-posicion 'insert-val-vector i (+ (length (vector-ref celda 0)) 1))
          (revisar-tipo 'insert-val-vector (vector-ref celda 1) nuevo)
          (vector-set! celda 0 (meter-en (vector-ref celda 0) nuevo i))
          (vector-val celda)))

      ;; =========================================================================
      ;; Parte 4 – Yair: diccionarios.

      (dict-lit-exp (entradas)
        (nuevo-dict (evaluar-parejas entradas env)))

      (make-dict-exp (entradas)
        (nuevo-dict (evaluar-parejas entradas env)))

      (dict?-exp (x)
        (let ((v (eval-expression x env)))
          (cases exp-val v
            (dict-val (celda) (bool-val #t))
            (num-val (n) (bool-val #f))
            (bool-val (b) (bool-val #f))
            (string-val (s) (bool-val #f))
            (proc-val (p b e) (bool-val #f))
            (void-val () (bool-val #f))
            (list-val (c) (bool-val #f))
            (vector-val (c) (bool-val #f))
            (sat-val (n c) (bool-val #f)))))

      (ref-dict-exp (d k)
        (let* ((celda (sacar-celda-dict (eval-expression d env) 'ref-dict))
               (clave (eval-expression k env))
               (pareja (buscar-pareja (vector-ref celda 0) clave)))
          (if pareja
              (cdr pareja)
              (eopl:error 'ref-dict "La clave ~a no existe" (exp-val->string clave)))))

      (set-dict-exp (d k v)
        (let* ((celda (sacar-celda-dict (eval-expression d env) 'set-dict))
               (clave (eval-expression k env))
               (nuevo (eval-expression v env)))
          (revisar-tipo 'set-dict (vector-ref celda 2) nuevo)
          (if (buscar-pareja (vector-ref celda 0) clave)
              (begin
                (vector-set! celda 0 (cambiar-valor (vector-ref celda 0) clave nuevo))
                (dict-val celda))
              (eopl:error 'set-dict
                          "La clave ~a no existe, para agregarla use append-dict"
                          (exp-val->string clave)))))

      (append-dict-exp (d k v)
        (let* ((celda (sacar-celda-dict (eval-expression d env) 'append-dict))
               (clave (eval-expression k env))
               (nuevo (eval-expression v env)))
          (if (buscar-pareja (vector-ref celda 0) clave)
              (eopl:error 'append-dict
                          "La clave ~a ya existe, para cambiarla use set-dict"
                          (exp-val->string clave))
              (begin
                (revisar-tipo 'append-dict (vector-ref celda 1) clave)
                (revisar-tipo 'append-dict (vector-ref celda 2) nuevo)
                (vector-set! celda 0
                             (append (vector-ref celda 0) (list (cons clave nuevo))))
                (dict-val celda)))))

      (keys-dict-exp (d)
        (list-val
         (map car (vector-ref (sacar-celda-dict (eval-expression d env) 'keys-dict) 0))))

      (values-dict-exp (d)
        (list-val
         (map cdr (vector-ref (sacar-celda-dict (eval-expression d env) 'values-dict) 0))))

      ;; =========================================================================
      ;; Srings (REVISAR).

      (longitud-exp (s)
        (let ((v (eval-expression s env)))
          (cases exp-val v
            (string-val (str) (num-val (string-length str)))
            (num-val (n) (eopl:error 'longitud "Se esperaba un string"))
            (bool-val (b) (eopl:error 'longitud "Se esperaba un string"))
            (proc-val (p b e) (eopl:error 'longitud "Se esperaba un string"))
            (void-val () (eopl:error 'longitud "Se esperaba un string"))
            (list-val (c) (eopl:error 'longitud "Se esperaba un string"))
            (vector-val (c) (eopl:error 'longitud "Se esperaba un string"))
            (dict-val (c) (eopl:error 'longitud "Se esperaba un string"))
            (sat-val (n c) (eopl:error 'longitud "Se esperaba un string")))))

      (concatenar-exp (a b)
        (let ((va (eval-expression a env))
              (vb (eval-expression b env)))
          (cases exp-val va
            (string-val (s1)
              (cases exp-val vb
                (string-val (s2) (string-val (string-append s1 s2)))
                (num-val (n) (eopl:error 'concatenar "Se esperaba un string"))
                (bool-val (x) (eopl:error 'concatenar "Se esperaba un string"))
                (proc-val (p b e) (eopl:error 'concatenar "Se esperaba un string"))
                (void-val () (eopl:error 'concatenar "Se esperaba un string"))
                (list-val (c) (eopl:error 'concatenar "Se esperaba un string"))
                (vector-val (c) (eopl:error 'concatenar "Se esperaba un string"))
                (dict-val (c) (eopl:error 'concatenar "Se esperaba un string"))
                (sat-val (n c) (eopl:error 'concatenar "Se esperaba un string"))))
            (num-val (n) (eopl:error 'concatenar "Se esperaba un string"))
            (bool-val (x) (eopl:error 'concatenar "Se esperaba un string"))
            (proc-val (p b e) (eopl:error 'concatenar "Se esperaba un string"))
            (void-val () (eopl:error 'concatenar "Se esperaba un string"))
            (list-val (c) (eopl:error 'concatenar "Se esperaba un string"))
            (vector-val (c) (eopl:error 'concatenar "Se esperaba un string"))
            (dict-val (c) (eopl:error 'concatenar "Se esperaba un string"))
            (sat-val (n c) (eopl:error 'concatenar "Se esperaba un string")))))

      ;; =========================================================================
      ;; SAT.

      (sat-exp (n clausulas)
        (let ((cls (map (lambda (cl)
                          (cases sat-clause cl
                            (un-sat-clause (lits)
                              (map (lambda (lit)
                                     (cases sat-literal lit
                                       (un-sat-literal (e)
                                         (expval->number (eval-expression e env)))))
                                   lits))))
                        clausulas)))
          (if (or (not (integer? n)) (<= n 0))
              (eopl:error 'sat-exp "El número de variables debe ser entero positivo")
              (begin
                (for-each
                 (lambda (cl)
   (when (null? cl)
     (eopl:error 'sat-exp
                 "Cada cláusula debe tener al menos un literal"))
   (for-each
    (lambda (lit)
      (when (or (not (integer? lit)) (= lit 0) (> (abs lit) n))
        (eopl:error 'sat-exp
                    "Literal ~s fuera de rango (1..~s)" lit n)))
    cl))
 cls)
                (sat-val n cls)))))

      (solve-exp (inst)
        (let ((v (eval-expression inst env)))
          (cases exp-val v
            (sat-val (n clausulas)
              (let ((solucion (buscar-solucion n clausulas)))
                (if solucion
                    (begin
                      (display "(satisfactible (")
                      (for-each
                       (lambda (b)
                         (display (if b "True" "False"))
                         (display " "))
                       solucion)
                      (display "))")
                      (newline)
                      (void-val))
                    (begin
                      (display "(insatisfactible ())")
                      (newline)
                      (void-val)))))
            (num-val (x) (eopl:error 'solve "Se esperaba una instancia SAT"))
            (bool-val (x) (eopl:error 'solve "Se esperaba una instancia SAT"))
            (string-val (x) (eopl:error 'solve "Se esperaba una instancia SAT"))
            (proc-val (p b e) (eopl:error 'solve "Se esperaba una instancia SAT"))
            (void-val () (eopl:error 'solve "Se esperaba una instancia SAT"))
            (list-val (c) (eopl:error 'solve "Se esperaba una instancia SAT"))
            (vector-val (c) (eopl:error 'solve "Se esperaba una instancia SAT"))
            (dict-val (c) (eopl:error 'solve "Se esperaba una instancia SAT")))))
      )))

;; =========================================================================
;; 14. Procedimientos del PROGRAM.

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
              (vector-set! (car binding) 0
                           (proc-val params body env))
              (llenar-procs (cdr decls) env)))))))

(define eval-proc-decls
  (lambda (decls env)
    (if (null? decls)
        env
        (let ((new-env (reservar-procs decls env)))
          (llenar-procs decls new-env)
          new-env))))

;; ===========================================================================
;; 15. Ejecución.

(define run-program
  (lambda (parsed-program)
    (cases program parsed-program
      (un-programa (global-decls proc-decls)
        (let* ((global-env (eval-global-decls global-decls (empty-env)))
               (program-env (eval-proc-decls proc-decls global-env)))
          (let ((main-proc (lookup-var-val program-env 'main)))
            (apply-procedure main-proc '())))))))

;; ==========================================================================
;; 16. Ejecución desde string.

(define execute-logicfusion
  (lambda (source-code)
    (run-program (scan&parse source-code))))

;; =========================================================================
;; Auxiliares Parte 4 – Yair.

(define juntar-textos
  (lambda (cadenas sep)
    (cond
      ((null? cadenas) "")
      ((null? (cdr cadenas)) (car cadenas))
      (else (string-append (car cadenas) sep
                           (juntar-textos (cdr cadenas) sep))))))

(define expval->lista
  (lambda (val nombre)
    (cases exp-val val
      (list-val (component) component)
      (else (eopl:error nombre
                        "Se esperaba una lista y el resultado fue : ~s"
                        (exp-val->string val))))))

(define compatibilidad?
  (lambda (tipo valores)
    (cond
      ((null? valores) #t)
      ((check-type-compat tipo (car valores))
       (compatibilidad? tipo (cdr valores)))
      (else #f))))

(define verificar_tipo_compuesto
  (lambda (type_sym val)
    (cond
      ((eqv? (car type_sym) 'list)
       (cases exp-val val
         (list-val (component)
           (compatibilidad? (cadr type_sym) component))
         (else #f)))
      ((eqv? (car type_sym) 'vector)
       (cases exp-val val
         (vector-val (celda)
           (marcar-tipo celda (cadr type_sym)))
         (else #f)))
      ((eqv? (car type_sym) 'dict)
       (cases exp-val val
         (dict-val (celda)
           (marcar-tipo-dict celda (cadr type_sym) (caddr type_sym)))
         (else #f)))
      (else #t))))

;; Vectores.

(define nuevo-vector
  (lambda (elementos)
    (vector-val (vector elementos 'sin-tipo))))

(define repetir
  (lambda (n v)
    (if (<= n 0)
        '()
        (cons v (repetir (- n 1) v)))))

(define sacar-celda
  (lambda (val nombre)
    (cases exp-val val
      (vector-val (celda) celda)
      (else (eopl:error nombre
                        "Se esperaba un vector y el resultado fue : ~s"
                        (exp-val->string val))))))

(define revisar-posicion
  (lambda (nombre i limite)
    (if (and (integer? i) (>= i 0) (< i limite))
        #t
        (eopl:error nombre "Posicion invalida: ~s (el limite es ~s)" i limite))))

(define cambiar-en
  (lambda (ls i v)
    (if (zero? i)
        (cons v (cdr ls))
        (cons (car ls) (cambiar-en (cdr ls) (- i 1) v)))))

(define quitar-en
  (lambda (ls i)
    (if (zero? i)
        (cdr ls)
        (cons (car ls) (quitar-en (cdr ls) (- i 1))))))

(define meter-en
  (lambda (ls v i)
    (if (zero? i)
        (cons v ls)
        (cons (car ls) (meter-en (cdr ls) v (- i 1))))))

(define marcar-tipo
  (lambda (celda tipo)
    (let ((tipo-actual (vector-ref celda 1)))
      (cond
        ((eqv? tipo-actual 'sin-tipo)
         (if (compatibilidad? tipo (vector-ref celda 0))
             (begin (vector-set! celda 1 tipo) #t)
             #f))
        ((equal? tipo-actual tipo) #t)
        ((eqv? tipo 'void) #t)
        (else #f)))))

(define revisar-tipo
  (lambda (nombre tipo nuevo)
    (if (or (eqv? tipo 'sin-tipo)
            (eqv? tipo 'void)
            (check-type-compat tipo nuevo))
        #t
        (eopl:error nombre "Error de tipo: ~a no es de tipo ~a"
                    (exp-val->string nuevo) tipo))))

;; Diccionarios.

(define evaluar-parejas
  (lambda (entradas env)
    (map (lambda (entrada)
           (cases dict-entry entrada
             (un-dict-entry (k v)
               (cons (eval-expression k env)
                     (eval-expression v env)))))
         entradas)))

(define buscar-pareja
  (lambda (parejas clave)
    (cond
      ((null? parejas) #f)
      ((valores-iguales? (car (car parejas)) clave) (car parejas))
      (else (buscar-pareja (cdr parejas) clave)))))

(define revisar-repetidas
  (lambda (parejas vistas)
    (cond
      ((null? parejas) #t)
      ((buscar-pareja vistas (car (car parejas)))
       (eopl:error 'dict "Clave repetida: ~a"
                   (exp-val->string (car (car parejas)))))
      (else (revisar-repetidas (cdr parejas) (cons (car parejas) vistas))))))

(define nuevo-dict
  (lambda (parejas)
    (revisar-repetidas parejas '())
    (dict-val (vector parejas 'sin-tipo 'sin-tipo))))

(define sacar-celda-dict
  (lambda (val nombre)
    (cases exp-val val
      (dict-val (celda) celda)
      (else (eopl:error nombre
                        "Se esperaba un diccionario y el resultado fue : ~s"
                        (exp-val->string val))))))

(define cambiar-valor
  (lambda (parejas clave nuevo)
    (map (lambda (pareja)
           (if (valores-iguales? (car pareja) clave)
               (cons (car pareja) nuevo)
               pareja))
         parejas)))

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

;; =============================================================================
;; SAT – búsqueda exhaustiva.

(define buscar-solucion
  (lambda (n clausulas)
    (let loop ((k 0))
      (if (>= k (expt 2 n))
          #f
          (let ((asig (numero->asignacion k n)))
            (if (satisface? asig clausulas)
                asig
                (loop (+ k 1))))))))

(define numero->asignacion
  (lambda (k n)
    (let loop ((i 0) (k k) (acc '()))
      (if (= i n)
          (reverse acc)
          (loop (+ i 1) (quotient k 2) (cons (odd? k) acc))))))

(define satisface?
  (lambda (asig clausulas)
    (andmap (lambda (cl) (clausula-verdadera? asig cl)) clausulas)))

(define clausula-verdadera?
  (lambda (asig cl)
    (ormap (lambda (lit) (literal-verdadero? asig lit)) cl)))

(define literal-verdadero?
  (lambda (asig lit)
    (let ((var (abs lit))
          (positivo? (> lit 0)))
      (let ((valor (list-ref asig (- var 1))))
        (if positivo? valor (not valor))))))

;; =============================================================================
;; Pruebas.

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
      return BLOCK { x -> 0; x }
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
        while (i) { print(i); i -> (i - 1) };
        acc -> 0;
        for (i -> 1 ; (i < 4) ; i -> (i + 1)) { acc -> (acc + i) };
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

;; ;; (Corrección hecha a último momento) pruebas de strings y SAT.
(define prueba-strings
  "GLOBALS {
    string a = \"Hola\";
    string b = \" Mundo\";
  }
  PROGRAM {
    proc main () {
      return BLOCK {
        print(longitud(a), concatenar(a, b));
        longitud(concatenar(a, b))
      }
    }
  }")

(define prueba-sat
  "GLOBALS {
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
  }")

(define prueba-sat-insat
  "GLOBALS {
    sat x = FNC 2 ( (1 or 2) and (-1) and (-2) );
  }
  PROGRAM {
    proc main () { return solve(x) }
  }")

;; Errores de la Parte 4.
(define error_yair_1
  "GLOBALS { list<int> l = make-list(1, 2.5); }
   PROGRAM { proc main () { return l } }")

(define error_yair_2
  "GLOBALS { vector<int> v = [1, 2]; }
   PROGRAM { proc main () { return set-vector(v, 0, True) } }")

(define error_yair_3
  "GLOBALS { dict<string, int> d = {\"a\" : 1}; }
   PROGRAM { proc main () { return append-dict(d, 5, 2) } }")

(define error_yair_4
  "GLOBALS { vector<int> v = [1, 2]; }
   PROGRAM { proc main () { return ref-vector(v, 5) } }")

(define error_yair_5
  "GLOBALS { list<int> l = empty; }
   PROGRAM { proc main () { return head(l) } }")

(define error_yair_6
  "GLOBALS { dict<string, int> d = {\"a\" : 1, \"a\" : 2}; }
   PROGRAM { proc main () { return d } }")