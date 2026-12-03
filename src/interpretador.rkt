#lang eopl

;;Especificacion lexica
(define scanner-spec
  '((white-sp (whitespace) skip)
    (comment ("%" (arbno (not #\newline))) skip)
    (identificador (letter (arbno (or letter digit "_" "?"))) symbol)
    (numero (digit (arbno digit)) number)
    (numero ("-" digit (arbno digit)) number)
    (numero (digit (arbno digit) "." digit (arbno digit)) number)
    (numero ("-" digit (arbno digit) "." digit (arbno digit)) number)
    (texto ("\"" (arbno (not #\")) "\"") string)
    (operador ("==" ) symbol)
    (operador ("!=" ) symbol)
    (operador (">=" ) symbol)
    (operador ("<=" ) symbol)
    (operador ("+" ) symbol)
    (operador ("*" ) symbol)
    (operador ("/" ) symbol)))


;;Especificacion gramatical

(define grammar
  '((programa ("GLOBALS" "{" (arbno declaracion-global) "}" "PROGRAM" "{" "proc" "main" "(" ")" bloque "}") un-programa)
    ;;Tipos de datos
    (tipo ("int") tipo-int)
    (tipo ("float") tipo-float)
    (tipo ("string") tipo-string)
    (tipo ("bool") tipo-bool)
    (tipo ("void") tipo-void)
    (tipo ("sat") tipo-sat)
    (tipo ("list" "<" tipo ">") tipo-list)
    (tipo ("vector" "<" tipo ">") tipo-vector)
    (tipo ("dict" "<" tipo "," tipo ">") tipo-dict)
    (tipo ("proc") tipo-proc)
    ;;Declaraciones globales
    (declaracion-global (tipo identificador "=" expresion ";") decl-var-global)
    (declaracion-global ("const" tipo identificador "=" expresion ";") decl-const-global)
    ;;Expresiones basicas y asignacion mutable
    (expresion (numero) numero-lit)
    (expresion (texto) texto-lit)
    (expresion ("True") true-lit)
    (expresion ("False") false-lit)
    (expresion (identificador) var-exp)
    (expresion ("set" identificador "->" expresion) asignacion-exp)
    (expresion ("lambda" "(" (separated-list tipo identificador ",") ")" bloque) lambda-exp)
    (expresion ("call" identificador "(" (separated-list expresion ",") ")") app-exp)
    (expresion ("BLOCK" bloque) block-exp)
    (expresion ("LOCALS" "{" declaracion-global (arbno declaracion-global) "}" bloque) locals-exp)
    (expresion ("FNC" numero clausulas-sat) sat-exp)
    (bloque ("{" sentencia (arbno sentencia) "}") un-bloque)
    (sentencia (expresion ";") sent-exp)
    (sentencia ("return" expresion ";") sent-return)
    (sentencia ("if" "(" expresion ")" bloque "else" bloque) sent-if)
    (sentencia ("switch" expresion "{" (arbno "case" expresion ":" bloque) "default" ":" bloque "}") sent-switch)
    (sentencia ("while" "(" expresion ")" bloque) sent-while)
    (sentencia ("for" "(" expresion ";" expresion ";" expresion ")" bloque) sent-for)
    ;; listas, vectores y diccionarios
    ;; literales
    (expresion ("empty") empty-lit)
    (expresion ("list" "(" (separated-list expresion ",") ")") list-lit)
    (expresion ("[" (separated-list expresion ",") "]") vector-lit)
    (expresion ("{" (separated-list expresion ":" expresion ",") "}") dict-lit)
    ;; primitivas de datos
    (expresion (prim-datos "(" (separated-list expresion ",") ")") prim-datos-exp)
    (prim-datos ("empty?") prim-empty?)
    (prim-datos ("list?") prim-list?)
    (prim-datos ("make-list") prim-make-list)
    (prim-datos ("head") prim-head)
    (prim-datos ("tail") prim-tail)
    (prim-datos ("append") prim-append)
    (prim-datos ("ref-list") prim-ref-list)
    (prim-datos ("length") prim-length)
    (prim-datos ("vector?") prim-vector?)
    (prim-datos ("make-vector") prim-make-vector)
    (prim-datos ("ref-vector") prim-ref-vector)
    (prim-datos ("set-vector") prim-set-vector)
    (prim-datos ("append-vector") prim-append-vector)
    (prim-datos ("delete-val-vector") prim-delete-val-vector)
    (prim-datos ("insert-val-vector") prim-insert-val-vector)
    (prim-datos ("dict?") prim-dict?)
    (prim-datos ("create-dict") prim-create-dict)
    (prim-datos ("make-dict") prim-make-dict)
    (prim-datos ("ref-dict") prim-ref-dict)
    (prim-datos ("set-dict") prim-set-dict)
    (prim-datos ("append-dict") prim-append-dict)
    (prim-datos ("keys-dict") prim-keys-dict)
    (prim-datos ("values-dict") prim-values-dict)
    (prim-datos ("+") prim-suma)
    (prim-datos ("-") prim-resta)
    (prim-datos ("*") prim-mult)
    (prim-datos ("/") prim-div)
    (prim-datos ("==") prim-igual)
    (prim-datos ("!=") prim-distinto)
    (prim-datos (">") prim-mayor)
    (prim-datos ("<") prim-menor)
    (prim-datos (">=") prim-mayor-igual)
    (prim-datos ("<=") prim-menor-igual)
    (prim-datos ("longitud") prim-longitud)
    (prim-datos ("concatenar") prim-concatenar)
    (prim-datos ("print") prim-print)
    (prim-datos ("solve") prim-solve)
    (prim-datos ("mod") prim-mod)
    (prim-datos ("<>") prim-diferente)
    (prim-datos ("and") prim-and)
    (prim-datos ("or") prim-or)
    (prim-datos ("not") prim-not)
    (clausulas-sat ("(" (separated-list clausula-sat "and") ")") un-clausulas-sat)
    (clausula-sat ("(" (separated-list numero "or") ")") un-clausula-sat)))

;;Generar Datatypes y parser
(sllgen:make-define-datatypes scanner-spec grammar)
(define scan&parse (sllgen:make-string-parser scanner-spec grammar))
(define show-the-datatypes
  (lambda () (sllgen:list-define-datatypes scanner-spec grammar)))
(define just-scan
  (sllgen:make-string-scanner scanner-spec grammar))
(define interpretador
  (sllgen:make-rep-loop "-->"
     (lambda (pgm) (eval-program pgm))
     (sllgen:make-stream-parser scanner-spec grammar)))

;; utilidades que #lang eopl no trae

;; caja mutable: vector de una sola posicion (eopl no trae box)
;; permite que vectores y dicts cambien de tamano sin perder su identidad
(define caja (lambda (v) (vector v)))
(define caja? (lambda (x) (and (vector? x) (= (vector-length x) 1))))
(define caja-valor (lambda (c) (vector-ref c 0)))
(define caja-set! (lambda (c v) (vector-set! c 0 v)))

;; andmap simplificado
(define todos?
  (lambda (pred ls)
    (cond ((null? ls) #t)
          ((pred (car ls)) (todos? pred (cdr ls)))
          (else #f))))

;; analogo a todos?, pero para ver si al menso 1 cumple
(define existe?
  (lambda (pred ls)
    (cond ((null? ls) #f)
          ((pred (car ls)) #t)
          (else (existe? pred (cdr ls))))))

;; instancia SAT como struct propio (no es string)
(define-datatype instancia-sat instancia-sat?
  (una-instancia-sat
   (n integer?)
   (clausulas (list-of (list-of integer?)))))

;; convierte el AST del parser a listas
(define clausulas-sat->listas
  (lambda (c)
    (cases clausulas-sat c
      (un-clausulas-sat (clausulas)
        (map (lambda (cl)
               (cases clausula-sat cl
                 (un-clausula-sat (literales) literales)))
             clausulas)))))

;; validaciones(n > 0, literales != 0, etc)
(define sat-construir
  (lambda (n clausulas)
    (cond
      ((not (and (entero-exacto? n) (> n 0)))
       (eopl:error 'FNC "El numero de variables debe ser un entero positivo, llego ~s" n))
      ((todos? null? clausulas)
       (eopl:error 'FNC "Cada clausula debe tener al menos un literal"))
      (else
       (for-each
        (lambda (cl)
          (for-each
           (lambda (lit)
             (cond
               ((not (entero-exacto? lit))
                (eopl:error 'FNC "Cada literal debe ser un entero, llego ~s" lit))
               ((or (= lit 0) (> (abs lit) n))
                (eopl:error 'FNC "Literal ~s fuera del rango 1..~s" lit n))))
           cl))
        clausulas)
       (una-instancia-sat n clausulas)))))

;; verifica si una asignacion hace verdadera la fórmula
(define sat-satisfactible?
  (lambda (clausulas asignacion)
    (todos?
     (lambda (cl)
       (existe?
        (lambda (lit)
          (let ((v (list-ref asignacion (- (abs lit) 1))))
            (if (> lit 0) v (not v))))
        cl))
     clausulas)))

;; recorre los números del 0 al 2^n - 1
(define apply-solve
  (lambda (v)
    (if (not (instancia-sat? v))
        (eopl:error 'solve "Se esperaba una instancia SAT, llego ~s" v)
        (cases instancia-sat v
          (una-instancia-sat (n clausulas)
            (let loop ((i 0))
              (if (>= i (expt 2 n))
                  (list 'insatisfactible '())
                  (let ((asig (map (lambda (j) (odd? (quotient i (expt 2 j))))
                                   (iota n))))
                    (if (sat-satisfactible? clausulas asig)
                        (list 'satisfactible
                              (map (lambda (b) (if b 'True 'False)) asig))
                        (loop (+ i 1)))))))))))

;; == y != : numeros con = (asi 3 == 3.0), lo demas con equal?
(define igual-valor?
  (lambda (a b)
    (if (and (number? a) (number? b)) (= a b) (equal? a b))))

;; para > < >= <= : numeros tal cual, booleanos como False = 0 y True = 1
(define a-comparable
  (lambda (quien x)
    (cond ((number? x) x)
          ((boolean? x) (if x 1 0))
          (else (eopl:error quien "Solo se comparan int, float y bool, llego ~s" x)))))

;; validación numérica para primitivas
(define exigir-numeros
  (lambda (quien args)
    (for-each
     (lambda (a)
       (if (not (number? a))
           (eopl:error quien "Se esperaban numeros, llego ~s" a)
           #t)) ;; <-- Agregamos el "else" aquí
     args)))

(define exigir-booleanos
  (lambda (quien args)
    (for-each
     (lambda (a)
       (if (not (boolean? a))
           (eopl:error quien "Se esperaban booleanos, llego ~s" a)
           #t))
     args)))


;; entero exacto: 3 si, 3.0 no (integer? 3.0 da #t en racket)
(define entero-exacto?
  (lambda (x) (and (number? x) (integer? x) (exact? x))))

;; inserta val en la posicion pos
(define lista-insertar
  (lambda (ls pos val)
    (if (= pos 0)
        (cons val ls)
        (cons (car ls) (lista-insertar (cdr ls) (- pos 1) val)))))

;; elimina el elemento en la posicion pos
(define lista-eliminar
  (lambda (ls pos)
    (if (= pos 0)
        (cdr ls)
        (cons (car ls) (lista-eliminar (cdr ls) (- pos 1))))))

;; vectores mutables que pueden crecer
;; los datos van en una caja: al crecer se cambia lo de adentro y todas
;; las variables que apuntan al mismo vector ven el cambio

(define-datatype vector-val vector-val?
  (a-vector (meta caja?) (data caja?)))

;; marca para posiciones de make-vector(n) que aun no tienen valor
(define sin-inicializar 'sin-inicializar)

(define vector-lista
  (lambda (v)
    (cases vector-val v
      (a-vector (meta data) (vector->list (caja-valor data))))))

(define vector-guardar!
  (lambda (v lst)
    (cases vector-val v
      (a-vector (meta data) (caja-set! data (list->vector lst))))))

(define vector-largo
  (lambda (v) (length (vector-lista v))))

(define exigir-vector
  (lambda (quien v)
    (if (vector-val? v)
        v
        (eopl:error quien "Se esperaba un vector y llego ~s" v))))

(define vector-validar-elem
  (lambda (quien v val)
    (cases vector-val v
      (a-vector (meta data)
        (let ((m (caja-valor meta)))
          (if (and m (not ((cdr m) val)))
              (eopl:error quien "Error de tipo: el vector es de ~s y llego ~s" (car m) val)
              #t))))))

(define exigir-posicion
  (lambda (quien pos maximo-exclusivo)
    (if (and (entero-exacto? pos) (>= pos 0) (< pos maximo-exclusivo))
        #t
        (eopl:error quien "Posicion fuera de rango: ~s (el vector tiene ~s elementos)"
                    pos maximo-exclusivo))))

;; literal [e1, e2, ...]: no tiene tipo hasta que se declara la variable
(define vector-nuevo
  (lambda (elems) (a-vector (caja #f) (caja (list->vector elems)))))

;; make-vector(n): las posiciones se llenan con el valor por defecto al declararse
(define vector-make
  (lambda (n)
    (if (and (entero-exacto? n) (>= n 0))
        (a-vector (caja #f) (caja (make-vector n sin-inicializar)))
        (eopl:error 'make-vector "El tamano debe ser un entero >= 0, llego ~s" n))))

(define vector-ref-val
  (lambda (v pos)
    (exigir-vector 'ref-vector v)
    (exigir-posicion 'ref-vector pos (vector-largo v))
    (let ((x (list-ref (vector-lista v) pos)))
      (if (eq? x sin-inicializar)
          (eopl:error 'ref-vector "Posicion ~s sin inicializar (el vector no tiene tipo)" pos)
          x))))

;; modifica en el lugar y retorna el mismo vector
(define vector-set-val!
  (lambda (v pos val)
    (exigir-vector 'set-vector v)
    (exigir-posicion 'set-vector pos (vector-largo v))
    (vector-validar-elem 'set-vector v val)
    (cases vector-val v
      (a-vector (meta data) (vector-set! (caja-valor data) pos val)))
    v))

(define vector-append!
  (lambda (v val)
    (exigir-vector 'append-vector v)
    (vector-validar-elem 'append-vector v val)
    (vector-guardar! v (append (vector-lista v) (list val)))
    v))

;; elimina pos y corre a la izquierda lo que sigue
(define vector-delete-val!
  (lambda (v pos)
    (exigir-vector 'delete-val-vector v)
    (exigir-posicion 'delete-val-vector pos (vector-largo v))
    (vector-guardar! v (lista-eliminar (vector-lista v) pos))
    v))

;; inserta val en pos y corre a la derecha lo que sigue (pos = largo es append)
(define vector-insert-val!
  (lambda (v pos val)
    (exigir-vector 'insert-val-vector v)
    (exigir-posicion 'insert-val-vector pos (+ (vector-largo v) 1))
    (vector-validar-elem 'insert-val-vector v val)
    (vector-guardar! v (lista-insertar (vector-lista v) pos val))
    v))

;; valida tipo de los elementos y adopta el tipo declarado
;; desc sirve para distinguir vector<int> de vector<float>
(define vector-matches?
  (lambda (val ok? desc default)
    (and (vector-val? val)
         (cases vector-val val
           (a-vector (meta data)
             (let ((m (caja-valor meta)))
               (if m
                   (equal? (car m) desc)          ; ya tiene tipo: debe coincidir
                   ;; sin tipo: rellena, valida y adopta el tipo declarado
                   (let ((nuevos (map (lambda (x) (if (eq? x sin-inicializar) (default) x))
                                      (vector->list (caja-valor data)))))
                     (if (todos? ok? nuevos)
                         (begin (caja-set! data (list->vector nuevos))
                                (caja-set! meta (cons desc ok?))
                                #t)
                         #f)))))))))

;; diccionarios mutables con claves unicas
;; los pares (clave . valor) van en una caja, en orden de insercion

(define-datatype dict-val dict-val?
  (a-dict (meta caja?) (data caja?)))

(define dict-pares
  (lambda (d) (cases dict-val d (a-dict (meta data) (caja-valor data)))))

(define dict-guardar!
  (lambda (d pares) (cases dict-val d (a-dict (meta data) (caja-set! data pares)))))

(define exigir-dict
  (lambda (quien d)
    (if (dict-val? d)
        d
        (eopl:error quien "Se esperaba un diccionario y llego ~s" d))))

(define sin-claves-repetidas?
  (lambda (ks)
    (cond ((null? ks) #t)
          ((member (car ks) (cdr ks)) #f)
          (else (sin-claves-repetidas? (cdr ks))))))

;; valida clave y valor contra el tipo del diccionario, si ya lo tiene
(define dict-validar
  (lambda (quien d k v)
    (cases dict-val d
      (a-dict (meta data)
        (let ((m (caja-valor meta)))
          (cond ((not m) #t)
                ((not ((cadr m) k))
                 (eopl:error quien "Error de tipo en la clave: se esperaba ~s y llego ~s" (car m) k))
                ((not ((cadddr m) v))
                 (eopl:error quien "Error de tipo en el valor: se esperaba ~s y llego ~s" (caddr m) v))
                (else #t)))))))

;; literal {k: v, ...} y make-dict(claves, valores)
(define dict-nuevo
  (lambda (ks vs)
    (cond ((not (= (length ks) (length vs)))
           (eopl:error 'make-dict "Debe haber igual numero de claves y valores"))
          ((not (sin-claves-repetidas? ks))
           (eopl:error 'make-dict "Las claves del diccionario deben ser unicas: ~s" ks))
          (else (a-dict (caja #f) (caja (map cons ks vs)))))))

;; create-dict()
(define dict-vacio (lambda () (dict-nuevo '() '())))

(define dict-ref-val
  (lambda (d k)
    (exigir-dict 'ref-dict d)
    (let ((par (assoc k (dict-pares d))))
      (if par
          (cdr par)
          (eopl:error 'ref-dict "La clave ~s no existe en el diccionario" k)))))

;; inserta si la clave no existe, reemplaza el valor si ya existe
(define dict-set-val!
  (lambda (d k v)
    (exigir-dict 'set-dict d)
    (dict-validar 'set-dict d k v)
    (dict-guardar! d
      (if (assoc k (dict-pares d))
          (map (lambda (p) (if (equal? (car p) k) (cons k v) p)) (dict-pares d))
          (append (dict-pares d) (list (cons k v)))))
    d))

;; agrega un par nuevo, error si la clave ya existe
(define dict-append!
  (lambda (d k v)
    (exigir-dict 'append-dict d)
    (dict-validar 'append-dict d k v)
    (if (assoc k (dict-pares d))
        (eopl:error 'append-dict "La clave ~s ya existe; use set-dict para cambiar su valor" k)
        (dict-guardar! d (append (dict-pares d) (list (cons k v)))))
    d))

(define dict-keys
  (lambda (d) (exigir-dict 'keys-dict d) (map car (dict-pares d))))

(define dict-values
  (lambda (d) (exigir-dict 'values-dict d) (map cdr (dict-pares d))))

;; valida tipos de claves y valores y adopta el tipo declarado
(define dict-matches?
  (lambda (val kok? kdesc vok? vdesc)
    (and (dict-val? val)
         (cases dict-val val
           (a-dict (meta data)
             (let ((m (caja-valor meta)))
               (if m
                   (and (equal? (car m) kdesc) (equal? (caddr m) vdesc))
                   (if (todos? (lambda (p) (and (kok? (car p)) (vok? (cdr p))))
                               (caja-valor data))
                       (begin (caja-set! meta (list kdesc kok? vdesc vok?)) #t)
                       #f))))))))

;; listas inmutables, se representan como listas de racket
;; ninguna primitiva las modifica: make-list, tail y append crean listas nuevas

(define es-lista? (lambda (x) (list? x)))

(define exigir-lista
  (lambda (quien x)
    (if (list? x)
        x
        (eopl:error quien "Se esperaba una lista y llego ~s" x))))

;; clase de un valor, para exigir elementos del mismo tipo
(define clase-valor
  (lambda (x)
    (cond ((entero-exacto? x) 'int)
          ((number? x) 'float)
          ((string? x) 'string)
          ((boolean? x) 'bool)
          ((list? x) 'list)
          ((vector-val? x) 'vector)
          ((dict-val? x) 'dict)
          (else 'otro))))

(define lista-vacia (lambda () '()))

(define lista-vacia?
  (lambda (lst) (exigir-lista 'empty? lst) (null? lst)))

;; make-list(elem, lst): agrega elem al inicio (lista nueva)
(define lista-make
  (lambda (elem lst)
    (exigir-lista 'make-list lst)
    (if (and (not (null? lst))
             (not (eq? (clase-valor elem) (clase-valor (car lst)))))
        (eopl:error 'make-list "Los elementos deben ser del mismo tipo: ~s y ~s" elem (car lst))
        (cons elem lst))))

(define lista-head
  (lambda (lst)
    (exigir-lista 'head lst)
    (if (null? lst)
        (eopl:error 'head "La lista esta vacia")
        (car lst))))

(define lista-tail
  (lambda (lst)
    (exigir-lista 'tail lst)
    (if (null? lst)
        (eopl:error 'tail "La lista esta vacia")
        (cdr lst))))

(define lista-append
  (lambda (a b)
    (exigir-lista 'append a)
    (exigir-lista 'append b)
    (if (and (not (null? a)) (not (null? b))
             (not (eq? (clase-valor (car a)) (clase-valor (car b)))))
        (eopl:error 'append "Las listas deben tener elementos del mismo tipo")
        (append a b))))

(define lista-ref
  (lambda (lst pos)
    (exigir-lista 'ref-list lst)
    (if (and (entero-exacto? pos) (>= pos 0) (< pos (length lst)))
        (list-ref lst pos)
        (eopl:error 'ref-list "Posicion fuera de rango: ~s (la lista tiene ~s elementos)"
                    pos (length lst)))))

(define lista-length
  (lambda (lst) (exigir-lista 'length lst) (length lst)))

;; valida el tipo de cada elemento
(define lista-matches?
  (lambda (val ok?) (and (list? val) (todos? ok? val))))

;; despacha las primitivas de datos por nombre

(define exigir-aridad
  (lambda (nombre args n)
    (if (= (length args) n)
        #t
        (eopl:error nombre "Numero de argumentos incorrecto: se esperaban ~s y llegaron ~s"
                    n (length args)))))

(define apply-prim-datos
  (lambda (nombre args)
    (case nombre
      ;; listas
      ((empty?)  (exigir-aridad nombre args 1) (lista-vacia? (car args)))
      ((list?)   (exigir-aridad nombre args 1) (es-lista? (car args)))
      ((make-list) (exigir-aridad nombre args 2) (lista-make (car args) (cadr args)))
      ((head)    (exigir-aridad nombre args 1) (lista-head (car args)))
      ((tail)    (exigir-aridad nombre args 1) (lista-tail (car args)))
      ((append)  (exigir-aridad nombre args 2) (lista-append (car args) (cadr args)))
      ((ref-list) (exigir-aridad nombre args 2) (lista-ref (car args) (cadr args)))
      ((length)  (exigir-aridad nombre args 1) (lista-length (car args)))
      ;; vectores
      ((vector?) (exigir-aridad nombre args 1) (vector-val? (car args)))
      ((make-vector) (exigir-aridad nombre args 1) (vector-make (car args)))
      ((ref-vector) (exigir-aridad nombre args 2) (vector-ref-val (car args) (cadr args)))
      ((set-vector) (exigir-aridad nombre args 3)
                    (vector-set-val! (car args) (cadr args) (caddr args)))
      ((append-vector) (exigir-aridad nombre args 2) (vector-append! (car args) (cadr args)))
      ((delete-val-vector) (exigir-aridad nombre args 2)
                           (vector-delete-val! (car args) (cadr args)))
      ((insert-val-vector) (exigir-aridad nombre args 3)
                           (vector-insert-val! (car args) (cadr args) (caddr args)))
      ;; diccionarios
      ((dict?)   (exigir-aridad nombre args 1) (dict-val? (car args)))
      ((create-dict) (exigir-aridad nombre args 0) (dict-vacio))
      ((make-dict) (exigir-aridad nombre args 2)
                   (dict-nuevo (exigir-lista 'make-dict (car args))
                               (exigir-lista 'make-dict (cadr args))))
      ((ref-dict) (exigir-aridad nombre args 2) (dict-ref-val (car args) (cadr args)))
      ((set-dict) (exigir-aridad nombre args 3)
                  (dict-set-val! (car args) (cadr args) (caddr args)))
      ((append-dict) (exigir-aridad nombre args 3)
                     (dict-append! (car args) (cadr args) (caddr args)))
      ((keys-dict)   (exigir-aridad nombre args 1) (dict-keys (car args)))
      ((values-dict) (exigir-aridad nombre args 1) (dict-values (car args)))

      ((+) (exigir-aridad nombre args 2) (exigir-numeros nombre args) (+ (car args) (cadr args)))
      ((-) (exigir-aridad nombre args 2) (exigir-numeros nombre args) (- (car args) (cadr args)))
      ((*) (exigir-aridad nombre args 2) (exigir-numeros nombre args) (* (car args) (cadr args)))
      ((/) (exigir-aridad nombre args 2) (exigir-numeros nombre args)
           (cond ((zero? (cadr args)) (eopl:error nombre "Division por cero"))
                 ((and (entero-exacto? (car args)) (entero-exacto? (cadr args)))
                  (quotient (car args) (cadr args)))
                 (else (exact->inexact (/ (car args) (cadr args))))))
      

      ((==) (exigir-aridad nombre args 2) (igual-valor? (car args) (cadr args)))
      ((!=) (exigir-aridad nombre args 2) (not (igual-valor? (car args) (cadr args))))
      ((>)  (exigir-aridad nombre args 2) (> (a-comparable nombre (car args)) (a-comparable nombre (cadr args))))
      ((<)  (exigir-aridad nombre args 2) (< (a-comparable nombre (car args)) (a-comparable nombre (cadr args))))
      ((>=) (exigir-aridad nombre args 2) (>= (a-comparable nombre (car args)) (a-comparable nombre (cadr args))))
      ((<=) (exigir-aridad nombre args 2) (<= (a-comparable nombre (car args)) (a-comparable nombre (cadr args))))
      

      ((longitud) (exigir-aridad nombre args 1)
                  (if (string? (car args)) (string-length (car args))
                      (eopl:error nombre "Se esperaba string, llego ~s" (car args))))
      ((concatenar) (exigir-aridad nombre args 2)
                    (if (and (string? (car args)) (string? (cadr args)))
                        (string-append (car args) (cadr args))
                        (eopl:error nombre "Se esperaban strings")))

      ((print) (for-each display args) (newline) 0)
      ((solve) (exigir-aridad nombre args 1) (apply-solve (car args)))
      ((mod) (exigir-aridad nombre args 2) (exigir-numeros nombre args)
             (cond ((zero? (cadr args)) (eopl:error nombre "Modulo por cero"))
                   ((and (entero-exacto? (car args)) (entero-exacto? (cadr args)))
                    (modulo (car args) (cadr args)))
                   (else (exact->inexact (- (car args) (* (cadr args) (floor (/ (car args) (cadr args)))))))))
      ((<>) (exigir-aridad nombre args 2) (not (igual-valor? (car args) (cadr args))))
      ((and) (exigir-aridad nombre args 2) (exigir-booleanos nombre args) (and (car args) (cadr args)))
      ((or) (exigir-aridad nombre args 2) (exigir-booleanos nombre args) (or (car args) (cadr args)))
      ((not) (exigir-aridad nombre args 1) (exigir-booleanos nombre args) (not (car args)))
      (else (eopl:error 'apply-prim-datos "Primitiva desconocida: ~s" nombre)))))

;;Sistema de tipos y validacion
;;Usa el datatype tipo que se genera con sllgen
(define type-matches?
  (lambda (t val)
    (cases tipo t
      (tipo-void () #t)
      (tipo-int () (and (integer? val) (exact? val)))   ;;3.0 ya no es int
      (tipo-float () (number? val))
      (tipo-string () (string? val))
      (tipo-bool () (boolean? val))
      (tipo-sat () (instancia-sat? val))
      (tipo-proc () (procval? val))
      ;;los tres tipos compuestos validan elementos y tipo declarado
      (tipo-list (t1)
        (lista-matches? val (lambda (x) (type-matches? t1 x))))
      (tipo-vector (t1)
        (vector-matches? val (lambda (x) (type-matches? t1 x))
                         (tipo->texto t1) (lambda () (default-valor t1))))
      (tipo-dict (t1 t2)
        (dict-matches? val (lambda (x) (type-matches? t1 x)) (tipo->texto t1)
                           (lambda (x) (type-matches? t2 x)) (tipo->texto t2))))))

;;valor por defecto de cada tipo (lo usa make-vector(n))
(define default-valor
  (lambda (t)
    (cases tipo t
      (tipo-int () 0)
      (tipo-float () 0.0)
      (tipo-string () "")
      (tipo-bool () #f)
      (tipo-void () 0)
      (tipo-list (t1) '())
      (tipo-vector (t1) (vector-nuevo '()))
      (tipo-dict (t1 t2) (dict-vacio))
      (tipo-sat () (eopl:error 'make-vector "No hay valor por defecto para sat"))
      (tipo-proc () (eopl:error 'make-vector "No hay valor por defecto para proc")))))
;;tipo -> texto: tipo para los mensajes de error
(define tipo->texto
  (lambda (t)
    (cases tipo t
      (tipo-int () 'int)
      (tipo-float () 'float)
      (tipo-string () 'string)
      (tipo-bool () 'bool)
      (tipo-void () 'void)
      (tipo-sat () 'sat)
      (tipo-proc () 'proc)
      (tipo-list (t1) (list 'list (tipo->texto t1)))
      (tipo-vector (t1) (list 'vector (tipo->texto t1)))
      (tipo-dict (t1 t2) (list 'dict (tipo->texto t1) (tipo->texto t2))))))

;; convierte la primitiva en el simbolo que usa apply-prim-datos
(define prim-datos->simbolo
  (lambda (p)
    (cases prim-datos p
      (prim-empty? () 'empty?) (prim-list? () 'list?) (prim-make-list () 'make-list)
      (prim-head () 'head) (prim-tail () 'tail) (prim-append () 'append)
      (prim-ref-list () 'ref-list) (prim-length () 'length)
      (prim-vector? () 'vector?) (prim-make-vector () 'make-vector)
      (prim-ref-vector () 'ref-vector) (prim-set-vector () 'set-vector)
      (prim-append-vector () 'append-vector)
      (prim-delete-val-vector () 'delete-val-vector)
      (prim-insert-val-vector () 'insert-val-vector)
      (prim-dict? () 'dict?) (prim-create-dict () 'create-dict) (prim-make-dict () 'make-dict)
      (prim-ref-dict () 'ref-dict) (prim-set-dict () 'set-dict)
      (prim-append-dict () 'append-dict) (prim-keys-dict () 'keys-dict)
      (prim-values-dict () 'values-dict)
      (prim-suma () '+) (prim-resta () '-) (prim-mult () '*) (prim-div () '/)
      (prim-igual () '==) (prim-distinto () '!=)
      (prim-mayor () '>) (prim-menor () '<) (prim-mayor-igual () '>=) (prim-menor-igual () '<=)
      (prim-longitud () 'longitud) (prim-concatenar () 'concatenar)
      (prim-print () 'print) (prim-solve () 'solve)
      (prim-mod () 'mod) (prim-diferente () '<>) 
      (prim-and () 'and) (prim-or () 'or) (prim-not () 'not))))

;;Referencias basado en el interpretador_asign, ademas de la posicion y el vector, guarda el tipo si es const
(define-datatype reference reference?
  (a-ref (position integer?)
         (vec vector?)
         (tipo tipo?)
         (const? boolean?)))

(define deref
  (lambda (ref)
    (primitive-deref ref)))

(define primitive-deref
  (lambda (ref)
    (cases reference ref
      (a-ref (pos vec tipo const?)
             (vector-ref vec pos)))))

;;setref!: Modifica una variable, operador ->. Valida const y tipo.
(define setref!
  (lambda (ref val)
    (cases reference ref
      (a-ref (pos vec tipo const?)
             (cond
               (const? (eopl:error 'setref! "No se puede modificar una constante (const)"))
               ((type-matches? tipo val) (primitive-setref! ref val))
               (else (eopl:error 'setref! "Error de tipo: se esperaba ~s y llego ~s"
                                 (tipo->texto tipo) val)))))))

(define primitive-setref!
  (lambda (ref val)
    (cases reference ref
      (a-ref (pos vec tipo const?)
             (vector-set! vec pos val)))))

;;Ambientes basado en interpretador_asign
(define-datatype ambiente ambiente?
  (empty-env-record)
  (extended-env-record
   (syms (list-of symbol?))
   (vec vector?)
   (tipos (list-of tipo?))
   (consts (list-of boolean?))
   (env ambiente?)))

(define empty-env
  (lambda ()
    (empty-env-record)))
;;extend-env: variables void y mutables
(define extend-env
  (lambda (syms vals env)
    (extended-env-record syms
                         (list->vector vals)
                         (map (lambda (sym) (tipo-void)) syms)
                         (map (lambda (sym) #f) syms)
                         env)))
;; extend-env-globals: Hace la validacion de tipo al crear la variable
(define extend-env-globals
  (lambda (decls old-env)
    (let ((len (length decls)))
      (let ((vec (make-vector len)))
        (let ((env (extended-env-record (map decl->id decls)
                                        vec
                                        (map decl->tipo decls)
                                        (map decl->const? decls)
                                        old-env)))
          (for-each
           (lambda (pos decl)
             (let ((val (eval-expression (decl->exp decl) env))
                   (tipo (decl->tipo decl)))
               (if (type-matches? tipo val)
                   (vector-set! vec pos val)
                   (eopl:error 'extend-env-globals "Error de tipo al crear ~s: Se esperaba ~s y llego ~s" (decl->id decl) (tipo->texto tipo) val))))
           (iota len) decls)
          env)))))

(define extend-env-tipado
  (lambda (syms vals tipos env)
    (begin
      (for-each
       (lambda (s v t)
         (if (not (type-matches? t v))
             (eopl:error 'extend-env-tipado
                         "Error de tipo en el parametro ~s: se esperaba ~s y llego ~s"
                         s (tipo->texto t) v)
             #t))
       syms vals tipos)
      (extended-env-record syms
                           (list->vector vals)
                           tipos
                           (map (lambda (s) #f) syms)
                           env))))

(define apply-env
  (lambda (env sym)
    (deref (apply-env-ref env sym))))

(define apply-env-ref
  (lambda (env sym)
    (cases ambiente env
      (empty-env-record ()
                        (eopl:error 'apply-env-ref "No existe la variable ~s" sym))
      (extended-env-record (syms vec tipos consts old-env)
                           (let ((pos (rib-find-position sym syms)))
                             (if (number? pos)
                                 (a-ref pos vec (list-ref tipos pos) (list-ref consts pos))
                                 (apply-env-ref old-env sym)))))))

(define-datatype procval procval?
  (closure
   (ids (list-of symbol?))
   (tipos (list-of tipo?))
   (body bloque?)
   (env ambiente?)))

(define apply-procedure
  (lambda (proc args)
    (cases procval proc
      (closure (ids tipos body env)
               (if (= (length ids) (length args))
                   (eval-bloque body (extend-env-tipado ids args tipos env))
                   (eopl:error 'apply-procedure
                               "Numero de argumentos incorrecto: se esperaban ~s y llegaron ~s"
                               (length ids) (length args)))))))

(define truthy?
  (lambda (x)
    (cond
      ((boolean? x) x)
      ((number? x) (not (zero? x)))
      (else (eopl:error 'condicion "La condicion debe ser numerica o booleana, llego ~s" x)))))

;;Evaluador
(define eval-program
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls-globales cuerpo-main)
                   (eval-bloque cuerpo-main
                                (extend-env-globals decls-globales (empty-env)))))))

(define eval-expression
  (lambda (exp env)
    (cases expresion exp
      (numero-lit (num) num)
      (texto-lit (txt) (substring txt 1 (- (string-length txt) 1)))
      (true-lit () #t)
      (false-lit () #f)
      (var-exp (id) (apply-env env id))
      (asignacion-exp (id rhs-exp)
                      (begin
                        (setref!
                         (apply-env-ref env id)
                         (eval-expression rhs-exp env))
                        1))
      (lambda-exp (tipos ids body)
                  (closure ids tipos body env))
      (app-exp (id rands)
               (let ((proc (apply-env env id))
                     (args (eval-args rands env)))
                 (if (procval? proc)
                     (apply-procedure proc args)
                     (eopl:error 'app-exp "Se intento aplicar algo que no es un procedimiento: ~s" id))))
      (block-exp (blq)
                 (eval-bloque blq env))
      (locals-exp (decl decls blq)
                  (eval-bloque blq (extend-env-globals (cons decl decls) env)))
      ;;estructuras de datos: literales y primitivas
      (empty-lit () '())
      (list-lit (rands) (eval-args rands env))
      (vector-lit (rands) (vector-nuevo (eval-args rands env)))
      (dict-lit (ks vs) (dict-nuevo (eval-args ks env) (eval-args vs env)))
      (prim-datos-exp (p rands)
                      (apply-prim-datos (prim-datos->simbolo p) (eval-args rands env)))
      (sat-exp (n clausulas) (sat-construir n (clausulas-sat->listas clausulas))))))

(define eval-bloque
  (lambda (blq env)
    (cases bloque blq
      (un-bloque (sent sents)
                 (let loop ((ss (cons sent sents)) (ultimo 0))
                   (if (null? ss)
                       ultimo
                       (loop (cdr ss) (eval-sentencia (car ss) env))))))))

(define eval-sentencia
  (lambda (sent env)
    (cases sentencia sent
      (sent-exp (e) (eval-expression e env))
      (sent-return (e) (eval-expression e env))
      (sent-if (c blq-then blq-else)
               (if (truthy? (eval-expression c env))
                   (eval-bloque blq-then env)
                   (eval-bloque blq-else env)))
      (sent-switch (e tests blqs blq-default)
                   (let ((v (eval-expression e env)))
                     (let loop ((ts tests) (bs blqs))
                       (cond
                         ((null? ts) (eval-bloque blq-default env))
                         ((equal? v (eval-expression (car ts) env))
                          (eval-bloque (car bs) env))
                         (else (loop (cdr ts) (cdr bs)))))))
      (sent-while (c blq)
                  (let loop ((ultimo 0))
                    (if (truthy? (eval-expression c env))
                        (loop (eval-bloque blq env))
                        ultimo)))
      (sent-for (init c upd blq)
                (begin
                  (eval-expression init env)
                  (let loop ((ultimo 0))
                    (if (truthy? (eval-expression c env))
                        (let ((v (eval-bloque blq env)))
                          (eval-expression upd env)
                          (loop v))
                        ultimo)))))))

(define eval-args
  (lambda (rands env)
    (map (lambda (x) (eval-expression x env)) rands)))

;;Extractores
(define decl->id
  (lambda (decl)
    (cases declaracion-global decl
      (decl-var-global (texp id rhs) id)
      (decl-const-global (texp id rhs) id))))

(define decl->tipo
  (lambda (decl)
    (cases declaracion-global decl
      (decl-var-global (texp id rhs) texp)
      (decl-const-global (texp id rhs) texp))))

(define decl->exp
  (lambda (decl)
    (cases declaracion-global decl
      (decl-var-global (texp id rhs) rhs)
      (decl-const-global (texp id rhs) rhs))))

(define decl->const?
  (lambda (decl)
    (cases declaracion-global decl
      (decl-var-global (texp id rhs) #f)
      (decl-const-global (texp id rhs) #t))))

;;FUnciones auxiliares,se tomaron de interpretador_asign
(define iota
  (lambda (end)
    (let loop ((next 0))
      (if (>= next end) '()
          (cons next (loop (+ 1 next)))))))

(define rib-find-position
  (lambda (sym los)
    (list-find-position sym los)))

(define list-find-position
  (lambda (sym los)
    (list-index (lambda (sym1) (eqv? sym1 sym)) los)))
(define list-index
  (lambda (pred ls)
    (cond
      ((null? ls) #f)
      ((pred (car ls)) 0)
      (else (let ((list-index-r (list-index pred (cdr ls))))
              (if (number? list-index-r)
                  (+ list-index-r 1)
                  #f))))))

(eval-program (scan&parse "
GLOBALS { proc id = lambda(int x) { return x; }; int a = 10; }
PROGRAM { proc main() { return call id(a); } }"))

(eval-program (scan&parse "
GLOBALS { int a = 1; }
PROGRAM { proc main() { return BLOCK { 1; 2; 3; }; } }"))

(eval-program (scan&parse "
GLOBALS { int a = 1; }
PROGRAM { proc main() { return LOCALS { int z = 7; } { z; }; } }"))

(eval-program (scan&parse "
GLOBALS { int a = 1; }
PROGRAM { proc main() { if (0) { 1; } else { 2; } } }"))

(eval-program (scan&parse "
GLOBALS { string color = \"rojo\"; }
PROGRAM { proc main() {
  switch color { case \"rojo\": { 1; } case \"verde\": { 2; } default: { 3; } }
} }"))

(eval-program (scan&parse "
GLOBALS { string color = \"azul\"; }
PROGRAM { proc main() {
  switch color { case \"rojo\": { 1; } case \"verde\": { 2; } default: { 3; } }
} }"))

(eval-program (scan&parse "
GLOBALS { int a = 10; proc cambia = lambda(int x) { set x -> 99; return x; }; }
PROGRAM { proc main() { return BLOCK { call cambia(a); a; }; } }"))

;; pruebas de estructuras de datos
(define correr (lambda (src) (eval-program (scan&parse src))))
(define mostrar
  (lambda (v)
    (cond ((vector-val? v) (list 'vector (vector-lista v)))
          ((dict-val? v) (list 'dict (dict-pares v)))
          (else v))))
(define prueba
  (lambda (nombre esperado src)
    (let ((r (mostrar (correr src))))
      (if (equal? r esperado)
          (begin (display "OK    ") (display nombre) (newline))
          (begin (display "FALLO ") (display nombre) (display " => ") (write r) (newline))))))

(define armar-programa
  (lambda (globals body)
    (string-append "GLOBALS { " globals " } PROGRAM { proc main() { " body " } }")))

(prueba "list literal + head" 10
  (armar-programa "list<int> nums = list(10, 20, 30);" "return head(nums);"))
(prueba "tail" '(20 30)
  (armar-programa "list<int> nums = list(10, 20, 30);" "return tail(nums);"))
(prueba "empty + make-list" '(2 1)
  (armar-programa "list<int> nums = make-list(2, make-list(1, empty));" "return nums;"))
(prueba "append/length" 4
  (armar-programa "list<int> a = list(1,2); list<int> b = list(3,4);" "return length(append(a, b));"))
(prueba "ref-list" 20
  (armar-programa "list<int> nums = list(10, 20, 30);" "return ref-list(nums, 1);"))
(prueba "empty?" 1
  (armar-programa "list<int> v = empty;" "if (empty?(v)) { return 1; } else { return 0; }"))
(prueba "vector literal" '(vector (1 2 3))
  (armar-programa "vector<int> v = [1, 2, 3];" "return v;"))
(prueba "make-vector(3) declarado" '(vector (0 0 0))
  (armar-programa "vector<int> v = make-vector(3);" "return v;"))
(prueba "set/ref-vector" 50
  (armar-programa "vector<int> v = [10, 20, 30];" "return BLOCK { set-vector(v, 1, 50); ref-vector(v, 1); };"))
(prueba "append-vector" '(vector (10 20 30 40))
  (armar-programa "vector<int> v = [10, 20, 30];" "append-vector(v, 40); return v;"))
(prueba "delete-val-vector" '(vector (10 30 40))
  (armar-programa "vector<int> v = [10, 20, 30, 40];" "delete-val-vector(v, 1); return v;"))
(prueba "insert-val-vector" '(vector (10 -5 20 30 40))
  (armar-programa "vector<int> v = [10, 20, 30, 40];" "insert-val-vector(v, 1, -5); return v;"))
(prueba "vector mutado dentro de una funcion se ve afuera" '(vector (1 2 99))
  (armar-programa "vector<int> v = [1, 2]; proc agrega = lambda(vector<int> w) { append-vector(w, 99); return 0; };"
            "call agrega(v); return v;"))
(prueba "dict literal + ref-dict" 25
  (armar-programa "dict<string,int> edades = {\"Juan\": 25, \"Ana\": 30};" "return ref-dict(edades, \"Juan\");"))
(prueba "set-dict reemplaza" 26
  (armar-programa "dict<string,int> d = {\"Juan\": 25};" "set-dict(d, \"Juan\", 26); return ref-dict(d, \"Juan\");"))
(prueba "append-dict + keys-dict" '("Juan" "Ana")
  (armar-programa "dict<string,int> d = {\"Juan\": 25};" "append-dict(d, \"Ana\", 30); return keys-dict(d);"))
(prueba "values-dict" '(25 30)
  (armar-programa "dict<string,int> d = {\"Juan\": 25, \"Ana\": 30};" "return values-dict(d);"))
(prueba "create-dict" 34
  (armar-programa "dict<string,int> d = create-dict();" "set-dict(d, \"edad\", 34); return ref-dict(d, \"edad\");"))
(prueba "dict<string,void>" '(dict (("Nombre" . "Juan") ("Edad" . 41)))
  (armar-programa "dict<string,void> d = {\"Nombre\": \"Juan\", \"Edad\": 40};" "set-dict(d, \"Edad\", 41); return d;"))
(prueba "vector? / dict? / list?" 111
  (armar-programa "vector<int> v = [1]; dict<string,int> d = create-dict(); list<int> l = empty;"
            "if (vector?(v)) { if (dict?(d)) { if (list?(l)) { return 111; } else { return 0; } } else { return 0; } } else { return 0; }"))

(prueba "suma" 5 (armar-programa "" "return +(2, 3);"))
(prueba "multiplicacion" 12 (armar-programa "" "return *(3, 4);"))
(prueba "division" 5 (armar-programa "" "return /(10, 2);"))
(prueba "igualdad" #t (armar-programa "" "return ==(3, 3);"))
(prueba "mayor que" #t (armar-programa "" "return >(5, 3);"))
(prueba "longitud string" 4 (armar-programa "" "return longitud(\"hola\");"))
(prueba "concatenar" "holamundo" (armar-programa "" "return concatenar(\"hola\", \"mundo\");"))

(prueba "SAT insatisfactible" '(insatisfactible ())
  (armar-programa "sat x = FNC 2 ((1 or 2) and (-1) and (-2));" "return solve(x);"))

(scan&parse "GLOBALS { int a = 10; float pi = 3.1415; string nombre = \"Robinson\"; bool docente? = True; void sinTipo = 5; const int valor = 10; } PROGRAM { proc main() { return a; } }")
(scan&parse "GLOBALS { list<int> l = list(1, 2, 3); vector<float> v = [1.5, 2.3]; dict<string,int> d = {\"Juan\": 25, \"Ana\": 30}; sat s = FNC 3 ((1 or -2) and (2)); } PROGRAM { proc main() { return l; } }")
(scan&parse "GLOBALS { proc square = lambda(int x) { return *(x, x); }; int a = 4; } PROGRAM { proc main() { return call square(a); } }")
(scan&parse "GLOBALS { int a = 5; } PROGRAM { proc main() { set a -> 9; return a; } }")
(scan&parse "GLOBALS { int a = 1; } PROGRAM { proc main() { return BLOCK { print(\"hola\"); a; }; } }")
(scan&parse "GLOBALS { int a = 1; } PROGRAM { proc main() { return LOCALS { int b = 2; } { +(a, b); }; } }")
(scan&parse "GLOBALS { int edad = 20; } PROGRAM { proc main() { if (>=(edad, 18)) { \"Mayor\"; } else { \"Menor\"; } } }")
(scan&parse "GLOBALS { string c = \"rojo\"; } PROGRAM { proc main() { switch c { case \"rojo\": { 1; } default: { 0; } } } }")
(scan&parse "GLOBALS { int i = 0; } PROGRAM { proc main() { while (<(i, 5)) { set i -> +(i, 1); } return i; } }")
(scan&parse "GLOBALS { int i = 0; int r = 1; } PROGRAM { proc main() { for (set i -> 1; <=(i, 5); set i -> +(i, 1)) { set r -> *(r, i); } return r; } }")
(scan&parse "GLOBALS { list<int> l = empty; } PROGRAM { proc main() { return length(append(make-list(1, l), list(2))); } }")
(scan&parse "GLOBALS { vector<int> v = make-vector(3); } PROGRAM { proc main() { set-vector(v, 0, 7); append-vector(v, 8); return ref-vector(v, 0); } }")
(scan&parse "GLOBALS { dict<string,int> d = create-dict(); } PROGRAM { proc main() { set-dict(d, \"edad\", 34); return keys-dict(d); } }")
(scan&parse "GLOBALS { string s = \"hola\"; } PROGRAM { proc main() { return concatenar(s, \"mundo\"); } }")
(scan&parse "GLOBALS { sat x = FNC 2 ((1 or 2) and (-1) and (-2)); } PROGRAM { proc main() { return solve(x); } }")


;; los casos de error se prueban aparte porque eopl:error detiene la ejecucion