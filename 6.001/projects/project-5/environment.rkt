#lang sicp

;; environment.rkt -- MIT 6.001 Project 5
;; Environment model and primitive procedures for M-Eval.

(#%provide
 make-procedure compound-procedure? procedure-parameters procedure-body
 procedure-environment the-empty-environment enclosing-environment first-frame
 make-binding binding-variable binding-value binding-history
 make-frame frame-variables frame-values add-binding-to-frame! find-in-frame
 find-binding extend-environment lookup-variable-value set-binding-value!
 define-binding-value! unset-binding-value! set-variable-value!
 unset-variable-value! define-variable! write-line primitive-procedures
 primitive-procedure-names primitive-procedure-objects primitive-procedure?
 primitive-implementation apply-primitive-procedure setup-environment
 the-global-environment refresh-global-environment)

;; Compound procedures keep the environment in which they were created.
(define (make-procedure parameters body env)
  (list 'procedure parameters body env))

(define (compound-procedure? value)
  (and (pair? value) (eq? (car value) 'procedure)))

(define (procedure-parameters procedure) (cadr procedure))
(define (procedure-body procedure) (caddr procedure))
(define (procedure-environment procedure) (cadddr procedure))

;; Environments are lists of frames.  The empty environment is '().
(define the-empty-environment '())
(define (enclosing-environment env) (cdr env))
(define (first-frame env) (car env))

;; Exercise 5: a binding is (variable current-value history).
;; History is a stack of values replaced by set!, newest first.
(define (make-binding variable value)
  (list variable value '()))
(define binding-variable car)
(define binding-value cadr)
(define binding-history caddr)

(define (make-frame variables values)
  (cons 'frame (map make-binding variables values)))

(define (frame-variables frame)
  (map binding-variable (cdr frame)))

(define (frame-values frame)
  (map binding-value (cdr frame)))

(define (add-binding-to-frame! variable value frame)
  (set-cdr! frame (cons (make-binding variable value) (cdr frame))))

(define (find-in-frame variable frame)
  (let loop ((bindings (cdr frame)))
    (cond ((null? bindings) #f)
          ((eq? variable (binding-variable (car bindings))) (car bindings))
          (else (loop (cdr bindings))))))

(define (find-binding variable env)
  (if (null? env)
      #f
      (let ((binding (find-in-frame variable (first-frame env))))
        (if binding
            binding
            (find-binding variable (enclosing-environment env))))))

(define (extend-environment variables values base-env)
  (if (= (length variables) (length values))
      (cons (make-frame variables values) base-env)
      (if (< (length variables) (length values))
          (error "Too many arguments supplied" variables values)
          (error "Too few arguments supplied" variables values))))

(define (lookup-variable-value variable env)
  (let ((binding (find-binding variable env)))
    (if binding
        (binding-value binding)
        (error "Unbound variable -- LOOKUP" variable))))

;; A set! records the old value so that unset! can restore it.
(define (set-binding-value! binding value)
  (let ((old-value (binding-value binding)))
    (set-car! (cdr binding) value)
    (set-car! (cddr binding)
              (cons old-value (binding-history binding)))
    'ok))

;; A define updates the current binding but is not itself undoable.
(define (define-binding-value! binding value)
  (set-car! (cdr binding) value)
  (set-car! (cddr binding) '())
  'ok)

;; Undo the most recent set!.  With an empty history, do nothing.
(define (unset-binding-value! binding)
  (let ((history (binding-history binding)))
    (if (null? history)
        'ok
        (begin
          (set-car! (cdr binding) (car history))
          (set-car! (cddr binding) (cdr history))
          'ok))))

(define (set-variable-value! variable value env)
  (let ((binding (find-binding variable env)))
    (if binding
        (set-binding-value! binding value)
        (error "Unbound variable -- SET!" variable))))

(define (unset-variable-value! variable env)
  (let ((binding (find-binding variable env)))
    (if binding
        (unset-binding-value! binding)
        (error "Unbound variable -- UNSET!" variable))))

(define (define-variable! variable value env)
  (if (null? env)
      (error "Cannot define in the empty environment" variable)
      (let* ((frame (first-frame env))
             (binding (find-in-frame variable frame)))
        (if binding
            (define-binding-value! binding value)
            (begin
              (add-binding-to-frame! variable value frame)
              'ok)))))

;; Small convenience procedure used by some evaluator examples.
(define (write-line value)
  (write value)
  (newline))

;; Primitive procedures visible inside the interpreted language.
(define (primitive-procedures)
  (list
   (list 'car car) (list 'cdr cdr) (list 'cons cons)
   (list 'set-car! set-car!) (list 'set-cdr! set-cdr!)
   (list 'pair? pair?) (list 'null? null?) (list 'list? list?)
   (list 'list list) (list 'length length) (list 'list-ref list-ref)
   (list 'append append) (list 'reverse reverse)
   (list 'caar caar) (list 'cadr cadr) (list 'cdar cdar) (list 'cddr cddr)
   (list 'caaar caaar) (list 'caadr caadr) (list 'cadar cadar)
   (list 'caddr caddr) (list 'cdaar cdaar) (list 'cdadr cdadr)
   (list 'cddar cddar) (list 'cdddr cdddr) (list 'cadddr cadddr)
   (list '+ +) (list '- -) (list '* *) (list '/ /)
   (list '= =) (list '< <) (list '> >) (list '<= <=) (list '>= >=)
   (list 'abs abs) (list 'max max) (list 'min min)
   (list 'quotient quotient) (list 'remainder remainder) (list 'modulo modulo)
   (list 'sqrt sqrt) (list 'expt expt)
   (list 'zero? zero?) (list 'positive? positive?)
   (list 'negative? negative?) (list 'even? even?) (list 'odd? odd?)
   (list 'integer? integer?) (list 'number? number?)
   (list 'boolean? boolean?) (list 'string? string?) (list 'char? char?)
   (list 'symbol? symbol?) (list 'not not)
   (list 'eq? eq?) (list 'eqv? eqv?) (list 'equal? equal?)
   (list 'memq memq) (list 'memv memv) (list 'member member)
   (list 'assq assq) (list 'assv assv) (list 'assoc assoc)
   (list 'display display) (list 'write write) (list 'newline newline)
   (list 'write-line write-line)
   (list 'string-append string-append)
   (list 'symbol->string symbol->string)
   (list 'string->symbol string->symbol)))

(define (primitive-procedure-names)
  (map car (primitive-procedures)))

(define (primitive-procedure-objects)
  (map (lambda (procedure)
         (list 'primitive (cadr procedure)))
       (primitive-procedures)))

(define (primitive-procedure? procedure)
  (and (pair? procedure) (eq? (car procedure) 'primitive)))

(define (primitive-implementation procedure)
  (cadr procedure))

(define (apply-primitive-procedure procedure arguments)
  (apply (primitive-implementation procedure) arguments))

;; Create a fresh top-level environment for the evaluator.
(define (setup-environment)
  (let ((initial-env
         (extend-environment (primitive-procedure-names)
                             (primitive-procedure-objects)
                             the-empty-environment)))
    (define-variable! 'true #t initial-env)
    (define-variable! 'false #f initial-env)
    initial-env))

(define the-global-environment (setup-environment))

(define (refresh-global-environment)
  (set! the-global-environment (setup-environment))
  'done)
