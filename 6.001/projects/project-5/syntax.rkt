#lang sicp

;; syntax.rkt -- MIT 6.001 Project 5
;; Selectors and constructors for Scheme expressions.

(#%provide
 tagged-list? self-evaluating?
 quoted? text-of-quotation variable?
 assignment? assignment-variable assignment-value make-assignment
 unset? unset-variable make-unset
 definition? definition-variable definition-value make-define
 lambda? lambda-parameters lambda-body make-lambda
 if? if-predicate if-consequent if-alternative make-if
 cond? cond-clauses first-cond-clause rest-cond-clauses make-cond
 let? let-bindings let-bound-variables let-values let-body make-let
 let*? let*-bindings let*-body make-let*
 begin? begin-actions last-exp? first-exp rest-exps make-begin sequence->exp
 application? operator operands no-operands? first-operand rest-operands
 make-application do-while? do-while-body do-while-test
 and? and-exprs make-and or? or-exprs make-or
 case? case-key case-clauses case-clause-datums case-clause-actions make-case)

(define (tagged-list? exp tag)
  (and (pair? exp) (eq? (car exp) tag)))

(define (self-evaluating? exp)
  (or (number? exp) (string? exp) (boolean? exp) (char? exp)))

(define (quoted? exp) (tagged-list? exp 'quote))
(define (text-of-quotation exp) (cadr exp))

(define (variable? exp) (symbol? exp))

;; Assignment: (set! variable expression)
(define (assignment? exp) (tagged-list? exp 'set!))
(define (assignment-variable exp) (cadr exp))
(define (assignment-value exp) (caddr exp))
(define (make-assignment variable expression)
  (list 'set! variable expression))

;; Exercise 5: undoing assignment: (unset! variable)
(define (unset? exp) (tagged-list? exp 'unset!))
(define (unset-variable exp) (cadr exp))
(define (make-unset variable) (list 'unset! variable))

;; Definition, including procedure-definition shorthand.
(define (definition? exp) (tagged-list? exp 'define))
(define (definition-variable exp)
  (if (symbol? (cadr exp))
      (cadr exp)
      (caadr exp)))
(define (definition-value exp)
  (if (symbol? (cadr exp))
      (caddr exp)
      (make-lambda (cdadr exp) (cddr exp))))
(define (make-define variable expression)
  (list 'define variable expression))

;; Lambda expressions.
(define (lambda? exp) (tagged-list? exp 'lambda))
(define (lambda-parameters exp) (cadr exp))
(define (lambda-body exp) (cddr exp))
(define (make-lambda parameters body)
  (cons 'lambda (cons parameters body)))

;; If expressions.  Exercise 2 permits an omitted alternative.
(define (if? exp) (tagged-list? exp 'if))
(define (if-predicate exp) (cadr exp))
(define (if-consequent exp) (caddr exp))
(define (if-alternative exp)
  (if (null? (cdddr exp)) #f (cadddr exp)))
(define (make-if predicate consequent alternative)
  (list 'if predicate consequent alternative))

;; Cond expressions.
(define (cond? exp) (tagged-list? exp 'cond))
(define (cond-clauses exp) (cdr exp))
(define first-cond-clause car)
(define rest-cond-clauses cdr)
(define (make-cond clauses) (cons 'cond clauses))

;; Let expressions.
(define (let? exp) (tagged-list? exp 'let))
(define (let-bindings exp) (cadr exp))
(define (let-bound-variables exp) (map car (let-bindings exp)))
(define (let-values exp) (map cadr (let-bindings exp)))
(define (let-body exp) (cddr exp))
(define (make-let bindings body)
  (cons 'let (cons bindings body)))

;; Exercise 4: sequential let* expressions.
(define (let*? exp) (tagged-list? exp 'let*))
(define (let*-bindings exp) (cadr exp))
(define (let*-body exp) (cddr exp))
(define (make-let* bindings body)
  (cons 'let* (cons bindings body)))

;; Begin and expression sequences.
(define (begin? exp) (tagged-list? exp 'begin))
(define (begin-actions exp) (cdr exp))
(define (last-exp? seq) (null? (cdr seq)))
(define (first-exp seq) (car seq))
(define (rest-exps seq) (cdr seq))
(define (make-begin seq) (cons 'begin seq))
(define (sequence->exp seq)
  (cond ((null? seq) (list 'quote '()))
        ((last-exp? seq) (first-exp seq))
        (else (make-begin seq))))

;; Procedure applications.
(define (application? exp) (pair? exp))
(define (operator exp) (car exp))
(define (operands exp) (cdr exp))
(define (no-operands? args) (null? args))
(define (first-operand args) (car args))
(define (rest-operands args) (cdr args))
(define (make-application procedure arguments)
  (cons procedure arguments))

;; Exercise 3: do...while has the shape
;; (do expression ... while test)
(define (do-while? exp)
  (and (tagged-list? exp 'do)
       (>= (length exp) 4)
       (eq? (list-ref exp (- (length exp) 2)) 'while)))

(define (do-while-body exp)
  (define (body-before-while items)
    (cond ((null? items) '())
          ((eq? (car items) 'while) '())
          (else (cons (car items)
                      (body-before-while (cdr items))))))
  (body-before-while (cdr exp)))

(define (do-while-test exp)
  (car (reverse exp)))

;; Exercise 7: short-circuit boolean combinations.
(define (and? exp) (tagged-list? exp 'and))
(define and-exprs cdr)
(define (make-and expressions) (cons 'and expressions))
(define (or? exp) (tagged-list? exp 'or))
(define or-exprs cdr)
(define (make-or expressions) (cons 'or expressions))

;; Exercise 8: case expressions.
(define (case? exp) (tagged-list? exp 'case))
(define (case-key exp) (cadr exp))
(define (case-clauses exp) (cddr exp))
(define (case-clause-datums clause) (car clause))
(define (case-clause-actions clause) (cdr clause))
(define (make-case key clauses)
  (cons 'case (cons key clauses)))
