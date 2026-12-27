#lang sicp

;; meval.rkt -- MIT 6.001 Project 5
;; Evaluator and derived-expression transformations.

(#%require "syntax.rkt" "environment.rkt")

(#%provide
 m-eval m-apply list-of-values eval-if eval-sequence eval-assignment
 eval-unset eval-definition eval-do-while eval-let* let->application
 let*->nested-lets cond->if do-while->transformed and->if or->if/unsafe
 or->if or->if/quasiquote case-clause-body-expressions case-referenced-names
 case->cond no-names single-name add-name fold-right merge-names
 used-in-sequence names-used-in-formals names-used-in-bindings names-used-in
 symbol-append fresh-symbol input-prompt output-prompt driver-loop
 setup-environment)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The meta-circular evaluator
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (m-eval exp env)
  (cond ((self-evaluating? exp) exp)
        ((variable? exp) (lookup-variable-value exp env))
        ((quoted? exp) (text-of-quotation exp))
        ((assignment? exp) (eval-assignment exp env))
        ((unset? exp) (eval-unset exp env))
        ((definition? exp) (eval-definition exp env))
        ((if? exp) (eval-if exp env))
        ((lambda? exp)
         (make-procedure (lambda-parameters exp) (lambda-body exp) env))
        ((begin? exp) (eval-sequence (begin-actions exp) env))
        ((cond? exp) (m-eval (cond->if exp) env))
        ((let*? exp) (eval-let* exp env))
        ((let? exp) (m-eval (let->application exp) env))
        ;; Exercise 6: the loop is transformed to a begin/if expression.
        ((do-while? exp) (m-eval (do-while->transformed exp) env))
        ;; Exercises 7 and 8: derived expressions.
        ((and? exp) (m-eval (and->if exp) env))
        ((or? exp) (m-eval (or->if exp) env))
        ((case? exp) (m-eval (case->cond exp) env))
        ((application? exp)
         (m-apply (m-eval (operator exp) env)
                  (list-of-values (operands exp) env)))
        (else (error "Unknown expression type -- EVAL" exp))))

(define (m-apply procedure arguments)
  (cond ((primitive-procedure? procedure)
         (apply-primitive-procedure procedure arguments))
        ((compound-procedure? procedure)
         (eval-sequence
          (procedure-body procedure)
          (extend-environment (procedure-parameters procedure)
                              arguments
                              (procedure-environment procedure))))
        (else (error "Unknown procedure type -- APPLY" procedure))))

;; Evaluate procedure arguments from left to right.
(define (list-of-values expressions env)
  (if (no-operands? expressions)
      '()
      (let ((first-value (m-eval (first-operand expressions) env)))
        (cons first-value
              (list-of-values (rest-operands expressions) env)))))

(define (eval-if exp env)
  (if (m-eval (if-predicate exp) env)
      (m-eval (if-consequent exp) env)
      (m-eval (if-alternative exp) env)))

(define (eval-sequence expressions env)
  (cond ((null? expressions) '())
        ((last-exp? expressions)
         (m-eval (first-exp expressions) env))
        (else
         (m-eval (first-exp expressions) env)
         (eval-sequence (rest-exps expressions) env))))

(define (eval-assignment exp env)
  (set-variable-value! (assignment-variable exp)
                       (m-eval (assignment-value exp) env)
                       env))

(define (eval-unset exp env)
  (unset-variable-value! (unset-variable exp) env))

(define (eval-definition exp env)
  (define-variable! (definition-variable exp)
                    (m-eval (definition-value exp) env)
                    env))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Exercise 3: direct evaluation of do...while
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Retained as the direct implementation from Exercise 3.  In the final
;; evaluator dispatch, Exercise 6 uses do-while->transformed instead.
(define (eval-do-while exp env)
  (let loop ()
    (eval-sequence (do-while-body exp) env)
    (if (m-eval (do-while-test exp) env)
        (loop)
        'done)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Exercise 4: sequential evaluation of let*
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (eval-let* exp env)
  (let loop ((bindings (let*-bindings exp))
             (current-env env))
    (if (null? bindings)
        (eval-sequence (let*-body exp) current-env)
        (let* ((binding (car bindings))
               (variable (car binding))
               (value (m-eval (cadr binding) current-env))
               (next-env (extend-environment (list variable)
                                             (list value)
                                             current-env)))
          (loop (cdr bindings) next-env)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Derived-expression transformations
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Ordinary let is transformed to an application of a lambda.
(define (let->application exp)
  (make-application
   (make-lambda (let-bound-variables exp) (let-body exp))
   (let-values exp)))

;; Exercise 4 helper: express let* as nested one-binding lets.
(define (let*->nested-lets exp)
  (let ((bindings (let*-bindings exp))
        (body (let*-body exp)))
    (if (null? bindings)
        (sequence->exp body)
        (make-let (list (car bindings))
                  (list (let*->nested-lets
                         (make-let* (cdr bindings) body)))))))

(define (cond->if exp)
  (define (expand clauses)
    (if (null? clauses)
        #f
        (let ((clause (car clauses)))
          (if (eq? (car clause) 'else)
              (sequence->exp (cdr clause))
              (make-if (car clause)
                       (sequence->exp (cdr clause))
                       (expand (cdr clauses)))))))
  (expand (cond-clauses exp)))

;; Exercise 6: do...while executes the body, then checks the test.  When the
;; test is true, the original do expression is evaluated again.  This follows
;; the handout's hint to desugar a loop into an expression containing a
;; do...while subexpression, and it needs no generated helper variable.
(define (do-while->transformed exp)
  (sequence->exp
   (append (do-while-body exp)
           (list (make-if (do-while-test exp)
                          exp
                          (list 'quote 'done))))))

;; Exercise 7: and short-circuits and returns the last value, not just #t.
(define (and->if exp)
  (let ((expressions (and-exprs exp)))
    (cond ((null? expressions) #t)
          ((null? (cdr expressions)) (car expressions))
          (else
           (make-if (car expressions)
                    (and->if (make-and (cdr expressions)))
                    #f)))))

;; Original, intentionally unsafe version for the Exercise 9 demonstration.
;; Its fixed temporary name can capture a user's variable named or-value.
(define (or->if/unsafe exp)
  (let ((expressions (or-exprs exp)))
    (cond ((null? expressions) #f)
          ((null? (cdr expressions)) (car expressions))
          (else
           (make-application
            (make-lambda
             '(or-value)
             (list (make-if 'or-value
                            'or-value
                            (make-or (cdr expressions)))))
            (list (car expressions)))))))

;; Exercise 7: or returns the first non-#f value and evaluates each operand
;; at most once.  Exercise 9: the temporary is chosen to avoid name capture.
(define (or->if exp)
  (let ((expressions (or-exprs exp)))
    (cond ((null? expressions) #f)
          ((null? (cdr expressions)) (car expressions))
          (else
           (let ((temporary (fresh-symbol (names-used-in exp))))
             (make-application
              (make-lambda
               (list temporary)
               (list (make-if temporary
                              temporary
                              (make-or (cdr expressions)))))
              (list (car expressions))))))))

;; Exercise 10 (optional bonus): a quasiquote version of the same safe or
;; transformation.
(define (or->if/quasiquote exp)
  (let ((expressions (or-exprs exp)))
    (cond ((null? expressions) #f)
          ((null? (cdr expressions)) (car expressions))
          (else
           (let ((temporary (fresh-symbol (names-used-in exp))))
             `(let ((,temporary ,(car expressions)))
                (if ,temporary
                    ,temporary
                    (or ,@(cdr expressions)))))))))

;; Names used in the key and clause bodies.  Kept separate so case->cond can
;; choose a fresh temporary without recursively calling names-used-in on the
;; whole case expression.
(define (case-clause-body-expressions clauses)
  (if (null? clauses)
      '()
      (append (case-clause-actions (car clauses))
              (case-clause-body-expressions (cdr clauses)))))

(define (case-referenced-names exp)
  (merge-names (names-used-in (case-key exp))
               (used-in-sequence
                (case-clause-body-expressions (case-clauses exp)))))

;; Exercise 8: bind the key once, then turn each datum list into a memv test.
(define (case->cond exp)
  (let* ((temporary (fresh-symbol (case-referenced-names exp)))
         (clauses
          (map (lambda (clause)
                 (if (eq? (car clause) 'else)
                     clause
                     (cons (list 'memv
                                 temporary
                                 (list 'quote (case-clause-datums clause)))
                           (case-clause-actions clause))))
               (case-clauses exp))))
    (make-let (list (list temporary (case-key exp)))
              (list (make-cond clauses)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Exercise 9: names-used-in and fresh-symbol
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (no-names) '())
(define (single-name variable) (list variable))

(define (add-name variable names)
  (if (memq variable names)
      names
      (cons variable names)))

(define (fold-right procedure initial-value items)
  (if (null? items)
      initial-value
      (procedure (car items)
                 (fold-right procedure initial-value (cdr items)))))

(define (merge-names first-names second-names)
  (fold-right add-name first-names second-names))

(define (used-in-sequence expressions)
  (fold-right merge-names
              (no-names)
              (map names-used-in expressions)))

;; Count every formal parameter as a name, including dotted formal lists.
(define (names-used-in-formals formals)
  (cond ((null? formals) (no-names))
        ((symbol? formals) (single-name formals))
        ((pair? formals)
         (merge-names (names-used-in (car formals))
                      (names-used-in-formals (cdr formals))))
        (else (no-names))))

(define (names-used-in-bindings bindings)
  (if (null? bindings)
      (no-names)
      (let ((binding (car bindings)))
        (merge-names
         (merge-names (names-used-in (car binding))
                      (names-used-in (cadr binding)))
         (names-used-in-bindings (cdr bindings))))))

(define (names-used-in exp)
  (cond ((self-evaluating? exp) (no-names))
        ((variable? exp) (single-name exp))
        ((quoted? exp) (no-names))
        ((assignment? exp)
         (merge-names (names-used-in (assignment-variable exp))
                      (names-used-in (assignment-value exp))))
        ((unset? exp)
         (names-used-in (unset-variable exp)))
        ((definition? exp)
         (merge-names (names-used-in (definition-variable exp))
                      (names-used-in (definition-value exp))))
        ((if? exp)
         (merge-names
          (names-used-in (if-predicate exp))
          (merge-names (names-used-in (if-consequent exp))
                       (names-used-in (if-alternative exp)))))
        ((lambda? exp)
         (merge-names (names-used-in-formals (lambda-parameters exp))
                      (used-in-sequence (lambda-body exp))))
        ((begin? exp)
         (used-in-sequence (begin-actions exp)))
        ((cond? exp)
         (names-used-in (cond->if exp)))
        ((let? exp)
         (names-used-in (let->application exp)))
        ((let*? exp)
         (names-used-in (let*->nested-lets exp)))
        ((do-while? exp)
         (merge-names (used-in-sequence (do-while-body exp))
                      (names-used-in (do-while-test exp))))
        ((and? exp) (used-in-sequence (and-exprs exp)))
        ((or? exp) (used-in-sequence (or-exprs exp)))
        ((case? exp)
         (names-used-in (case->cond exp)))
        ((application? exp)
         (merge-names (names-used-in (operator exp))
                      (used-in-sequence (operands exp))))
        ((null? exp) (no-names))
        (else (error "Unknown expression type -- NAMES-USED-IN" exp))))

;; The handout's fresh-symbol construction, using Racket's string/symbol
;; conversion in place of MIT Scheme's symbol-append primitive.
(define (symbol-append first-symbol second-symbol)
  (string->symbol
   (string-append (symbol->string first-symbol)
                  (symbol->string second-symbol))))

(define (fresh-symbol free-names)
  (let ((candidate (fold-right symbol-append 'unused free-names)))
    (let loop ((name candidate))
      (if (memq name free-names)
          (loop (symbol-append name 'x))
          name))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Driver loop
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define input-prompt ";;; M-Eval input:")
(define output-prompt ";;; M-Eval value:")

(define (driver-loop)
  (newline)
  (display input-prompt)
  (newline)
  (let ((input (read)))
    (if (eq? input '**quit**)
        'meval-done
        (let ((output (m-eval input the-global-environment)))
          (newline)
          (display output-prompt)
          (newline)
          (write output)
          (newline)
          (driver-loop)))))
