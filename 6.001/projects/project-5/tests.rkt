#lang sicp

;; tests.rkt -- Regression tests for the Project 5 evaluator.
;; Run with: racket tests.rkt

(#%require "meval.rkt")

(define (check-equal label actual expected)
  (if (equal? actual expected)
      (begin
        (display "PASS: ") (display label) (newline)
        #t)
      (begin
        (display "FAIL: ") (display label)
        (display " -- got ") (write actual)
        (display ", expected ") (write expected)
        (newline)
        #f)))

(define (check-true label value)
  (check-equal label (if value #t #f) #t))

(define (run-tests)
  (let ((env (setup-environment)))
    ;; Exercise 1: additional primitives.
    (check-equal "primitive multiplication"
                 (m-eval '(* 6 7) env) 42)
    (check-equal "primitive cadr"
                 (m-eval '(cadr '(a b c)) env) 'b)

    ;; Exercise 2: an if with no alternative evaluates to #f on false.
    (check-equal "if without alternative, false test"
                 (m-eval '(if #f 12) env) #f)
    (check-equal "if without alternative, true test"
                 (m-eval '(if #t 12) env) 12)

    ;; Exercise 3: direct do...while evaluation; body runs before test.
    (m-eval '(define direct-loop-count 0) env)
    (check-equal "direct do...while returns done"
                 (eval-do-while
                  '(do (set! direct-loop-count (+ direct-loop-count 1))
                       while (< direct-loop-count 3))
                  env)
                 'done)
    (check-equal "direct do...while runs body three times"
                 (m-eval 'direct-loop-count env) 3)

    ;; Exercise 4: let* bindings are evaluated sequentially.
    (m-eval '(define i 1) env)
    (check-equal "let* sees earlier binding"
                 (m-eval '(let* ((i 3) (j (* i 2))) (list i j)) env)
                 '(3 6))

    ;; Exercise 5: set! history is restored one assignment at a time.
    (m-eval '(define undo-value 4) env)
    (m-eval '(set! undo-value 5) env)
    (m-eval '(set! undo-value 6) env)
    (m-eval '(unset! undo-value) env)
    (check-equal "first unset! restores 5"
                 (m-eval 'undo-value env) 5)
    (m-eval '(unset! undo-value) env)
    (check-equal "second unset! restores 4"
                 (m-eval 'undo-value env) 4)
    (m-eval '(unset! undo-value) env)
    (check-equal "unset! with empty history changes nothing"
                 (m-eval 'undo-value env) 4)

    ;; Exercise 6: do...while is desugared and then evaluated.
    (check-equal "transformed do...while result"
                 (m-eval '(let ((x 0))
                            (do (set! x (+ x 1)) while (< x 3))
                            x)
                         env)
                 3)

    ;; Exercise 7: and/or short-circuit and preserve Scheme's return values.
    (check-equal "and returns its last value"
                 (m-eval '(and 2 3 4) env) 4)
    (check-equal "and short-circuits"
                 (m-eval '(and #t #f (/ 1 0)) env) #f)
    (check-equal "or returns its first non-false value"
                 (m-eval '(or #f 17 18) env) 17)
    (m-eval '(define or-counter 0) env)
    (m-eval '(or (begin (set! or-counter (+ or-counter 1)) 'found)
                 (begin (set! or-counter (+ or-counter 1)) 'not-found))
            env)
    (check-equal "or evaluates the successful operand once"
                 (m-eval 'or-counter env) 1)

    ;; Exercise 8: case conversion and single evaluation of the key.
    (check-true "case->cond constructs a cond expression"
                (eq? (car (caddr (case->cond
                                  '(case 'b ((b) 'matched) (else 'other)))))
                     'cond))
    (check-equal "case selects the matching clause"
                 (m-eval '(case 'b
                            ((a) 'first)
                            ((b c) 'second)
                            (else 'other))
                         env)
                 'second)
    (m-eval '(define case-counter 0) env)
    (check-equal "case evaluates its key once"
                 (m-eval '(case (begin
                                 (set! case-counter (+ case-counter 1))
                                 'b)
                            ((a) 1)
                            ((b c) 2)
                            (else 3))
                         env)
                 2)
    (check-equal "case key side effect occurred once"
                 (m-eval 'case-counter env) 1)

    ;; Exercise 9: names-used-in and fresh-symbol.
    (check-equal "names-used-in lambda example"
                 (names-used-in '(lambda (x y) (+ 2 3)))
                 '(+ y x))
    (check-equal "fresh-symbol example from the handout"
                 (fresh-symbol '(+ not z val y x))
                 '+notzvalyxunused)
    (check-true "names-used-in finds loop in a do body"
                (memq 'loop
                      (names-used-in
                       '(do (display (* loop x x))
                            (set! x (+ x 1))
                            while (< x n)))))

    ;; Exercise 9 capture demonstration.  The fixed temporary in the unsafe
    ;; transformation captures the user's outer or-value and returns #f.
    (let ((unsafe-exp (or->if/unsafe '(or #f or-value))))
      (check-equal "unsafe or transformation demonstrates name capture"
                   (m-eval (list 'let
                                 (list (list 'or-value 99))
                                 unsafe-exp)
                           env)
                   #f))
    ;; The real evaluator uses the fresh-symbol version, so the same source
    ;; expression correctly returns the outer variable's value.
    (check-equal "fresh-symbol or transformation prevents name capture"
                 (m-eval '(let ((or-value 99)) (or #f or-value)) env)
                 99)

    (check-equal "optional quasiquote or transformation"
                 (m-eval (or->if/quasiquote '(or #f 23 24)) env)
                 23)

    'tests-complete))

(run-tests)
