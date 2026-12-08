#lang sicp
;; 
;;  The play-loop procedure takes as its  arguments two prisoner's
;;  dilemma strategies, and plays an iterated game of approximately
;;  one hundred rounds.  A strategy is a procedure that takes
;;  two arguments: a history of the player's previous plays and 
;;  a history of the other player's previous plays.  The procedure
;;  returns either a "c" for cooperate or a "d" for defect.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (play-loop strat0 strat1)
  (define (play-loop-iter strat0 strat1 count history0 history1 limit)
    (cond ((= count limit) (print-out-results history0 history1 limit))
	  (else (let ((result0 (strat0 history0 history1))
		      (result1 (strat1 history1 history0)))
		  (play-loop-iter strat0 strat1 (+ count 1)
				  (extend-history result0 history0)
				  (extend-history result1 history1)
				  limit)))))
  (play-loop-iter strat0 strat1 0 the-empty-history the-empty-history
		  (+ 90 (random 21))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  The following procedures are used to compute and print
;;  out the players' scores at the end of an iterated game
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (print-out-results history0 history1 number-of-games)
  (let ((scores (get-scores history0 history1)))
    (newline)
    (display "Player 1 Score:  ")
    (display (* 1.0 (/ (car scores) number-of-games)))
    (newline)
    (display "Player 2 Score:  ")
    (display (* 1.0 (/ (cadr scores) number-of-games)))
    (newline)))

(define (get-scores history0 history1)
  (define (get-scores-helper history0 history1 score0 score1)
    (cond ((empty-history? history0)
	   (list score0 score1))
	  (else (let ((game (make-play (most-recent-play history0)
				       (most-recent-play history1))))
		  (get-scores-helper (rest-of-plays history0)
				     (rest-of-plays history1)
				     (+ (get-player-points 0 game) score0)
				     (+ (get-player-points 1 game) score1))))))
  (get-scores-helper history0 history1 0 0))

(define (get-player-points num game)
  (list-ref (get-point-list game) num))

(define *game-association-list*
  ;; format is that first sublist identifies the players' choices 
  ;; with "c" for cooperate and "d" for defect; and that second sublist 
  ;; specifies payout for each player
  '((("c" "c") (3 3))
    (("c" "d") (0 5))
    (("d" "c") (5 0))
    (("d" "d") (1 1))))

(define (get-point-list game)
  (cadr (extract-entry game *game-association-list*)))

(define make-play list)

(define (extract-entry play game-association-list)
  (define (extract-entry-helper play cur-game-list remaining-game-association-list)
    (cond
      ((equal? play (car cur-game-list)) cur-game-list)
      ((null? remaining-game-association-list) #f)
      (else (extract-entry-helper
              play
              (car remaining-game-association-list)
              (cdr remaining-game-association-list)))))
  
  (if (null? game-association-list)
    #f
    (extract-entry-helper play (car game-association-list) (cdr game-association-list))))

; (define a-play (make-play "c" "d"))
; (extract-entry a-play *game-association-list*) ; Value: (("c" "d") (0 5))

; (extract-entry '("c" "d") *game-association-list*)
; (extract-entry '("d" "d") *game-association-list*)
; (extract-entry '("c" "d") '())

(define the-empty-history '())

(define extend-history cons)
(define empty-history? null?)

(define most-recent-play car)
(define rest-of-plays cdr)

;; A sampler of strategies

(define (NASTY my-history other-history)
  "d")

(define (PATSY my-history other-history)
  "c")

(define (SPASTIC my-history other-history)
  (if (= (random 2) 0)
      "c"
      "d"))

(define (EGALITARIAN  my-history other-history)
  (define (count-instances-of test hist)
    (cond ((empty-history? hist) 0)
	  ((string=? (most-recent-play hist) test)
	   (+ (count-instances-of test (rest-of-plays hist)) 1))
	  (else (count-instances-of test (rest-of-plays hist)))))
  (let ((ds (count-instances-of "d" other-history))
	(cs (count-instances-of "c" other-history)))
    (if (> ds cs) "d" "c")))

(define (EYE-FOR-EYE my-history other-history)
  (if (empty-history? my-history)
      "c"
      (most-recent-play other-history)))

#|
Problem 3:
The original implementation traverses other-history twice to count cooperations and 
defections, which isn't the most efficient since the work is related.
Alyssa's implementation traverses it once, maintaining both counters.
The time complexities are:
 - For the original one: O(2n) ~ O(n)
 - For Alyssa's implementation:  O(n)
so they're asymptotically equivalent.
However Alyssa's implementation reduces redundant work and should generally be faster.
|#

(define (EYE-FOR-TWO-EYES my-history other-history)
  (cond
    ((or (empty-history? other-history)
         (empty-history? (rest-of-plays other-history))) "c")
    ((or (string=? (most-recent-play other-history) "c")
         (string=? (most-recent-play (rest-of-plays other-history)) "c"))
         "c")
    (else "d")))

#|
(EYE-FOR-TWO-EYES '() '()) ; Expected: "c"
(EYE-FOR-TWO-EYES '() '("d")) ; Expected: "c"
(EYE-FOR-TWO-EYES '("c" "c") '("d" "d")) ; Expected: "d"
(EYE-FOR-TWO-EYES '("d" "d") '("d" "c")) ; Expected: "c"
|#

#|
(define named-strategies
  (list (list "NASTY" NASTY)
        (list "PATSY" PATSY)
        (list "EYE-FOR-EYE" EYE-FOR-EYE)
        (list "EYE-FOR-TWO-EYES" EYE-FOR-TWO-EYES)
        (list "SPASTIC" SPASTIC)
        (list "EGALITARIAN" EGALITARIAN)))

(for-each
  (lambda (strategy1)
    (for-each 
      (lambda (strategy2)
        (newline)
        (display (car strategy1))
        (display " vs ")
        (display (car strategy2))
        (newline)
        (play-loop (cadr strategy1) (cadr strategy2)))
      named-strategies))
  named-strategies)
|#

#|
Problem 4:
EYE-FOR-TWO-EYES cooperates with friendly strategies, however, against
NASTY and SPASTIC it starts cooperating but eventually defects when they
defect twice in a row.
|#

(define (make-eye-for-n-eyes n)
  (define (helper history remaining)
    (cond ((= remaining 0) "d")
          ((empty-history? history) "c")
          ((string=? (most-recent-play history) "c") "c")
          (else (helper (rest-of-plays history) (- remaining 1)))))
  (if (or (not (integer? n)) (<= n 0))
    (error "n must be a positive integer")
    (lambda (my-history other-history)
      (helper other-history n))))

#|
((make-eye-for-n-eyes 2) '() '()) ; Expected: "c"
((make-eye-for-n-eyes 2) '() '("d")) ; Expected: "c"
((make-eye-for-n-eyes 2) '("c" "c") '("d" "d")) ; Expected: "d"
((make-eye-for-n-eyes 2) '("d" "d") '("d" "c")) ; Expected: "c"
((make-eye-for-n-eyes 3) '() '("d" "d" "d")) ; Expected: "d"
|#

(define (make-rotating-strategy strat0 strat1 freq0 freq1)
  (lambda (my-history other-history)
    (if (< (modulo (length my-history) (+ freq0 freq1)) freq0)
      (strat0 my-history other-history)
      (strat1 my-history other-history))))

(define rotating-test
  (make-rotating-strategy NASTY PATSY 2 3))

#|
(rotating-test '() '()) ; Expected: "d"  (Round 1: NASTY)
(rotating-test '("c") '("c")) ; Expected: "d"  (Round 2: NASTY)
(rotating-test '("c" "c") '("c" "c")) ; Expected: "c"  (Round 3: PATSY)
(rotating-test '("c" "c" "c" "c") '("c" "c" "c" "c")) ; Expected: "c"  (Round 5: PATSY)
(rotating-test '("c" "c" "c" "c" "c") '("c" "c" "c" "c" "c")) ; Expected: "d"  (Round 6: NASTY)
|#

(define (make-higher-order-spastic strategies)
  (if (null? strategies)
      (error "Strategy list cannot be empty")
      (lambda (my-history other-history)
        ((list-ref strategies
                   (modulo (length my-history)
                           (length strategies)))
         my-history
         other-history))))

#|
(define HOS (make-higher-order-spastic (list NASTY PATSY SPASTIC)))

(HOS '() '())                       ; "d", NASTY
(HOS '("c") '("c"))                 ; "c", PATSY
(HOS '("c" "c" "c") '("c" "c" "c")) ; "d", NASTY
|#

(define (gentle strat gentleness-factor)
  (lambda (my-history other-history)
    (let ((move (strat my-history other-history)))
      (if (string=? move "c")
          "c"
          (if (< (random 100) (* gentleness-factor 100))
              "c"
              "d")))))

(define slightly-gentle-Nasty (gentle NASTY 0.1))
(define slightly-gentle-Eye-for-Eye (gentle EYE-FOR-EYE 0.1))

#|
((gentle NASTY 0) '() '()) ; "d"
((gentle NASTY 1) '() '()) ; "c"
((gentle PATSY 0.1) '() '()) ; "c"
((gentle EYE-FOR-EYE 0.1) '() '()) ; "c"
|#

;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; code to use in 3 player game
;;	    

(define *game-association-list-3*
  (list (list (list "c" "c" "c") (list 4 4 4))
        (list (list "c" "c" "d") (list 2 2 5))
        (list (list "c" "d" "c") (list 2 5 2))
        (list (list "d" "c" "c") (list 5 2 2))
        (list (list "c" "d" "d") (list 0 3 3))
        (list (list "d" "c" "d") (list 3 0 3))
        (list (list "d" "d" "c") (list 3 3 0))
        (list (list "d" "d" "d") (list 1 1 1))))

(define (play-loop-3 strat0 strat1 strat2)
  (define (play-loop-iter strat0 strat1 strat2 count
                          history0 history1 history2 limit)
    (cond ((= count limit)
           (print-out-results-3 history0 history1 history2 limit))
          (else
           (let ((result0 (strat0 history0 history1 history2))
                 (result1 (strat1 history1 history0 history2))
                 (result2 (strat2 history2 history0 history1)))
             (play-loop-iter strat0 strat1 strat2 (+ count 1)
                             (extend-history result0 history0)
                             (extend-history result1 history1)
                             (extend-history result2 history2)
                             limit)))))
  (play-loop-iter strat0 strat1 strat2 0
                  the-empty-history the-empty-history the-empty-history
                  (+ 90 (random 21))))

(define (print-out-results-3 history0 history1 history2 number-of-games)
  (let ((scores (get-scores-3 history0 history1 history2)))
    (newline)
    (display "Player 1 Score:  ")
    (display (* 1.0 (/ (car scores) number-of-games)))
    (newline)
    (display "Player 2 Score:  ")
    (display (* 1.0 (/ (cadr scores) number-of-games)))
    (newline)
    (display "Player 3 Score:  ")
    (display (* 1.0 (/ (caddr scores) number-of-games)))
    (newline)))

(define (get-point-list-3 game)
  (cadr (extract-entry game *game-association-list-3*)))

(define (get-player-points-3 num game)
  (list-ref (get-point-list-3 game) num))

(define (get-scores-3 history0 history1 history2)
  (define (get-scores-helper h0 h1 h2 score0 score1 score2)
    (cond ((empty-history? h0)
           (list score0 score1 score2))
          (else
           (let ((game (make-play
                        (most-recent-play h0)
                        (most-recent-play h1)
                        (most-recent-play h2))))
             (get-scores-helper
              (rest-of-plays h0)
              (rest-of-plays h1)
              (rest-of-plays h2)
              (+ score0 (get-player-points-3 0 game))
              (+ score1 (get-player-points-3 1 game))
              (+ score2 (get-player-points-3 2 game)))))))
  (get-scores-helper history0 history1 history2 0 0 0))

#|
(get-scores-3 '("c") '("c") '("c")) ; Expected: (4 4 4)
(get-scores-3 '("d") '("d") '("d")) ; Expected: (1 1 1)
(get-scores-3 '("c") '("d") '("d")) ; Expected: (0 3 3)
(get-scores-3 '("d") '("c") '("c")) ; Expected: (5 2 2)
|#

(define (PATSY-3 my-history other-history-1 other-history-2)
  "c")

(define (NASTY-3 my-history other-history-1 other-history-2)
  "d")

(define (SPASTIC-3 my-history other-history-1 other-history-2)
  (if (= (random 2) 0)
      "c"
      "d"))

(define (defected-on-previous-round? history)
  (and (not (empty-history? history))
       (string=? (most-recent-play history) "d")))

(define (TOUGH-EYE-FOR-EYE
         my-history other-history-1 other-history-2)

  (if (or (defected-on-previous-round? other-history-1)
          (defected-on-previous-round? other-history-2))
      "d"
      "c"))

(define (SOFT-EYE-FOR-EYE
         my-history other-history-1 other-history-2)

  (if (and (defected-on-previous-round? other-history-1)
           (defected-on-previous-round? other-history-2))
      "d"
      "c"))

#|
(play-loop-3 PATSY-3 PATSY-3 PATSY-3)

(play-loop-3
  TOUGH-EYE-FOR-EYE
  NASTY-3
  PATSY-3)
|#

(define (make-combined-strategies strat1 strat2 combine)
  (lambda (my-history other-history-1 other-history-2)
    (let ((result1 (strat1 my-history other-history-1))
          (result2 (strat2 my-history other-history-2)))
      (combine result1 result2))))

(define TOUGH-COMBINED
  (make-combined-strategies
    EYE-FOR-EYE
    EYE-FOR-EYE
    (lambda (r1 r2)
      (if (or (string=? r1 "d")
              (string=? r2 "d"))
          "d"
          "c"))))

#|
(TOUGH-COMBINED '() '() '()) ; Expected: "c"
(TOUGH-COMBINED '("c") '("d") '("c")) ; Expected: "d"
(TOUGH-COMBINED '("c") '("c") '("d")) ; Expected: "d"
(TOUGH-COMBINED '("c") '("c") '("c")) ; Expected: "c"
|#

(define RANDOM-COMBINED
  (make-combined-strategies
    EYE-FOR-EYE
    EGALITARIAN
    (lambda (r1 r2)
      (if (= (random 2) 0)
          r1
          r2))))
#|
(play-loop-3 TOUGH-COMBINED RANDOM-COMBINED PATSY-3)
|#

(define (make-summary-entry cooperations defections total)
  (list cooperations defections total))

(define (summary-entry-cooperations entry)
  (car entry))

(define (summary-entry-defections entry)
  (cadr entry))

(define (summary-entry-total entry)
  (caddr entry))

(define (make-history-summary-record cc cd dd)
  (list cc cd dd))

(define (history-summary-cc summary)
  (car summary))

(define (history-summary-cd summary)
  (cadr summary))

(define (history-summary-dd summary)
  (caddr summary))

(define (update-summary-entry entry move)
  (if (string=? move "c")
      (make-summary-entry
       (+ 1 (summary-entry-cooperations entry))
       (summary-entry-defections entry)
       (+ 1 (summary-entry-total entry)))
      (make-summary-entry
       (summary-entry-cooperations entry)
       (+ 1 (summary-entry-defections entry))
       (+ 1 (summary-entry-total entry)))))

(define (make-history-summary hist0 hist1 hist2)
  (define initial-summary
    (make-history-summary-record
     (make-summary-entry 0 0 0)
     (make-summary-entry 0 0 0)
     (make-summary-entry 0 0 0)))

  (define (helper h0 h1 h2 summary)
    (cond
      ((or (null? h0)
           (null? h1)
           (null? (cdr h1))
           (null? h2)
           (null? (cdr h2)))
       summary)

      (else
       (let ((my-move (car h0))
             (opponent-1-move (cadr h1))
             (opponent-2-move (cadr h2)))
         (let ((updated-summary
                (cond
                  ((and (string=? opponent-1-move "c")
                        (string=? opponent-2-move "c"))
                   (make-history-summary-record
                    (update-summary-entry
                     (history-summary-cc summary)
                     my-move)
                    (history-summary-cd summary)
                    (history-summary-dd summary)))

                  ((or (string=? opponent-1-move "c")
                       (string=? opponent-2-move "c"))
                   (make-history-summary-record
                    (history-summary-cc summary)
                    (update-summary-entry
                     (history-summary-cd summary)
                     my-move)
                    (history-summary-dd summary)))

                  (else
                   (make-history-summary-record
                    (history-summary-cc summary)
                    (history-summary-cd summary)
                    (update-summary-entry
                     (history-summary-dd summary)
                     my-move))))))
           (helper (cdr h0)
                   (cdr h1)
                   (cdr h2)
                   updated-summary))))))

  (helper hist0 hist1 hist2 initial-summary))

(define summary-example
  (make-history-summary
   (list "c" "c" "d" "d" "c" "d" "c" "c")
   (list "c" "c" "c" "d" "d" "c" "d" "c")
   (list "c" "c" "d" "d" "d" "c" "c" "c")))

#|
summary-example
|#

(define (get-entry-probability entry)
  (cond ((= (summary-entry-total entry) 0)
    '())
    (else (/ (summary-entry-cooperations entry)
       (summary-entry-total entry)))))

#|
(get-entry-probability '(1 1 2))
(get-entry-probability '(0 0 0))
|#

(define (get-probability-of-c summary)
  (list
    (get-entry-probability (history-summary-cc summary))
    (get-entry-probability (history-summary-cd summary))
    (get-entry-probability (history-summary-dd summary))))

#|
(define summary
  (make-history-summary
    '("c" "c" "c" "c")
    '("d" "d" "d" "c")
    '("d" "d" "c" "c")))

(get-probability-of-c summary) ; Expected: (1 1 1)

(define new-summary
  (make-history-summary
    '("c" "c" "c" "d" "c")
    '("d" "c" "d" "d" "c")
    '("d" "c" "c" "c" "c")))

(get-probability-of-c new-summary) ; Expected: (0.5 1 ())
|#

;; in expected-values: #f = don't care 
;;                      X = actual-value needs to be #f or X 

(define (test-entry expected-values actual-values)
  (cond ((null? expected-values)
         (null? actual-values))
        ((null? actual-values)
         #f)
        ((or (not (car expected-values))
             (not (car actual-values))
             (and (number? (car expected-values))
                  (number? (car actual-values))
                  (= (car expected-values)
                     (car actual-values))))
         (test-entry (cdr expected-values)
                     (cdr actual-values)))
        (else #f)))

(define (is-he-a-fool? hist0 hist1 hist2)
  (test-entry
   (list 1 1 1)
   (get-probability-of-c
    (make-history-summary hist0 hist1 hist2))))

(define (could-he-be-a-fool? hist0 hist1 hist2)
  (test-entry
   (list 1 1 1)
   (map
    (lambda (elt)
      (cond ((null? elt) 1)
            ((= elt 1) 1)
            (else 0)))
    (get-probability-of-c
     (make-history-summary hist0 hist1 hist2)))))

(define (is-soft-eye-for-eye? hist0 hist1 hist2)
  (test-entry
   (list 1 1 0)
   (get-probability-of-c
    (make-history-summary hist0 hist1 hist2))))

(define (dont-tolerate-fools
         my-history other-history-1 other-history-2)
  (cond
    ((< (length my-history) 10) "c")
    ((and
      (could-he-be-a-fool?
       other-history-1 my-history other-history-2)
      (could-he-be-a-fool?
       other-history-2 my-history other-history-1))
     "d")
    (else "c")))

(define ten-coops
  '("c" "c" "c" "c" "c"
    "c" "c" "c" "c" "c"))

(is-he-a-fool? ten-coops ten-coops ten-coops) ; Expected: #f

(dont-tolerate-fools '() '() '()) ; Expected: "c"
(dont-tolerate-fools ten-coops ten-coops ten-coops) ; Expected: "d"