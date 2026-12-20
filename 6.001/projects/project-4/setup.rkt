#lang racket

(require "objsys.rkt"
         "objtypes.rkt")

(provide (all-defined-out))

;;; SETUP.SCM
;;; MIT 6.001 -- Spring 2005

;; Utils to connect places by way of exits.
(define (can-go-both-ways from direction reverse-direction to)
  (create-exit from direction to)
  (create-exit to reverse-direction from))

;; Create the world.
(define (create-world)
  (let ((room-10-250 (create-place (string->symbol "10-250")))
        (lobby-10 (create-place 'lobby-10))
        (grendels-den (create-place 'grendels-den))
        (barker-library (create-place 'barker-library))
        (lobby-7 (create-place 'lobby-7))
        (eecs-hq (create-place 'eecs-hq))
        (eecs-ug-office (create-place 'eecs-ug-office))
        (edgerton-hall (create-place 'edgerton-hall))
        (room-34-301 (create-place (string->symbol "34-301")))
        (stata-center (create-place 'stata-center))
        (room-6001-lab (create-place (string->symbol "6001-lab")))
        (building-13 (create-place 'building-13))
        (great-court (create-place 'great-court))
        (student-center (create-place 'student-center))
        (bexley (create-place 'bexley))
        (baker (create-place 'baker))
        (legal-seafood (create-place 'legal-seafood))
        (graduation-stage (create-place 'graduation-stage)))

    ;; Connect places.
    (can-go-both-ways lobby-10 'up 'down room-10-250)
    (can-go-both-ways grendels-den 'up 'down lobby-10)
    (can-go-both-ways room-10-250 'up 'down barker-library)
    (can-go-both-ways lobby-10 'west 'east lobby-7)
    (can-go-both-ways lobby-7 'west 'east student-center)
    (can-go-both-ways student-center 'south 'north bexley)
    (can-go-both-ways bexley 'west 'east baker)
    (can-go-both-ways lobby-10 'north 'south building-13)
    (can-go-both-ways lobby-10 'south 'north great-court)
    (can-go-both-ways building-13 'north 'south edgerton-hall)
    (can-go-both-ways edgerton-hall 'up 'down room-34-301)
    (can-go-both-ways room-34-301 'up 'down eecs-hq)
    (can-go-both-ways room-34-301 'east 'west stata-center)
    (can-go-both-ways stata-center 'north 'south stata-center)
    (can-go-both-ways stata-center 'up 'down stata-center)
    (can-go-both-ways eecs-hq 'west 'east eecs-ug-office)
    (can-go-both-ways edgerton-hall 'north 'south legal-seafood)
    (can-go-both-ways eecs-hq 'up 'down room-6001-lab)
    (can-go-both-ways legal-seafood 'east 'west great-court)
    (can-go-both-ways great-court 'up 'down graduation-stage)

    ;; Create things.
    (create-thing 'blackboard room-10-250)
    (create-thing 'lovely-trees great-court)
    (create-thing 'flag-pole great-court)
    (create-mobile-thing 'tons-of-code baker)
    (create-mobile-thing 'problem-set room-10-250)
    (create-mobile-thing 'recitation-problem room-10-250)
    (create-mobile-thing 'sicp stata-center)
    (create-mobile-thing 'engineering-book barker-library)
    (create-mobile-thing 'diploma graduation-stage)

    ;; EX 4: rings of obfuscation.
    (create-ring-of-obfuscation 'brass-ring bexley)
    (create-ring-of-obfuscation 'beaver-ring room-6001-lab)

    (list room-10-250 lobby-10 grendels-den barker-library lobby-7
          eecs-hq eecs-ug-office edgerton-hall room-34-301 room-6001-lab
          building-13 great-court stata-center student-center bexley baker
          legal-seafood graduation-stage)))

;; EX 6: helper that makes a spell action work only on people.
(define (only-on-people action)
  (lambda (caster target)
    (if (ask target 'IS-A 'PERSON)
        (action caster target)
        (ask caster 'EMIT
             (list "The spell fizzles: only people are affected, not"
                   (ask target 'NAME))))))

;; All spells exist in the chamber-of-stata. When placing a spell in the
;; outside world, the original spell is cloned.
;;
;; ADD-THING is called explicitly as well as through INSTALL. ADD-THING is
;; idempotent (it checks HAVE-THING?), so this guarantees the chamber contains
;; each spell even if an inherited INSTALL method is changed later.
(define (create-and-place-spell name chamber incant action)
  (let ((new-spell (create-spell name chamber incant action)))
    (ask chamber 'ADD-THING new-spell)
    new-spell))

(define (instantiate-spells)
  (let ((chamber (create-place 'chamber-of-stata)))
    (create-and-place-spell
     'boil-spell chamber "habooic katarnum"
     (only-on-people
      (lambda (caster target)
        (ask target 'EMIT
             (list (ask target 'NAME) "grows boils on their nose")))))
    (create-and-place-spell
     'slug-spell chamber "dagnabbit ekaterin"
     (only-on-people
      (lambda (caster target)
        (ask target 'EMIT
             (list "A slug comes out of" (ask target 'NAME) "'s mouth."))
        (create-mobile-thing 'slug (ask target 'LOCATION)))))
    ;; EX 6: up to 2 units of suffering on people; destroys anything else.
    (create-and-place-spell
     'wind-of-doom chamber "ventus perditionis"
     (lambda (caster target)
       (if (ask target 'IS-A 'PERSON)
           (let ((hits (random 3)))
             (ask target 'EMIT
                  (list "A wind of doom batters" (ask target 'NAME)))
             (when (> hits 0) (ask target 'SUFFER hits caster)))
           (begin
             (ask target 'EMIT
                  (list (ask target 'NAME)
                        "is blown to bits by the wind of doom"))
             (ask target 'DESTROY)))))
    ;; EX 6: accio steals a random possession.
    (create-and-place-spell
     'accio-spell chamber "accio thingamajig"
     (only-on-people
      (lambda (caster target)
        (let ((loot (ask target 'THINGS)))
          (if (null? loot)
              (ask target 'EMIT
                   (list (ask target 'NAME) "has nothing to summon"))
              (ask caster 'TAKE (pick-random loot)))))))
    ;; EX 11: patronus kills dementors.
    (create-and-place-spell
     'patronus-spell chamber "expecto lambdum"
     (lambda (caster target)
       (if (ask target 'IS-A 'DEMENTOR)
           (begin
             (ask caster 'EMIT
                  (list "A silver stag drives" (ask target 'NAME) "away!"))
             (ask target 'DIE caster))
           (ask target 'EMIT
                (list "A silver stag glows softly around"
                      (ask target 'NAME))))))
    chamber))

(define (populate-spells rooms)
  (define originals
    (if chamber-of-stata
        (ask chamber-of-stata 'THINGS)
        '()))
  (when (null? originals)
    (error 'populate-spells
           "the spell chamber is empty; instantiate-spells must create its spells first"))
  (for-each
   (lambda (room)
     (clone-spell (pick-random originals) room))
   rooms))

;; EX 9: scatter counterspells around the world.
(define (populate-counterspells rooms)
  (for-each
   (lambda (pair)
     (create-counterspell (car pair) (pick-random rooms) (cadr pair)))
   '((boil-shield boil-spell)
     (slug-shield slug-spell)
     (doom-shield wind-of-doom)
     (accio-shield accio-spell))))

(define (populate-players rooms)
  (let* ((students
          (map (lambda (name)
                 (create-wit-student name
                                     (pick-random rooms)
                                     (random-number 3)
                                     (random-number 3)))
               '(ben-bitdiddle alyssa-hacker course-6-frosh lambda-man)))
         (profs
          (map (lambda (name)
                 (create-wit-professor name
                                       (pick-random rooms)
                                       (random-number 3)
                                       (random-number 3)))
               '(susan-hockfield eric-grimson)))
         (monitors
          (map (lambda (name)
                 (create-hall-monitor name
                                       (pick-random rooms)
                                       (random-number 3)
                                       (random-number 3)))
               '(dr-evil mr-bigglesworth)))
         (trolls
          (map (lambda (name)
                 (create-troll name
                               (pick-random rooms)
                               (random-number 3)
                               (random-number 3)))
               '(grendel registrar)))
         (dementors
          (map (lambda (name)
                 (create-dementor name
                                  (pick-random rooms)
                                  (random-number 3)
                                  (random-number 3)))
               '(dementor-1 dementor-2))))
    (append students profs monitors trolls dementors)))

(define me 'will-be-set-by-setup)

(define (setup name)
  (ask clock 'RESET)
  (ask clock 'ADD-CALLBACK
       (create-clock-callback 'tick-printer clock 'PRINT-TICK))
  (let ((rooms (create-world)))
    (set-chamber-of-stata! (instantiate-spells))
    (populate-spells rooms)
    (populate-counterspells rooms)
    (populate-players rooms)
    ;; EX 10: Hairy Cdr, the chosen one.
    (create-chosen-one 'hairy-cdr (pick-random rooms)
                       (random-number 3) (random-number 3))
    (set! me (create-avatar name (pick-random rooms)))
    (ask screen 'SET-ME me)
    (set-all-rooms! rooms)
    'ready))

;; Useful example expressions:
;; (setup 'ben-bitdiddle)
;; (run-clock 5)
;; (ask screen 'DEITY-MODE #f)
;; (ask me 'LOOK-AROUND)
;; (ask me 'TAKE (thing-named 'engineering-book))
;; (ask me 'GO 'up)

(module+ main
  (displayln (setup 'ben-bitdiddle)))
