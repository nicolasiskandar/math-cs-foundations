#lang racket

(require "objsys.rkt")

(provide (all-defined-out))

;;; OBJTYPES.SCM
;;;
;;; MIT 6.001                                    Spring, 2005
;;;
;;; This file defines object types for use in our simulation
;;; world.  The full world is created in setup.scm.

;;--------------------
;; Shared spell chamber, initialized by setup.rkt.
(define chamber-of-stata #f)
(define (set-chamber-of-stata! chamber)
  (set! chamber-of-stata chamber))

;; named-object
;; 
;; Named objects are the basic underlying object type in our
;; system. For example, persons, places, and things will all 
;; be kinds of (inherit from) named objects.
;;
;; Behavior (messages) supported by all named objects:
;;  - Has a NAME that it can return
;;  - Handles an INSTALL message
;;  - Handles a DESTROY message

(define (create-named-object name)      ; symbol -> named-object
  (create-instance named-object name))

(define (named-object self name)
  (let ((root-part (root-object self)))
    (make-handler
     'named-object
     (make-methods
      'NAME    (lambda () name)
      'INSTALL (lambda () 'installed)
      'DESTROY (lambda () 'destroyed))
     root-part)))

(define (names-of objects)
  ; Given a list of objects, returns a list of their names.
  (map (lambda (x) (ask x 'NAME)) objects))


;;--------------------
;; container
;;
;; A container holds THINGS.  
;; 
;; This class is not meant for "stand-alone" objects; rather, 
;; it is expected that other classes will inherit from the
;; container class in order to be able to contain things. 
;; For this reason, there is no create-container procedure.

(define (container self)
  (let ((root-part (root-object self))
	(things '()))
    (make-handler
     'container
     (make-methods
      'THINGS      (lambda () things)
      'HAVE-THING? (lambda (thing)
          (and (memq thing things) #t))
      'ADD-THING   (lambda (thing)
		     (when (not (ask self 'HAVE-THING? thing))
		       (set! things (cons thing things)))
		     'DONE)
      'DEL-THING   (lambda (thing)
		     (set! things (delq thing things))
		     'DONE))
     root-part)))


;;--------------------
;; thing
;;
;; A thing is a named-object that has a LOCATION
;;
;; Note that there is a non-trivial INSTALL here.  What does it do?

(define (create-thing name location)    ; symbol, location -> thing
  (create-instance thing name location))

(define (thing self name location)
  (let ((named-part (named-object self name)))
    (make-handler
     'thing
     (make-methods
      'INSTALL  (lambda ()
		  (ask named-part 'INSTALL)
		  (ask (ask self 'LOCATION) 'ADD-THING self))
      'LOCATION (lambda () location)
      'DESTROY  (lambda ()
		  (ask (ask self 'LOCATION) 'DEL-THING self))
      'EMIT     (lambda (text)
		  (ask screen 'TELL-ROOM (ask self 'LOCATION)
		       (append (list "At" (ask (ask self 'LOCATION) 'NAME))
			       text))))
     named-part)))

;;--------------------
;; mobile-thing
;;
;; A mobile thing is a thing that has a LOCATION that can change.

(define (create-mobile-thing name location) 
  ; symbol, location -> mobile-thing
  (create-instance mobile-thing name location))

(define (mobile-thing self name location)
  (let ((thing-part (thing self name location)))
    (make-handler
     'mobile-thing
     (make-methods
      'LOCATION  (lambda () location) ; This shadows message to thing-part!
      'CHANGE-LOCATION
      (lambda (new-location)
	(ask location 'DEL-THING self)
	(ask new-location 'ADD-THING self)
	(set! location new-location))
      'ENTER-ROOM    (lambda () #t)
      'LEAVE-ROOM    (lambda () #t)
      'CREATION-SITE (lambda () (ask thing-part 'location)))
     thing-part)))

;;--------------------
;; place
;;
;; A place is a container (so things may be in the place).
;;
;; A place has EXITS, which are passages from one place
;; to another.  One can retrieve all of the exits of a 
;; place, or an exit in a given direction from place. 

(define (create-place name)     ; symbol -> place
  (create-instance place name))

(define (place self name)
  (let ((named-part (named-object self name))
	(container-part (container self))
	(exits '()))
    (make-handler
     'place
     (make-methods
      'EXITS (lambda () exits)
      'EXIT-TOWARDS
      (lambda (direction)
	(find-exit-in-direction exits direction))
      'ADD-EXIT
      (lambda (exit)
	(let ((direction (ask exit 'DIRECTION)))
	  (if (ask self 'EXIT-TOWARDS direction)
	      (error 'place "~e already has exit ~e" name direction)
	      (set! exits (cons exit exits)))
	  'DONE)))
     container-part named-part)))

;;------------------------------------------------------------
;; exit
;;
;; An exit leads FROM one place TO another in some DIRECTION.

(define (create-exit from direction to)
  ; place, symbol, place -> exit
  (create-instance exit from direction to))

(define (exit self from direction to)
  (let ((named-object-part (named-object self direction)))
    (make-handler
     'exit
     (make-methods
      'INSTALL
      (lambda ()
	(ask named-object-part 'INSTALL)
	(unless (null? (ask self 'FROM))
	  (ask (ask self 'FROM) 'ADD-EXIT self)))
      'FROM         (lambda () from)
      'TO           (lambda () to)
      'DIRECTION    (lambda () direction)
      'USE
      (lambda (whom)
	(ask whom 'LEAVE-ROOM)
	(ask screen 'TELL-ROOM (ask whom 'location)
	     (list (ask whom 'NAME)
		   "moves from" 
		   (ask (ask whom 'LOCATION) 'NAME)
		   "to"
		   (ask to 'NAME)))
	(ask whom 'CHANGE-LOCATION to)
	(ask whom 'ENTER-ROOM)))
     named-object-part)))

(define (find-exit-in-direction exits dir)
  ; Given a list of exits, find one in the desired direction.
  (cond ((null? exits) #f)
        ((eq? dir (ask (car exits) 'DIRECTION))
         (car exits))
        (else (find-exit-in-direction (cdr exits) dir))))

(define (random-exit place)
  (pick-random (ask place 'EXITS)))

;;--------------------
;; person
;;
;; There are several kinds of person:  
;;   There are autonomous persons, including vampires, and there
;;   is the avatar of the user.  The foundation is here.
;;
;; A person can move around (is a mobile-thing),
;; and can hold things (is a container). A person responds to
;; a plethora of messages, including 'SAY to say something.
;;

(define (create-person name birthplace) ; symbol, place -> person
  (create-instance person name birthplace))

(define (person self name birthplace)
  (let ((mobile-thing-part (mobile-thing self name birthplace))
        (container-part    (container self))
        (health            3)
        (strength          1))
    (make-handler
     'person
     (make-methods
      'STRENGTH (lambda () strength)
      'HEALTH (lambda () health)
      'SAY
      (lambda (list-of-stuff)
	(ask screen 'TELL-ROOM (ask self 'location)
	     (append (list "At" (ask (ask self 'LOCATION) 'NAME)
			   (ask self 'NAME) "says --")
		     list-of-stuff))
	'SAID-AND-HEARD)
      'HAVE-FIT
      (lambda ()
	(ask self 'SAY '("Yaaaah! I am upset!"))
	'I-feel-better-now)

      ;; EX 2: does this person hold things of a given type?
      'HAS-A
      (lambda (type)
	(filter (lambda (x) (ask x 'IS-A type))
		(ask self 'THINGS)))

      ;; EX 2: does this person hold things with a given name?
      'HAS-A-THING-NAMED
      (lambda (name)
	(filter (lambda (x) (eq? (ask x 'NAME) name))
		(ask self 'THINGS)))
        
      ;; EX 4: other VISIBLE people in room (ring wearers are hidden)
      'PEOPLE-AROUND
      (lambda ()
	(let* ((people (find-all (ask self 'LOCATION) 'PERSON))
	       (visible (filter (lambda (p)
				  (null? (ask p 'HAS-A 'ring-of-obfuscation)))
				people)))
	  (delq self visible)))
        
      'STUFF-AROUND         ; stuff (non people) in room...
      (lambda ()
	(let* ((in-room (ask (ask self 'LOCATION) 'THINGS))
	       (stuff (filter (lambda (x) (not (ask x 'IS-A 'PERSON))) in-room)))
	  stuff))
        
      'PEEK-AROUND          ; other people's stuff...
      (lambda ()
	(let ((people (ask self 'PEOPLE-AROUND)))
	  (fold-right append '() (map (lambda (p) (ask p 'THINGS)) people))))
     
      'TAKE
      (lambda (thing)
	(cond ((ask self 'HAVE-THING? thing)  ; already have it
	       (ask self 'SAY (list "I am already carrying"
				    (ask thing 'NAME)))
	       #f)
	      ((or (ask thing 'IS-A 'PERSON)
		   (not (ask thing 'IS-A 'MOBILE-THING)))
	       (ask self 'SAY (list "I try but cannot take"
				    (ask thing 'NAME)))
	       #f)
	      (else
	       (let ((owner (ask thing 'LOCATION)))
		 (ask self 'SAY (list "I take" (ask thing 'NAME) 
				      "from" (ask owner 'NAME)))
		 (if (ask owner 'IS-A 'PERSON)
		     (ask owner 'LOSE thing self)
		     (ask thing 'CHANGE-LOCATION self))
		 thing))))
        
      'LOSE
      (lambda (thing lose-to)
	(ask self 'SAY (list "I lose" (ask thing 'NAME)))
	(ask self 'HAVE-FIT)
	(ask thing 'CHANGE-LOCATION lose-to))
        
      'DROP
      (lambda (thing)
	(ask self 'SAY (list "I drop" (ask thing 'NAME)
			     "at" (ask (ask self 'LOCATION) 'NAME)))
	(ask thing 'CHANGE-LOCATION (ask self 'LOCATION)))
      
      'GO-EXIT
      (lambda (exit)
	(ask exit 'USE self))
        
      'GO
      (lambda (direction) ; symbol -> boolean
	(let ((exit (ask (ask self 'LOCATION) 'EXIT-TOWARDS direction)))
	  (if (and exit (ask exit 'IS-A 'EXIT))
	      (ask self 'GO-EXIT exit)
	      (begin (ask screen 'TELL-ROOM (ask self 'LOCATION)
			  (list "No exit in" direction "direction"))
		     #f))))
      'SUFFER
      (lambda (hits perp)
	(ask self 'SAY (list "Ouch!" hits "hits is more than I want!"))
	(set! health (- health hits))
	(when (<= health 0) (ask self 'DIE perp))
	health)
        
      'DIE          ; depends on global variable "death-exit"
      (lambda (perp)
	(for-each (lambda (item) (ask self 'LOSE item (ask self 'LOCATION)))
		  (ask self 'THINGS))
	(ask screen 'TELL-WORLD
	     '("An earth-shattering, soul-piercing scream is heard..."))
	(ask self 'DESTROY))
      
      'ENTER-ROOM
      (lambda ()
	(let ((others (ask self 'PEOPLE-AROUND)))
	  (unless (null? others)
	    (ask self 'SAY (cons "Hi" (names-of others)))))
	#t))
     mobile-thing-part container-part)))

;;--------------------
;; autonomous-person
;;
;; activity determines maximum movement
;; miserly determines chance of picking stuff up

(define (create-autonomous-person name birthplace activity miserly)
  (create-instance autonomous-person name birthplace activity miserly))

(define (autonomous-person self name birthplace activity miserly)
  (let ((person-part (person self name birthplace)))
    (make-handler
     'autonomous-person
     (make-methods
      'INSTALL
      (lambda ()
	(ask person-part 'INSTALL)
	(ask clock 'ADD-CALLBACK
	     (create-clock-callback 'move-and-take-stuff self 
				    'MOVE-AND-TAKE-STUFF)))
      'MOVE-AND-TAKE-STUFF
      (lambda ()
	;; first move
	(let loop ((moves (random-number activity)))
	  (if (= moves 0)
	      'done-moving
	      (begin
		(ask self 'MOVE-SOMEWHERE)
		(loop (- moves 1)))))
	;; then take stuff
	(when (= (random miserly) 0)
	  (ask self 'TAKE-SOMETHING))
	'done-for-this-tick)
      'DIE
      (lambda (perp)
	(ask clock 'REMOVE-CALLBACK self 'move-and-take-stuff)
	(ask self 'SAY '("SHREEEEK!  I, uh, suddenly feel very faint..."))
	(ask person-part 'DIE perp))
      'MOVE-SOMEWHERE
      (lambda ()
	(let ((exit (random-exit (ask self 'LOCATION))))
	  (unless (null? exit) (ask self 'GO-EXIT exit))))
      'TAKE-SOMETHING
      (lambda ()
	(let* ((stuff-in-room (ask self 'STUFF-AROUND))
	       (other-peoples-stuff (ask self 'PEEK-AROUND))
	       (pick-from (append stuff-in-room other-peoples-stuff)))
	  (if (not (null? pick-from))
	      (ask self 'TAKE (pick-random pick-from))
	      #f))))
     person-part)))

;;
;; hall-monitor
;;
(define (create-hall-monitor name birthplace speed irritability)
  (create-instance hall-monitor name birthplace speed irritability))

(define (hall-monitor self name birthplace speed irritability)
  (let ((auto-part (autonomous-person self name birthplace speed 10)))
    (make-handler
     'hall-monitor
     (make-methods
      'INSTALL
      (lambda ()
	(ask auto-part 'INSTALL)
	(ask clock 'ADD-CALLBACK
	     (create-clock-callback 'irritate-students self
				    'IRRITATE-STUDENTS)))
      'IRRITATE-STUDENTS
      (lambda ()
	(if (= (random irritability) 0)
	    (let ((people (ask self 'PEOPLE-AROUND)))
	      (if people
		  (begin
		    (ask self 'SAY '("What are you doing still up?"
				     "Everyone back to their rooms!"))
		    (for-each (lambda (person)
				(ask person 'EMIT 
				     (list (ask person 'NAME) "goes home to"
					   (ask (ask person 'CREATION-SITE) 'NAME)))
				(ask person 'CHANGE-LOCATION
				     (ask person 'CREATION-SITE)))
			      people)
		    'grumped)
		  (ask self 'SAY '("Grrr... When I catch those students..."))))
	    (when (ask self 'PEOPLE-AROUND)
	      (ask self 'SAY '("I'll let you off this once...")))))
      'DIE
      (lambda (perp)
	(ask clock 'REMOVE-CALLBACK self 'irritate-students)
	(ask auto-part 'DIE perp)))
     auto-part)))

;;
;; troll
;;
(define (create-troll name birthplace speed hunger)
  (create-instance troll name birthplace speed hunger))

(define (troll self name birthplace speed hunger)
  (let ((auto-part (autonomous-person self name birthplace speed 10)))
    (make-handler
     'troll
     (make-methods
      'INSTALL
      (lambda ()
	(ask auto-part 'INSTALL)
	(ask clock 'ADD-CALLBACK
	     (create-clock-callback 'eat-people self
				    'EAT-PEOPLE)))
      'EAT-PEOPLE
      (lambda ()
	(if (= (random hunger) 0)
	    (let ((people (ask self 'PEOPLE-AROUND)))
	      (if people
		  (let ((victim (pick-random people)))
		    (ask self 'EMIT
			 (list (ask self 'NAME) "takes a bite out of"
			       (ask victim 'NAME)))
		    (ask victim 'SUFFER (random-number 3) self)
		    'tasty)
		  (ask self 'EMIT
		       (list (ask self 'NAME) "'s belly rumbles"))))
	    'not-hungry-now))
      'DIE
      (lambda (perp)
	(ask clock 'REMOVE-CALLBACK self 'eat-people)
	(ask auto-part 'DIE perp)))
     auto-part)))

;;
;; spell
;;
(define (create-spell name location incant action)
  (create-instance spell name location incant action))

(define (spell self name location incant action)
  (let ((mobile-part (mobile-thing self name location)))
    (make-handler
     'spell
     (make-methods
      'INCANT
      (lambda () incant)
      'ACTION
      (lambda () action)
      ;; EX 9: a matching counterspell on the target blocks the spell
      'USE
      (lambda (caster target)
	(if (countered? self target)
	    (ask target 'EMIT
		 (list (ask target 'NAME) "deflects" (ask self 'NAME)
		       "with a counterspell"))
	    (action caster target))))
     mobile-part)))

(define (clone-spell spell newloc)
  (create-spell (ask spell 'NAME)
		newloc
		(ask spell 'INCANT)
		(ask spell 'ACTION)))

;;--------------------
;; EX 9: counterspell
;;
;; A counterspell protects its holder from the spell named spell-name.

(define (create-counterspell name location spell-name)
  (create-instance counterspell name location spell-name))

(define (counterspell self name location spell-name)
  (let ((mobile-part (mobile-thing self name location)))
    (make-handler
     'counterspell
     (make-methods
      'SPELL-NAME (lambda () spell-name)
      'COUNTERS?  (lambda (spell) (eq? (ask spell 'NAME) spell-name)))
     mobile-part)))

(define (countered? spell target)
  (and (ask target 'IS-A 'PERSON)
       (not (null? (filter (lambda (c) (ask c 'COUNTERS? spell))
			   (ask target 'HAS-A 'counterspell))))))

;;--------------------
;; EX 4: ring-of-obfuscation
;;
;; Wearer (holder) is invisible to PEOPLE-AROUND and FEEL-THE-FORCE.
;; It accepts no new messages.

(define (create-ring-of-obfuscation name location)
  (create-instance ring-of-obfuscation name location))

(define (ring-of-obfuscation self name location)
  (let ((mobile-part (mobile-thing self name location)))
    (make-handler 'ring-of-obfuscation
		  (make-methods)
		  mobile-part)))

;;--------------------
;; EX 5: wand
;;
;; A wand only works while a person is carrying it; its caster is
;; whoever its LOCATION is.

(define (create-wand name location)
  (create-instance wand name location))

(define (wand self name location)
  (let ((mobile-part (mobile-thing self name location)))
    (make-handler
     'wand
     (make-methods
      'ZAP
      (lambda (target)
	(let ((caster (ask self 'LOCATION)))
	  (cond ((not (ask caster 'IS-A 'PERSON))
		 'not-carried)
		(else
		 (let ((spells (ask caster 'HAS-A 'spell)))
		   (if (null? spells)
		       (begin
			 (ask caster 'EMIT
			      (list (ask caster 'NAME) "waves" (ask self 'NAME)
				    "but nothing happens"))
			 'nothing-happens)
		       (let ((spell (pick-random spells)))
			 (ask caster 'EMIT
			      (list (ask caster 'NAME) "waves" (ask self 'NAME)
				    "and says" (ask spell 'INCANT)))
			 (ask spell 'USE caster target)
			 'zapped)))))))
      'WAVE
      (lambda ()
	(let ((caster (ask self 'LOCATION)))
	  (if (not (ask caster 'IS-A 'PERSON))
	      'not-carried
	      ;; any kind of thing in the room except the caster
	      (let ((targets (delq caster
				   (ask (ask caster 'LOCATION) 'THINGS))))
		(if (null? targets)
		    (begin
		      (ask caster 'EMIT
			   (list (ask caster 'NAME) "waves" (ask self 'NAME)
				 "at nothing in particular"))
		      'no-target)
		    (ask self 'ZAP (pick-random targets))))))))
     mobile-part)))

;;--------------------
;; EX 7: wit-student
;;
;; An autonomous-person who zaps (or waves) a wand every tick.
;; Starts life carrying a wand.

(define (create-wit-student name birthplace activity miserly)
  (create-instance wit-student name birthplace activity miserly))

(define (wit-student self name birthplace activity miserly)
  (let ((auto-part (autonomous-person self name birthplace activity miserly)))
    (make-handler
     'wit-student
     (make-methods
      'INSTALL
      (lambda ()
	(ask auto-part 'INSTALL)
	(ask clock 'ADD-CALLBACK
	     (create-clock-callback 'zap-stuff self 'ZAP-STUFF))
	;; every student starts with a wand (ends up in THINGS)
	(create-wand 'wand self))
      'ZAP-STUFF
      (lambda ()
	(let ((wands (ask self 'HAS-A 'wand)))
	  (unless (null? wands)
	    (let ((wand (pick-random wands))
		  (people (ask self 'PEOPLE-AROUND)))
	      (if (null? people)
		  (ask wand 'WAVE)
		  (ask wand 'ZAP (pick-random people)))))
	  'done-zapping))
      'DIE
      (lambda (perp)
	(ask clock 'REMOVE-CALLBACK self 'zap-stuff)
	(ask auto-part 'DIE perp)))
     auto-part)))

;;--------------------
;; EX 8: wit-professor
;;
;; Acts like a wit-student, and each tick may teach a spell (a clone
;; from the Chamber of Stata) to a student in the room.

(define (create-wit-professor name birthplace activity miserly)
  (create-instance wit-professor name birthplace activity miserly))

(define (wit-professor self name birthplace activity miserly)
  (let ((student-part (wit-student self name birthplace activity miserly)))
    (make-handler
     'wit-professor
     (make-methods
      'INSTALL
      (lambda ()
	(ask student-part 'INSTALL)
	(ask clock 'ADD-CALLBACK
	     (create-clock-callback 'teach-spell self 'TEACH-SPELL)))
      'TEACH-SPELL
      (lambda ()
	;; professors are wit-students too, so exclude them
	(let ((students
	       (filter (lambda (p)
			 (and (ask p 'IS-A 'wit-student)
			      (not (ask p 'IS-A 'wit-professor))))
		       (ask self 'PEOPLE-AROUND))))
	  (if (null? students)
	      'no-students
	      (let* ((student (pick-random students))
		     (original (pick-random (ask chamber-of-stata 'THINGS)))
		     (copy (clone-spell original student)))
		(ask self 'SAY (list "Let me teach you" (ask copy 'NAME)
				     (ask student 'NAME)))
		'taught))))
      'DIE
      (lambda (perp)
	(ask clock 'REMOVE-CALLBACK self 'teach-spell)
	(ask student-part 'DIE perp)))
     student-part)))

;;--------------------
;; EX 10: chosen-one
;;
;; A fatal hit kills the perpetrator instead.  We override SUFFER (not
;; DIE) because SUFFER reduces health BEFORE calling DIE.

(define (create-chosen-one name birthplace activity miserly)
  (create-instance chosen-one name birthplace activity miserly))

(define (chosen-one self name birthplace activity miserly)
  (let ((student-part (wit-student self name birthplace activity miserly)))
    (make-handler
     'chosen-one
     (make-methods
      'SUFFER
      (lambda (hits perp)
	(if (>= hits (ask self 'HEALTH))        ; this would be fatal
	    (begin
	      (ask self 'SAY
		   (list "My scar flares! The curse rebounds on"
			 (ask perp 'NAME)))
	      (ask perp 'DIE self)              ; perp dies, we are unharmed
	      (ask self 'HEALTH))
	    (ask student-part 'SUFFER hits perp))))
     student-part)))

;;--------------------
;; EX 11: dementor
;;
;; Immune to SUFFER.  Drains spells from people.  Only dies when DIE is
;; called directly (done by the patronus-spell in setup.scm).

(define (create-dementor name birthplace speed hunger)
  (create-instance dementor name birthplace speed hunger))

(define (dementor self name birthplace speed hunger)
  (let ((auto-part (autonomous-person self name birthplace speed 10)))
    (make-handler
     'dementor
     (make-methods
      'INSTALL
      (lambda ()
	(ask auto-part 'INSTALL)
	(ask clock 'ADD-CALLBACK
	     (create-clock-callback 'drain-happiness self 'DRAIN-HAPPINESS)))
      'DRAIN-HAPPINESS
      (lambda ()
	(if (= (random hunger) 0)
	    (let ((people (ask self 'PEOPLE-AROUND)))
	      (if (null? people)
		  'nobody-to-drain
		  (let* ((victim (pick-random people))
			 (spells (ask victim 'HAS-A 'spell)))
		    (ask self 'EMIT
			 (list (ask self 'NAME) "drains the happiness from"
			       (ask victim 'NAME)))
		    (if (null? spells)
			(ask victim 'HAVE-FIT)
			(ask victim 'LOSE (pick-random spells)
			     (ask victim 'LOCATION)))
		    'drained)))
	    'not-hungry-now))
      'SUFFER
      (lambda (hits perp)
	(ask self 'SAY '("Your petty harm means nothing to a dementor..."))
	(ask self 'HEALTH))
      'DIE
      (lambda (perp)
	(ask clock 'REMOVE-CALLBACK self 'drain-happiness)
	(ask auto-part 'DIE perp)))
     auto-part)))

;;--------------------
;; avatar
;;
;; The avatar of the user is also a person.

(define (create-avatar name birthplace)
  ; symbol, place -> avatar
  (create-instance avatar name birthplace))

(define (avatar self name birthplace)
  (let ((person-part (person self name birthplace)))
    (make-handler
     'avatar
     (make-methods
      'LOOK-AROUND          ; report on world around you
      (lambda ()
	(let* ((place (ask self 'LOCATION))
	       (exits (ask place 'EXITS))
	       (other-people (ask self 'PEOPLE-AROUND))
	       (my-stuff (ask self 'THINGS))
	       (stuff (ask self 'STUFF-AROUND)))
	  (ask screen 'TELL-WORLD (list "You are in" (ask place 'NAME)))
	  (ask screen 'TELL-WORLD
	       (if (null? my-stuff)
		   '("You are not holding anything.")
		   (append '("You are holding:") (names-of my-stuff))))
	  (ask screen 'TELL-WORLD
	       (if (null? stuff)
		   '("There is no stuff in the room.")
		   (append '("You see stuff in the room:") (names-of stuff))))
	  (ask screen 'TELL-WORLD
	       (if (null? other-people)
		   '("There are no other people around you.")
		   (append '("You see other people:") (names-of other-people))))
	  (ask screen 'TELL-WORLD
	       (if (not (null? exits))
		   (append '("The exits are in directions:") (names-of exits))
		   ;; heaven is only place with no exits
		   '("There are no exits... you are dead and gone to heaven!")))
	  'OK))

      ;; EX 3 (+ EX 4): list everybody and where they are.
      ;; Ring wearers are hidden, except yourself.
      'FEEL-THE-FORCE
      (lambda ()
	(for-each
	 (lambda (p)
	   (ask screen 'TELL-WORLD
		(list (ask p 'NAME) "is at" (ask (ask p 'LOCATION) 'NAME))))
	 (filter (lambda (p)
		   (or (eq? p self)
		       (null? (ask p 'HAS-A 'ring-of-obfuscation))))
		 (all-people)))
	'done)

      'GO
      (lambda (direction)  ; Shadows person's GO
	(let ((success? (ask person-part 'GO direction)))
	  (when success? (ask clock 'TICK))
	  success?))
      
      'DIE
      (lambda (perp)
	(ask self 'SAY (list "I am slain!"))
	(ask person-part 'DIE perp)))
     
     person-part)))