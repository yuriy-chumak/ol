#!/usr/bin/env ol

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro EQ16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (eq? a252 a0))   ; EQ?/16: первый операнд в r256
))

(define f (EQ16))
,d f

(define (test x y)   ; x попадает в a0, y в a252
   (print (apply f (append (list x) (iota 251) (list y)))))

(test 7 7)
(test 7 8)

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro EQ16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (eq? a0 a252))   ; EQ?/16: второй операнд в r256
))

(define f (EQ16))
,d f

(define (test x y)   ; x попадает в a0, y в a252
   (print (apply f (append (list x) (iota 251) (list y)))))

(test 7 7)
(test 7 8)
