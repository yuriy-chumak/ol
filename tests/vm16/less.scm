#!/usr/bin/env ol

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro LESS16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (less? a252 a0))   ; LESS?/16: первый операнд в r256
))

(define f (LESS16))
,d f

(define (test x y)   ; x попадает в a0, y в a252
   (print (apply f (append (list x) (iota 251) (list y)))))

(test 2 1)
(test 1 2)

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro LESS16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (less? a0 a252))   ; LESS?/16: второй операнд в r256
))

(define f (LESS16))
,d f

(define (test x y)   ; x попадает в a0, y в a252
   (print (apply f (append (list x) (iota 251) (list y)))))

(test 1 2)
(test 2 1)
