#!/usr/bin/env ol

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro REF16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (ref a252 a0))   ; REF/16: объект в r256
))

(define f (REF16))
,d f

(print (apply f (append (list 2) (iota 251) (list [10 20 30 40]))))


; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro REF16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (ref a0 a252))   ; REF/16: смещение в r256
))

(define f (REF16))
,d f

(print (apply f (append (list [10 20 30 40]) (iota 251) (list 3))))
