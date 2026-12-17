#!/usr/bin/env ol

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro BT16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (if (eq? a252 #t) a0 a1))   ; BT/16, проверяет r256
))

(define f (BT16))

(define (args value)
   (append (iota 252) (list value)))

,d f
(print "-----------------")
(print (apply f (args #true)))
(print (apply f (args 42)))