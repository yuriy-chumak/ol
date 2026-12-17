#!/usr/bin/env ol

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro BF16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (if (eq? a252 #f) a0 a1))   ; BF/16, проверяет r256
))

(define f (BF16))

(define (args value)
   (append (iota 252) (list value)))

,d f
(print "-----------------")
(print (apply f (args #false)))
(print (apply f (args 42)))