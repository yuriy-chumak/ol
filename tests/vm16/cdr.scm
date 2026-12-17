#!/usr/bin/env ol

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro CDR16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (cdr a252))   ; CDR/16: читает r256, пишет r257
))

(define f (CDR16))

,d f
(print "---------------------")
(print (apply f (append (iota 252) (list '(1 2 3)))))
