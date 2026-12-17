#!/usr/bin/env ol

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro TYPE16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (type a252))   ; TYPE/16: читает r256, пишет r257
))

(define f (TYPE16))

,d f
(print "---------------------")
(print (apply f (append (iota 252) (list '(1 2)))))
