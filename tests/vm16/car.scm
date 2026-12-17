#!/usr/bin/env ol

(define-macro CAR16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (car a252))
))

(define f (CAR16))

,d f
(print "---------------------")
(print (apply f (append (iota 252) (list '(42)))))
