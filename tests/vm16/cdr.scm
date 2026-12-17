#!/usr/bin/env ol

(define-macro CDR16 (lambda (n)
   `(let* (
         ,@(map (lambda (i)
               '(x (cdr l)))
            (iota n))
         (y (cdr l))
         (z (cdr y)))
      z)
))

(define f (lambda (l)
   (CDR16 251)
))

,d f
(print "---------------------")
(print (f '(1 2 3)))