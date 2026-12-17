#!/usr/bin/env ol

(define-macro CAR16 (lambda (n)
   `(let* (
         ,@(map (lambda (i)
               '(x (car l)))
            (iota n))
         (y (car l)))
      y)
))

(define f (lambda (l)
   (CAR16 251)
))

,d f
(print "---------------------")
(print (f '(42)))
