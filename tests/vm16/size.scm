#!/usr/bin/env ol

; r3 = продолжение, a0..a252 занимают r4..r256
(define-macro SIZE16 (lambda ()
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota 253))
      (size a252))   ; SIZE/16: читает r256, пишет r257
))

(define f (SIZE16))
,d f

(print (apply f (append (iota 252) (list #(1 2 3)))))
