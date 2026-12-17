#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro SIZE (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (size ,(name (- n 1))))
))

(define (T f n value)   ; value попадает в a(n-1)
   (print (apply f (append (iota (- n 1)) (list value)))))

; обычная команда
,d (SIZE 2)
(T (SIZE 2) 2 #(1 2 3 4 5))

; широкая команда
,d (SIZE 253)
(T (SIZE 253) 253 #(1 2 3 4 5))
