#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro LESS (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (less? ,(name (- n 1)) a0))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (LESS 2)
(T (LESS 2) 2 2 1)
(T (LESS 2) 2 1 2)

; широкая команда
,d (LESS 253)
(T (LESS 253) 253 2 1)
(T (LESS 253) 253 1 2)
