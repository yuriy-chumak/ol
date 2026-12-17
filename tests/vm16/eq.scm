#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro EQ (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (eq? ,(name (- n 1)) a0))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (EQ 2)
(T (EQ 2) 2 7 7)
(T (EQ 2) 2 7 8)

; широкая команда
,d (EQ 253)
(T (EQ 253) 253 7 7)
(T (EQ 253) 253 7 8)
