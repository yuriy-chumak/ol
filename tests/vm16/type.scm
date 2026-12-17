#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro TYPE (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (type ,(name (- n 1))))
))

(define (T f n value)   ; value попадает в a(n-1)
   (print (apply f (append (iota (- n 1)) (list value)))))

; обычная команда
,d (TYPE 2)
(T (TYPE 2) 2 '(1 2))

; широкая команда
,d (TYPE 253)
(T (TYPE 253) 253 '(1 2))
