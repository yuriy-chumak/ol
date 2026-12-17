#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 3: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro BE (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (if (eq? ,(name (- n 1)) #e) a0 a1))
))

(define (T f n value)   ; value попадает в a(n-1)
   (print (apply f (append (iota (- n 1)) (list value)))))

; обычная команда
,d (BE 3)
(T (BE 3) 3 #e)
(T (BE 3) 3 42)

; широкая команда
,d (BE 253)
(T (BE 253) 253 #e)
(T (BE 253) 253 42)
