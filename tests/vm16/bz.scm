#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 3: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro BZ (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (if (eq? ,(name (- n 1)) 0) a0 a1))
))

(define (T f n value)   ; value попадает в a(n-1)
   (print (apply f (append (iota (- n 1)) (list value)))))

; обычная команда
,d (BZ 3)
(T (BZ 3) 3 0)
(T (BZ 3) 3 42)

; широкая команда
,d (BZ 253)
(T (BZ 253) 253 0)
(T (BZ 253) 253 42)
