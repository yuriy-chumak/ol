#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 3: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro BT (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (if (eq? ,(name (- n 1)) #t) a0 a1))
))

(define (T f n value)   ; value попадает в a(n-1)
   (print (apply f (append (iota (- n 1)) (list value)))))

; обычная команда
,d (BT 3)
(T (BT 3) 3 #t)
(T (BT 3) 3 42)

; широкая команда
,d (BT 253)
(T (BT 253) 253 #t)
(T (BT 253) 253 42)
