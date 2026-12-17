#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro REF (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (ref a0 ,(name (- n 1))))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (REF 2)
(T (REF 2) 2 [10 20 30 40] 3)

; широкая команда
,d (REF 253)
(T (REF 253) 253 [10 20 30 40] 3)
