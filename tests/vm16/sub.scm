#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro SUB (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (values-apply (vm:sub a0 ,(name (- n 1)))
         (lambda (difference borrow) difference)))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (SUB 2)
(T (SUB 2) 2 5 3)

; широкая команда
,d (SUB 253)
(T (SUB 253) 253 5 3)
