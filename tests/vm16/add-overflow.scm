#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2: все в узких регистрах, n = 253: a252 лежит в r256
(define-macro ADD (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (values-apply (vm:add ,(name (- n 1)) a0)
         (lambda (sum carry) carry)))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (ADD 2)
(T (ADD 2) 2 1 (vm:vmax))

; широкая команда
,d (ADD 253)
(T (ADD 253) 253 1 (vm:vmax))
