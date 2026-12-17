#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2:   читаем r5,   пишем r6 и r7     (vm:mul)
; n = 253: читаем r256, пишем r257 и r258 (MUL/16)
(define-macro MUL (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (values-apply (vm:mul a0 ,(name (- n 1)))
         (lambda (low high) high)))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (MUL 2)
(T (MUL 2) 2 2 (vm:vmax))

; широкая команда
,d (MUL 253)
(T (MUL 253) 253 2 (vm:vmax))
