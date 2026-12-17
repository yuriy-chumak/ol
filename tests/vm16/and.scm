#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2:   читаем r4 и r5,   пишем r6  (vm:and)
; n = 253: читаем r4 и r256, пишем r257 (AND/16)
(define-macro AND (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (vm:and a0 ,(name (- n 1))))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (AND 2)
(T (AND 2) 2 12 10)

; широкая команда
,d (AND 253)
(T (AND 253) 253 12 10)
