#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; (vm:new 1 ...) создаёт объект типа 1 (пара) из двух полей
; n = 2:   читаем r4 и r5,   пишем r6   (NEW)
; n = 253: читаем r4 и r256, пишем r257 (NEW/16)
(define-macro NEW (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (vm:new 1 a0 ,(name (- n 1))))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (NEW 2)
(T (NEW 2) 2 10 20)

; широкая команда
,d (NEW 253)
(T (NEW 253) 253 10 20)
