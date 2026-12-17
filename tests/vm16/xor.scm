#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2:   читаем r4 и r5,   пишем r6  (vm:xor)
; n = 253: читаем r4 и r256, пишем r257 (XOR/16)
(define-macro XOR (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (vm:xor a0 ,(name (- n 1))))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (XOR 2)
(T (XOR 2) 2 12 10)

; широкая команда
,d (XOR 253)
(T (XOR 253) 253 12 10)
