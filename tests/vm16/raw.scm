#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2:   читаем r4 и r5,   пишем r6   (RAW)
; n = 253: читаем r4 и r256, пишем r257 (RAW/16)
(define-macro RAW (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (vm:raw type-bytevector a0 ,(name (- n 1))))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (RAW 2)
(T (RAW 2) 2 10 20)

; широкая команда
,d (RAW 253)
(T (RAW 253) 253 10 20)
