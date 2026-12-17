#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 3:   читаем r4, r5 и r6,     пишем r7, r8 и r9    (vm:div)
; n = 253: читаем r4, r5 и r256,   пишем r257..r259     (DIV/16)
(define-macro DIV (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (values-apply (vm:div a0 a1 ,(name (- n 1)))
         (lambda (quotient-high quotient-low remainder)
            (list quotient-high quotient-low remainder))))
))

(define (T f n ah al b)   ; ah в a0, al в a1, b в a(n-1)
   (print (apply f (append (list ah al) (iota (- n 3)) (list b)))))

; обычная команда
,d (DIV 3)
(T (DIV 3) 3 0 7 2)

; широкая команда
,d (DIV 253)
(T (DIV 253) 253 0 7 2)
