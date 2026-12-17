#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2:   читаем r4 и r5,   пишем r6 и r7     (vm:shr)
; n = 253: читаем r4 и r256, пишем r257 и r258 (SHR/16)
(define-macro SHR (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (values-apply (vm:shr a0 ,(name (- n 1)))
         (lambda (high low) (cons high low))))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (SHR 2)
(T (SHR 2) 2 12 2)

; широкая команда
,d (SHR 253)
(T (SHR 253) 253 12 2)
