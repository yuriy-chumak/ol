#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2:   читаем r4 и r5,   пишем r6 и r7     (vm:shl)
; n = 253: читаем r4 и r256, пишем r257 и r258 (SHL/16)
(define-macro SHL (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (values-apply (vm:shl a0 ,(name (- n 1)))
         (lambda (high low) high)))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1)
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (SHL 2)
(T (SHL 2) 2 (vm:vmax) 1)

; широкая команда
,d (SHL 253)
(T (SHL 253) 253 (vm:vmax) 1)
