#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2:   читаем r5,   пишем r6 и r7     (vector-apply)
; n = 253: читаем r256, пишем r257 и r258 (VECTOR-APPLY/16)
(define-macro VAPPLY (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (vector-apply ,(name (- n 1))
         (lambda (x y) (cons x y))))
))

(define (T f n v)   ; v попадает в a(n-1)
   (print (apply f (append (iota (- n 1)) (list v)))))

; обычная команда
,d (VAPPLY 2)
(T (VAPPLY 2) 2 [10 20])

; широкая команда
,d (VAPPLY 253)
(T (VAPPLY 253) 253 [10 20])
