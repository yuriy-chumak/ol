#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 3:   сравниваем r4 и r6   (BEQ)
; n = 253: сравниваем r4 и r256 (BEQ/16)
(define-macro BEQ (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (if (eq? a0 ,(name (- n 1))) a0 a1))
))

(define (T f n x y)   ; x попадает в a0, y в a(n-1), a1 всегда 0
   (print (apply f (append (list x) (iota (- n 2)) (list y)))))

; обычная команда
,d (BEQ 3)
(T (BEQ 3) 3 7 7)
(T (BEQ 3) 3 7 8)

; широкая команда
,d (BEQ 253)
(T (BEQ 253) 253 7 7)
(T (BEQ 253) 253 7 8)
