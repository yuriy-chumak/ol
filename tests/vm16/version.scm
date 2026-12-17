#!/usr/bin/env ol

; r3 = продолжение, a0..a(n-1) занимают r4..r(n+3)
; n = 2:   пишем r6   (vm:version)
; n = 253: пишем r257 (VERSION/16)
(define-macro VERSION (lambda (n)
   (define (name i)
      (string->symbol (string-append "a" (number->string i))))
   `(lambda ,(map name (iota n))
      (vm:version))
))

; печатаем тип результата, а не само значение: версия меняется, тип нет
(define (T f n)
   (print (type (apply f (iota n)))))

; обычная команда
,d (VERSION 2)
(T (VERSION 2) 2)

; широкая команда
,d (VERSION 253)
(T (VERSION 253) 253)
