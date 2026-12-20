; possible todos
; todo: convert arity checks 17 -> 25
; todo: переделать так, чтобы регистр возврата был самый первый, тогда можно будет обойтись без RET
; todo: план по слиянию new-object и new-raw-object, с одновременным
;       внесением бита "rawness" в числовое значение типа
;  1. добавить параметр "rawness" к аргументам new-object
;  2. удалить new-raw-object
;  3. изменить нумерацию типов
;  4. удалить параметр rawness
; todo: change (vm:div hi lo b) to (vm:div lo hi b)

(define-library (src vm)
   (description "Low-level Virtual Machine constants and primops")
   (export
      apply apply/cc arity-error
      call-with-current-continuation
      vm:run vm:mcp ; vm commands that is not a primops
      vm:make vm:alloc

      *primops* ; global list of primitive operations with parameters
      multiple-return-values-primops
      variable-input-arity-primops special-bind-primops

      ; low level (assembly) commands
      GOTO RET ARITY-ERROR  ; used by (lang assemply) etc.
      B/ BZ BE BN BF BT BEQ BNA BNAV ; branches
      CLOS
      LD/ LDE LDN LDT LDF
      LD8
      MOVE REFI MOV2

      NEW RAW    ; used by (lang rtl)

      ; low-level types
      type-value+
      type-value-
      type-integer+
      type-integer-
      type-rational
      type-complex
      type-inexact

      type-pair
      type-vector
      type-symbol
      type-bytevector
      type-string
      type-string-wide
      type-superstring

      type-bytecode
      type-procedure
      type-closure

      type-thread-state

      type-vptr
      type-constructor)

   (begin
      ; -----------------------------------------------------------------------
      ; Virtual Machine Types List       Список типов данных виртуальной машины

      (setq type-value+        0) ; value
      (setq type-value-       32) ; value
      (setq type-integer+     40) ; reference
      (setq type-integer-     41) ; reference
      (setq type-rational     42) ; reference
      (setq type-complex      43) ; reference
      (setq type-inexact      44) ; reference, IEEE 754 64-bit binary

      (setq type-pair          1) ; reference
      (setq type-vector        2) ; reference
      (setq type-string        3) ; reference, raw -> 35 (#b100000 + 3)?
      (setq type-symbol        4) ; reference
      (setq type-string-wide   5) ; reference, raw
      ; 6
      ; 7
      ;setq type-ff-black-leaf 8) ; reference ; TODO: move to 28
      ; 9

      ;setq type-rlist-spine  10) ; reference, used by rlist (not retested)
      (setq type-blob-leaf    11) ; reference

      (setq TPORT             12) ; value or reference
      (setq TCONST            13) ; value

      ;setq type-rlist-node   14) ; reference, used by rlist (not retested)
      (setq type-blob-dispatch 15) ; reference

      (setq type-bytecode     16) ; reference, a bytecode
      (setq type-procedure    17) ; reference, pure function
      (setq type-closure      18) ; reference, function with closures

      (setq type-bytevector   19) ; reference, raw
      ; 20
      (setq type-superstring  21) ; reference
      ; 22 ?
      ; 23

      ; 24..27 ff types
      ; 28
      ; 29
      ; 30

      (setq type-thread-state 31) ; reference

      (setq type-vptr         49) ; reference, blob
      ; 61                        ; reference, ffi: TCALLABLE
      (setq type-constructor  63) ; reference, autorun function(constructor)


      ; -------------------------------------------
      ;; Список кодов виртуальной машины, используемых
      ;;  компилятором, которые не экспозятся на сам язык

      ; procedure/closure support
      (setq GOTO  2) ; jmp a, nargs - call Ra with nargs args
      (setq CLOS  3) ; clos type, size, o, nenv, e0 ... en, t
      (setq RET  24)

      ; copy
      (setq MOVE  9) ; move a, t:      Ra -> Rt
      (setq MOV2 10) ; two moves, 4 args

      ; load
      (setq REFI  1) ; refi a, p, t:   Ra[p] -> Rt, p unsigned

      (setq LD/  12)  ; ld a, t:        Rt = a, signed byte
      (setq LD8  13)  ; ld a, t:        Rt = a, signed byte
         (setq LDF 0) (setq LDT 1) (setq LDN 2) (setq LDE 3)

      ; conditional branches
      (setq B/    4)  ; conditional branches
         (setq BZ 4) (setq BN 2) (setq BE 3) (setq BF 0) (setq BT 1)
      (setq BEQ   5)  ; beq a b o1 o2
      (setq BNA   6)  ; branch if arity mismatch
      (setq BNAV  7)  ; BNA with packing extra arguments in list


      ; -------------------------------------------
      ;; Примитивные операции/операторы

      ; internal helpers
      ; * makes primop record
      (setq primop (lambda (name in out code)
         (vm:new type-vector name (ref code 0) in out code)))

      ; * makes bytecode from list and quoted list
      (define-syntax make-bytecode
         (syntax-rules (list quote type-bytecode vm:raw)
            ((make-bytecode (quote (bytes ...)))
               (vm:raw type-bytecode bytes ...))
            ((make-bytecode (list bytes ...))
               (vm:raw type-bytecode bytes ...))))

      ;; old one maker
      ;; (setq make-bytecode (lambda (bytecode)
      ;;    (vm:alloc type-bytecode bytecode)))

      ; * we don't have macro support yet
      (setq list (lambda args args))

      ; -----------------------------------------------------------------------
      ; we already have (out of the box):    У нас изначально есть (из коробки):
      ;  quote lambda values brae             quote lambda values brae
      ;  setq let-eval ifeq values-apply      setq let-eval ifeq values-apply

      ; Список примитивных операций виртуальной машины:
      ;  эти операции не надо экспортировать из модуля, они как бы "вшиты" в базовый язык
      ; note: uncomment 'make-bytecode' if you want to change a primop bytecode
      (setq *primops* (list
         ; прямые аллокаторы
         (primop 'vm:new   'any 1 vm:new)   ; (make-bytecode '(#o20 type N ...))) ;; make new object, simplest and fastest allocator
         (primop 'vm:raw   'any 1 vm:raw)   ; (make-bytecode '(14 type N ... )))
         ; косвенные аллокаторы
         (primop 'vm:cast   2 1 vm:cast)  ; (make-bytecode '(48 4 5 6    24 6)))
         (primop 'set-ref   3 1 set-ref)  ; (make-bytecode '(49 4 5 6 7  24 7)))
         ; ну и мутаторы сюда же добавим
         (primop 'set-ref!  3 1 set-ref!) ; (make-bytecode '(11 4 5 6 7    24 7)))
         (primop 'vm:set! 'any 1 vm:set!) ; (make-bytecode '(43 N 4 5 . x  24 x)))

         ; описатели
         (primop 'type   1 1 type) ; (make-bytecode '(15 4 5    24 5)))  ;; get type bits
         (primop 'size   1 1 size) ; (make-bytecode '(36 4 5    24 5)))  ;; get object size (without header)

         ; конструкторы
         (primop 'cons   2 1 cons) ; (make-bytecode '(51 4 5 6  24 6)))

         ; геттеры
         (primop 'ref    2 1 ref) ; (make-bytecode '(47 4 5 6  24 6)))
         (primop 'car    1 1 car) ; (make-bytecode '(52 4 5    24 5)))  ;; speedup for (ref o 1)
         (primop 'cdr    1 1 cdr) ; (make-bytecode '(53 4 5    24 5)))  ;; speedup for (ref o 2)

         ; компараторы
         (primop 'eq?    2 1 eq?)   ; (make-bytecode '(54 4 5 6  24 6)))
         (primop 'less?  2 1 less?) ; (make-bytecode '(44 4 5 6  24 6)))

         ; базовая арифметика
         ; арифметические операции, которые возвращают пару(тройку) значений, использовать через let*/values-apply
         (primop 'vm:add   2 2 vm:add) ; (make-bytecode '(38 4 5     6 7)))
         (primop 'vm:mul   2 2 vm:mul) ; (make-bytecode '(39 4 5     6 7)))
         (primop 'vm:sub   2 2 vm:sub) ; (make-bytecode '(40 4 5     6 7)))
         (primop 'vm:div   3 3 vm:div) ; (make-bytecode '(26 4 5 6   7 8 9)))
         ; сдвиги
         (primop 'vm:shr   2 2 vm:shr) ; (make-bytecode '(58 4 5     6 7)))
         (primop 'vm:shl   2 2 vm:shl) ; (make-bytecode '(59 4 5     6 7)))
         ; бинарная арифметика
         (primop 'vm:and   2 1 vm:and) ; (make-bytecode '(55 4 5 6      24 6))) ;; 
         (primop 'vm:ior   2 1 vm:ior) ; (make-bytecode '(56 4 5 6      24 6))) ;; inclusive OR
         (primop 'vm:xor   2 1 vm:xor) ; (make-bytecode '(57 4 5 6      24 6))) ;; exclusive OR

         ; инструкции поддержки арифметики с плавающей точкой (inexact math)
         (primop 'vm:fp1   2 1 vm:fp1) ; (make-bytecode '(33 4 5 6      24 6)))
         (primop 'vm:fp2   3 1 vm:fp2) ; (make-bytecode '(34 4 5 6 7    24 7)))

         ; системный таймер  (deprecated, но остается как пример операции не принимающей параметров м возвращающей values)
         (primop 'clock    0 2 clock)  ; (make-bytecode '(61 4 5))) ; clock, todo: удалить
         ; системные вызовы
         (primop 'syscall 'any 1 syscall) ; (make-bytecode '(63 0 0))) ;; 63, system call
         ; additional applies
         (primop 'vector-apply 1 #f vector-apply) ; (make-bytecode '(22)))
         (primop 'ff-apply     1 #f ff-apply) ; (make-bytecode '(23)))

         ; associative array
         (primop 'ff:black  4 1 ff:black)  ; (make-bytecode '(42 4 5 6 7  8  24 8)))
         (primop 'ff:red    4 1 ff:red)    ; (make-bytecode '( 8 4 5 6 7  8  24 8))) ; TODO: change all
         (primop 'ff:toggle 1 1 ff:toggle) ; (make-bytecode '(46 4        5  24 5)))
         (primop 'ff:red?   1 1 ff:red?)   ; (make-bytecode '(41 4        5  24 5)))
         (primop 'ff:right? 1 1 ff:right?) ; (make-bytecode '(32 4        5  24 5)))

         ; vm-specific constants
         (primop 'vm:version  0 1 vm:version)  ; (make-bytecode '(28 4)))
         (primop 'vm:features 0 1 vm:features) ; (make-bytecode '(29 4)))
         (primop 'vm:vmax     0 1 vm:vmax)     ; (make-bytecode '(30 4)))
         (primop 'vm:vsize    0 1 vm:vsize)    ; (make-bytecode '(31 4)))

         ; pinned objects
         (primop 'vm:pin    1 1 vm:pin)   ; (make-bytecode '(35 4 5  24 5)))
         (primop 'vm:unpin  1 1 vm:unpin) ; (make-bytecode '(60 4 5  24 5)))
         (primop 'vm:deref  1 1 vm:deref) ; (make-bytecode '(25 4 5  24 5)))

         ; stop
         (primop 'vm:exit   1 1 vm:exit)  ; (make-bytecode '(37 4 5  24 5)))
      ))

      ; additional
      (setq apply (make-bytecode '(20))) ; stub for (prim-opcodes)
      (setq arity-error (make-bytecode '(17))) ; stub for (prim-opcodes)
      (setq apply/cc (make-bytecode '(21))) ; stub for (prim-opcodes)

      ; other internal functions, not a primops!
      (setq vm:mcp  (make-bytecode '(27 4 5 6 7 8  24 8)))
      (setq vm:run  (make-bytecode '(50 4 5)))

      ; optimized versions (manual default value loads)
      (setq vm:make (make-bytecode (list
         BNA 3 0 11
         LD/ LDF 6      ; #false -> r6
         18  3 4 5 6 7  ; VMMAKE 3 type list #false ret
         RET 7
         BNA 4 0 8
         18  3 4 5 6 7  ; VMMAKE 3 type len def ret
         RET 7
         (ref arity-error 0)
      )))

      (setq vm:alloc (make-bytecode (list
         BNA 3 0 11
         LD8 0 6        ; 0 -> r6
         19  3 4 5 6 7  ; VMALLOC 3 type list 0 ret
         RET 7
         BNA 4 0 8
         19  3 4 5 6 7  ; VMALLOC 3 type len def ret
         RET 7
         (ref arity-error 0)
      )))


      ; -----------------------------------
      ; internal, get primop opcode by name
      (setq opcode (lambda (op) ; * internal
         (let-eval (do) ((lambda (l)
                           (ifeq l #null
                              #false
                              (ifeq (ref (car l) 1) op
                                 (ref (car l) 2)
                                 (do (cdr l))))))
            (do *primops*))))

      ; notes:
      ;  vm:new - simplest and fastest allocator, creates only objects, limited to 65532 elements
      ;  vm:raw - simplest and fastest allocator, creates raw bytes, limited to 65532 elements
      (setq NEW (opcode 'vm:new))
      (setq RAW (opcode 'vm:raw))

      ; The origins of the names for CAR and CDR, on the other hand, are esoteric: CAR is an acronym from
      ; the phrase `Contents of the Address part of the Register'; and CDR (pronounced `could-er') is an
      ; acronym from the phrase `Contents of the Decrement part of the Register'. These phrases refer to
      ; specific pieces of hardware on the very early computer on which the original Lisp was developed.
      ; Besides being obsolete, the phrases have been completely irrelevant for more than 25 years to anyone
      ; thinking about Lisp. Nonetheless, although a few brave scholars have begun to use more reasonable
      ; names for these functions, the old terms are still in use.
      (setq CAR (opcode 'car))
      (setq CDR (opcode 'cdr))

      ; https://www.gnu.org/software/emacs/manual/html_node/eintr/Strange-Names.html#Strange-Names
      ; The name of the cons function is not unreasonable: it is an abbreviation of the word `construct'.
      ;(setq cons (make-bytecode '(51 4 5 6  24 6)))
      ;; notes:
      ;; 51 - CONS command bytecode
      ;; 4 5 - two default registers for input values (cons have two arguments)
      ;; 6 - one default register to store result (and one result)
      ;; 24 6 - RET 6, where 6 is results register


      ; для этих команд НЕ вставляется аргументом длина списка команд,
      ; потому что она известна заранее
      (setq multiple-return-values-primops (list
         (opcode 'ff-apply)
         (opcode 'vm:add)
         (opcode 'vm:mul)
         (opcode 'vm:sub)
         (opcode 'vm:div)
         (opcode 'vm:shr)
         (opcode 'vm:shl)
         (opcode 'clock)))

      ; todo: check this and opcode-arity-ok-2? - maybe should merge this entities?
      ; todo: dynamically generate based on *primops*
      (setq variable-input-arity-primops (list
         (opcode 'vm:new)
         (opcode 'vm:raw)
         (opcode 'syscall)
         (opcode 'vm:set!)))

      (setq special-bind-primops (list
         (opcode 'vector-apply)
         (opcode 'ff-apply)))


      ; the best place for call/cc is here
      (setq call-with-current-continuation
         ('_sans_cps (lambda (k f)
                        (f k (lambda (c . x) (apply/cc k x))))))
                        ; accelerated version:
                        ;(f k
                        ;   (brae (lambda (c a) (k a))
                        ;   (brae (lambda (c a b) (k a b))
                        ;   (brae (lambda (c . x) (apply/cc k x))
                        ;         (lambda () (arity-error)))))))))

      (setq ARITY-ERROR (ref arity-error 0))

))
