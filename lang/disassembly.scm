(define-library (lang disassembly)
   (export
      disassembly)
   (import
      (scheme base)
      (scheme bytevector)
      (scheme cxr)
      (owl ff)
      (srfi 1)
      (owl io))
(begin
   (define (disassembly func)
      (define output
         (case (type func)
            (type-bytecode ; 16, direct bytecode - (lambda (x y) (cons x y))
               (define bytecode (bytevector->list func))
               {
                  'type 'bytecode ; (bytecode ...)
                  'code bytecode
                  'bytecode bytecode
               })
            (type-procedure ; 17, bytecode with external dependency - (lambda (x y) (+ x y))
               (define procedure func)
               (define bytecode (bytevector->list (ref procedure 1)))
               {
                  'type 'procedure ; (ref bytecode, ref external1, ref external2, ref external3, ...)
                  'code (vm:cast (set-ref procedure 1 bytecode) type-vector)
                  'bytecode bytecode
               })
            (type-closure ; 18, (define (make x) (lambda (y) (+ x y))), (make 7) is a closure
               (define closure func)
               (define procedure (ref closure 1))
               (define bytecode (bytevector->list (ref procedure 1)))
               {
                  'type 'closure
                  'code (vm:cast (set-ref closure 1
                                    (vm:cast (set-ref procedure 1 bytecode) type-vector))
                           type-vector)
                  'bytecode bytecode
               })))
      (if output
         (put output 'disassembly
            (let loop ((src (output 'bytecode #null)) (out #null))
               (define (DIS len name)
                  (loop (drop src len)
                        (cons
                           (append (list len name) (cdr (take src len)))
                           out)))
               (define (D name len)
                  (loop (drop src len)
                        (cons
                           (cons* len name (cdr (take src len)))
                           out)))
               (define lref list-ref)
               (define (wlen src offset)
                  (* (+ (list-ref src offset)
                        (<< (list-ref src (+ offset 1)) 8))
                     2))

               (if (null? src)
                  (reverse out)
               else
                  (case (car src)
                     (#o0  (DIS 1 "ERROR"))

                     (#o30 (D "RET" 2))     (#o130 (D "WRET" 3))
                     
                     (27 (DIS 6 "MCP"))
                     (50 (DIS 3 "RUN"))

                     (#o63 (D "CONS" 4))    (#o163 (D "WCONS" 7))
                     (#o17 (D "TYPE" 3))    (#o117 (D "WTYPE" 5))
                     (#o44 (D "SIZE" 3))    (#o144 (D "WSIZE" 5))

                     (#o2  (D "GOTO" 3))    (#o102 (D "WGOTO" 5))
                     (#o3  (D "CLOS" (+ (lref src 2) 4)))
                     (#o103(D "WCLOS" (+ (wlen src 2) 6)))

                     (#o4  (D (case (cadr src)
                                 (0 "BF") (1 "BT")
                                 (2 "BN") (3 "BE")
                                 (4 "BZ")
                                 (else "B?")) 5))
                     (#o104(D (case (cadr src)
                                 (0 "WBF") (1 "WBT")
                                 (2 "WBN") (3 "WBE")
                                 (4 "WBZ")
                                 (else "WB?")) 6))
                     (#o5  (D "BEQ" 5))     (#o105 (D "WBEQ" 7))
                     (#o6  (D "BNA" 4))
                     (#o7  (D "BNAV" 4))

                     (#o66 (D "EQ?" 4))     (#o166 (D "WEQ?" 7))
                     (#o54 (D "LESS?" 4))   (#o154 (D "WLESS?" 7))

                     (#o14 (D (case (cadr src)
                                    (0 "LDF") (1 "LDT")
                                    (2 "LDN") (3 "LDE")
                                    (else "LD?"))
                              3))
                     (#o114 (D (case (cadr src)
                                    (0 "WLDF") (1 "WLDT")
                                    (2 "WLDN") (3 "WLDE")
                                    (else "WLD?"))
                              4))
                     (#o15 (D "LD8" 3))     (#o115 (D "WLD8" 4))

                     (#o64 (D "CAR" 3))     (#o164 (D "WCAR" 5))
                     (#o65 (D "CDR" 3))     (#o165 (D "WCDR" 5))
                     (#o57 (D "REF" 4))     (#o157 (D "WREF" 7))

                     (#o1  (D "REFI" 4))    (#o101 (D "WREFI" 7))
                     (#o11 (D "MOVE" 3))    (#o111 (D "WMOVE" 5))
                     (#o12 (D "MOV2" 5))

                     (48 (DIS 4 "CAST"))
                     (43 (DIS 7 "SET!"))

                     (#o61 (DIS 5 "SETREF")) ; TODO: change
                     (#o13 (DIS 5 "SETREF!")) ; TODO: change

                     ; memory allocators
                     (#o20 (D "NEW" (if (null? (cdr src)) 1 (+ (caddr src) 4))))
                     (#o120 (D "WNEW" (+ (wlen src 2) 6)))

                     (#o22 (D "MAKE"  (if (null? (cdr src)) 1 (+ (cadr src) 3))))
                     (#o122 (D "WMAKE" (+ (wlen src 1) 5)))
                     (#o23 (D "ALLOC" (if (null? (cdr src)) 1 (+ (cadr src) 3))))
                     (#o123 (D "WALLOC" (+ (wlen src 1) 5)))
                     ; special
                     (#o24 (D "APPLY" 1))
                     (#o25 (D "APPLY/CC" 1))
                     (#o26 (if (null? (cdr src))
                           (D "VECTOR-APPLY" 1)
                           (D "VECTOR-APPLY" (+ (caddr src) 3))))
                     (#o27 (D "FF-APPLY" 6))
                     (17 (DIS 1 "ARITY-ERROR"))

                     (#o126 (D "WVECTOR-APPLY" (+ (wlen src 3) 4)))


                     (#o46 (D "ADD" 5))     (#o146 (D "WADD" 9))
                     (#o50 (D "SUB" 5))     (#o150 (D "WSUB" 9))
                     (#o32 (D "DIV" 7))     (#o132 (D "WDIV" 13))
                     (#o47 (D "MUL" 5))     (#o147 (D "WMUL" 9))

                     (#o67 (D "AND" 4))     (#o167 (D "WAND" 7))
                     (#o70 (D "IOR" 4))     (#o170 (D "WIOR" 7))
                     (#o71 (D "XOR" 4))     (#o171 (D "WXOR" 7))
                     (#o72 (D "SHR" 5))     (#o172 (D "WSHR" 9))
                     (#o73 (D "SHL" 5))     (#o173 (D "WSHL" 9))

                     (33 (DIS 4 "FP1"))
                     (34 (DIS 5 "FP2"))

                     (42 (DIS 6 "FF:BLACK"))
                     ( 8 (DIS 6 "FF:RED"))
                     (46 (DIS 3 "FF:TOGGLE"))
                     (41 (DIS 3 "FF:RED?"))
                     (32 (DIS 3 "FF:RIGHT?"))

                     (61 (DIS 3 "CLOCK"))

                     (63 (DIS (+ (cadr src) 3) "SYSCALL"))

                     (#o34 (D "VERSION" 2)) (#o134 (D "WVERSION" 3))
                     (29 (DIS 2 "FEATURES"))
                     (30 (DIS 2 "VMAX"))
                     (31 (DIS 2 "VSIZE"))

                     (35 (DIS 3 "PIN"))
                     (60 (DIS 3 "UNPIN"))
                     (25 (DIS 3 "DEREF"))

                     (37 (DIS 3 "EXIT"))

                     (else
                        (D (string-append "?" (number->string (car src))) 1))))))))

))
