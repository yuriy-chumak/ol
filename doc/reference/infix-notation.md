Infix Notation
==============

Lisp is a very simple and elegant language.
Unfortunately, common mathematical notations contradict the notations used in Lisp, which creates some inconveniences when converting formulas into the Lisp language. Therefore, Ol includes the `infix-notation` macro, which allows you to write mathematics as we are accustomed to, without first translating it into prefix form in Lisp.

To avoid overloading the code with an excessive amount of repetitive words, a short synonym - `\\` - was immediately added.

# infix-notation
`(infix-notation expression)`, *macro*  
`(\\ expression)`, *macro*, synonym of *infix-notation*

Converts an *expression* from infix notation to prefix notation.

Pay attention to the use of spaces!
* `a + b` - this is the addition of `a` and `b`
* `a+b` - but this is the symbol `|a+b|`, which may be associated with some not obvious value,
* `a !` - this is the symbol `a` and the function `!`
* `a!` - but this is the symbol `|a!|`,
* but `18!` - this is the number `18` and the function `!`
* spaces before and after `(` and `)` can be omitted,
* spaces around `,` can be omitted,

Examples of arithmetic expressions:
```scheme
; simple arithmetic
(\\ 2 + 3)                 ==> 5
(\\ 2 + 3 * 7)             ==> 23
(\\ (2 + 3) * 7)           ==> 35

; some operators have right associativity
(\\ 2 ^ 3 ^ 4)             ==> 2417851639229258349412352
(\\ 2 ^ (3 ^ 4))           ==> 2417851639229258349412352
(\\ (2 ^ 3) ^ 4)           ==> 4096

; symbols are also supported, of course
> (define a 3)
> (define b 5)
> (define c 7)
> (define d 11)

(\\ a + b)                 === (+ a b)
(\\ b + a)                 === (+ b a)
(\\ a + b)                 ==> 8

(\\ a + b * c)             === (+ a (* b c))
(\\ (a + b) * c)           === (* (+ a b) c)
(\\ a * (b + c))           === (* a (+ b c))
(\\ a / b + c / d)         === (+ (/ a b) (/ c d))
(\\ (a + b) * (c + d))     === (* (+ a b) (+ c d))
(\\ a + b * c + d)         === (+ (+ a (* b c)) d)

(\\ a + b * c)             ==> 38
(\\ (a + b) * c)           ==> 56

; well, let's try a couple of functions
> (define (f x) (\\ x + 2))
> (define (g x y) (\\ 2 * x + 3 * y + 1))

(\\ f(4))                  ==> 6
(\\ f(3 + 5))              ==> 10
(\\ g(3, 5))               ==> 22
(\\ g(3 5))                ==> 22 ; commas can be omitted

(\\ f(g(f(4),f(f(8)))) )   === (f (g (f 4) (f (f 8))))
(\\ f(g(f(4),f(f(8)))) )   ==> 51

; and you can also use suffix functions
(\\ 18! )                  ==> 6402373705728000
(\\ 18 ! )                 ==> 6402373705728000
(\\ (18)! )                ==> 6402373705728000
(\\ (10 + 8)! )            ==> 6402373705728000
```

## Extension and Customization
We can add our own operators:

```scheme
; let's create an operator for exponentiation
> (define (⊡ a b) (expt a b))

; let's add it, and let its precedence be higher than addition and multiplication
; ( "+" has precedence 2, and "*" has precedence 3)
> (define \\operators (put \\operators '⊡ 4))

; and now let's use it
(\\  2 + 11 ⊡ 5)           ==>  161053
(\\  (2 + 11) ⊡ 5)         ==>  371293
```

We can extend our mathematical operations with our own suffixes:

```scheme
; let's create a function for raising to the fourth power
> (define (⁴ x) (* x x x x))

; let's add it to the list of postfix functions
> (define \\postfix-functions (put \\postfix-functions '⁴ #t))

; and now let's use it
(\\  2⁴ )                  ==>  16
(\\  2 ⁴ )                 ==>  16
(\\  (2)⁴ )                ==>  16
(\\  (2 + 1)⁴ )            ==>  81

; let's see how it works with functions
> (define (f x) (\\ x + 2))

(\\  f(2)⁴ )               ==> 256
(\\  f(2⁴) )               ==>  18
```

## Common Errors

Spaces next to symbols are very important!
```scheme
; let's add a regular value
> (define a 3)

; and also a somewhat unintelligent symbol |a!|, with which we will associate a number
> (define a! 777)

((\\ a !)                  ==>  6    ; this is the factorial of the number 3, all is well
((\\ a!)                   ==>  777  ; but this is the value of the symbol |a!|

```

## Additional Examples for Regression Testing

As you know, all the examples and samples in the Ol Reference are used as tests. Primarily, these are regression tests (automatic checks that ensure that a new version of Ol does not break anything old).

Infix notation can have a very, very large number of different arguments and use cases. Therefore, a very, very large number of different tests are required. So, the following block will be very helpful.

```scheme
; simple tests
( \\ 3 + 8 )               ==>  11
( \\ 8 + 3 )               ==>  11
( \\ 7 - 2 )               ==>   5
( \\ 2 - 7 )               ==>  -5
( \\ 3 * 8 )               ==>  24
( \\ 8 * 3 )               ==>  24
( \\ 8 / 3 )               ==> 8/3
( \\ 3 / 8 )               ==> 3/8
( \\ 3 ^ 8 )               ==> 6561
( \\ 8 ^ 3 )               ==> 512

; two identical operators
( \\ 2 + 5 + 7 )           ==>  14
( \\ 2 - 5 - 7 )           ==> -10
( \\ 2 * 5 * 7 )           ==>  70
( \\ 2 / 5 / 7 )           ==> 2/35
( \\ 2 ^ 3 ^ 4 )           ==> 2417851639229258349412352

; two different operators
; note that "*" is performed before "+" due to the difference in operator precedence
( \\ 2 + 5 - 7 )           ==>   0
( \\ 2 + 5 * 7 )           ==>  37
( \\ 2 + 5 / 7 )           ==> 19/7
( \\ 2 + 5 ^ 7 )           ==> 78127

( \\ 2 - 5 + 7 )           ==>   4
( \\ 2 - 5 * 7 )           ==> -33
( \\ 2 - 5 / 7 )           ==> 9/7
( \\ 2 - 5 ^ 7 )           ==> -78123

( \\ 2 * 5 + 7 )           ==>  17
( \\ 2 * 5 - 7 )           ==>   3
( \\ 2 * 5 / 7 )           ==> 10/7
( \\ 2 * 5 ^ 7 )           ==> 156250

( \\ 2 / 5 + 7 )           ==>  37/5
( \\ 2 / 5 - 7 )           ==> -33/5
( \\ 2 / 5 * 7 )           ==>  14/5
( \\ 2 / 5 ^ 7 )           ==> 2/78125

( \\ 2 ^ 5 + 7 )           ==>  39
( \\ 2 ^ 5 - 7 )           ==>  25
( \\ 2 ^ 5 * 7 )           ==> 224
( \\ 2 ^ 5 / 7 )           ==>  32/7

; how about parentheses?
( \\ (2 + 5) * 7 )         ==>  49
( \\ (2 + 5) / 7 )         ==>   1
( \\ (2 - 5) ^ 7 )         ==> -2187
( \\ (2 * 5) ^ 7 )         ==> 10000000
( \\ (2 / 5) ^ 7 )         ==> 128/78125

; more, more crazy parentheses!
( \\ ((((2 + 5))))) * 7 )  ==>  49
( \\ ((((2 * 5))) ^ 7)))   ==> 10000000

; ok, a couple of tests with 4 operations
( \\ 2 + 5 + 7 + 11 + 13 )     ==>  38
( \\ 2 + 5 * 7 + 11 * 13 )     ==> 180
( \\ 2 + 5 * 7 ^ 11 - 13 )     ==> 9886633704
( \\ 2 + 5 * 7 ^ 11 * 13 )     ==> 128526238297
( \\ 2 / 5 / 7 / 11 / 13 )     ==> 2/5005

( \\ 2 / (5 / 7) / 11 / 13 )   ==> 14/715
( \\ 2 / (5 / 7 / 11) / 13 )   ==> 154/65

( \\ (2 + 5) * 7 ^ (11 - 13) ) ==>  1/7

; how about negative and rational numbers?
( \\ 2 + 5/3 + 7 )             ==> 32/3
( \\ 2 + 5/3 + +7 )            ==> 32/3
( \\ 2 + 5/3 + -7 )            ==> -10/3
( \\ 2 + 5/3 * -7 )            ==> -29/3

; postfix functions
( \\ 7! )                      ==> 5040
( \\ 7! + 5! )                 ==> 5160
( \\ (5 + 7)! )                ==> 479001600
( \\ 7! + 5! * 3! )            ==> 5760
( \\ 7 ! + 5 ! * 3 !)          ==> 5760
( \\ (7!) + (5!) * (3!) )      ==> 5760
( \\ (7! + 5!) * 3! )          ==> 30960
( \\ (7 ! + (5)!) * ((3))!)    ==> 30960
( \\ 7² + 5² * 3²)             ==> 274

; and regular ones too
( \\ sqrt(7) )                 ==> 23543191457/8898489952
( \\ sqrt(7, 0.001) )          ==> 108497/41008
( \\ gcd(3 * 8, 44) )          ==>   4
( \\ 2 ^ gcd(3 * 8, 44) )      ==>  16
( \\ expt(2, gcd(3 * 8, 44)) ) ==>  16
```## Examples with a More Systematic Approach

Default precedence: `+ -` = 2, `* /` = 3, `^` = 4 (right-associative).

```scheme
; preamble
> (define a 3)
> (define b 5)
> (define c 7)
> (define d 11)

> (define ^ expt)

> (define (f x) (\\ x + 2))
> (define (g x y) (\\ 2 * x + 3 * y + 1))
> (define (² x) (* x x))

; 1. Degenerate cases: one operand
(\\ 5)                         ==> 5
(\\ a)                         ==> 3
(\\ (5))                       ==> 5
(\\ ((a)))                     ==> 3
(\\ f(a))                      ==> 5
(\\ (f(a)))                    ==> 5

; 2. Variables instead of numbers
(\\ a + b)                     ==> 8
(\\ a - b)                     ==> -2
(\\ a * b)                     ==> 15
(\\ a / b)                     ==> 3/5
(\\ a ^ b)                     ==> 243
(\\ b ^ a)                     ==> 125
(\\ a * b + c * d)             ==> 92
(\\ a / b + c / d)             ==> 68/55
(\\ a ^ b * c)                 ==> 1701
(\\ a * b ^ c)                 ==> 234375

; 3. Parsing structure (checking the tree, not the value)
(\\ a - b - c)                 === (- (- a b) c)
(\\ a / b / c)                 === (/ (/ a b) c)
(\\ a + b + c + d)             === (+ (+ (+ a b) c) d)
(\\ a ^ b ^ c)                 === (^ a (^ b c))
(\\ a * b + c * d)             === (+ (* a b) (* c d))
(\\ a + b * c ^ d)             === (+ a (* b (^ c d)))
(\\ a ^ b * c)                 === (* (^ a b) c)
(\\ a * b ^ c)                 === (* a (^ b c))
(\\ a - b + c)                 === (+ (- a b) c)
(\\ a / b * c)                 === (* (/ a b) c)
(\\ f(a + b))                  === (f (+ a b))
(\\ g(a, b * c))               === (g a (* b c))
(\\ f(a) + f(b))               === (+ (f a) (f b))
(\\ f(a) * g(b, c))            === (* (f a) (g b c))

; 4. Associativity (left for + - * /, right for ^)
(\\ 100 - 10 - 5)              ==> 85
(\\ 100 - (10 - 5))            ==> 95
(\\ 2 - (5 - 7))               ==> 4
(\\ 100 / 10 / 5)              ==> 2
(\\ 100 / (10 / 5))            ==> 50
(\\ 24 / 4 * 3)                ==> 18
(\\ 24 / (4 * 3))              ==> 2
(\\ 1 - 2 - 3 - 4)             ==> -8
(\\ 1 - 2 + 3 - 4 + 5)         ==> 3
(\\ 64 / 4 / 2 / 2)            ==> 4
(\\ 2 * 3 * 4 / 6)             ==> 4

; if ^ were left-associative, the results would be different
(\\ 2 ^ 3 ^ 2)                 ==> 512 ; not 64
(\\ (2 ^ 3) ^ 2)               ==> 64
(\\ 2 ^ 1 ^ 3)                 ==> 2 ; not 8
(\\ 4 ^ 3 ^ 2)                 ==> 262144 ; not 4096
(\\ 2 ^ 2 ^ 2 ^ 2)             ==> 65536 ; not 256

; 5. Precedence
(\\ 2 * 3 ^ 2)                 ==> 18
(\\ (2 * 3) ^ 2)               ==> 36
(\\ 2 ^ 3 * 2)                 ==> 16
(\\ 2 + 3 ^ 2 * 2)             ==> 20
(\\ 2 * 3 ^ 2 + 1)             ==> 19
(\\ 2 ^ 3 ^ 2 / 8)             ==> 64
(\\ 1 + 2 * 3 - 4 / 2)         ==> 5
(\\ 10 - 2 * 3 + 4)            ==> 8
(\\ 2 * 3 + 4 * 5)             ==> 26
(\\ 1 + 2 * 3 ^ 2 / 6 - 4)     ==> 0

; 6. Parentheses
(\\ (a) + (b))                   ==> 8
(\\ ((a)) + ((b)))               ==> 8
(\\ ((a + b)) * ((c)))           ==> 56
(\\ (a + (b + (c + d))))         ==> 26
(\\ ((a + b) + c) + d)           ==> 26
(\\ (a + b) * (c - d))           ==> -32
(\\ a - (b - c))                 ==> 5
(\\ a - (b - (c - d)))           ==> -6
(\\ 2 * (3 + 4) * 5)             ==> 70
(\\ (1 + 2) * (3 + 4) * (5 + 6)) ==> 231
(\\ ((2 + 3) * (4 - 1)) ^ 2 / 5) ==> 45
(\\ (1 / 2) ^ 3)                 ==> 1/8

; spaces around parentheses can be omitted
(\\ (a + b)*(c + d))           ==> 144
(\\ 2 *(a + b))                ==> 16
(\\ (a + b)* c)                ==> 56

; 7. Numbers: negative, with sign, rational, real
(\\ 2 + +7)                    ==> 9
(\\ 5 + -3)                    ==> 2
(\\ 5 - -3)                    ==> 8
(\\ 5 * -3)                    ==> -15
(\\ -3 + 5)                    ==> 2
(\\ 2 ^ -1)                    ==> 1/2
(\\ 1/2 + 1/3)                 ==> 5/6
(\\ 1/2 - 1/3)                 ==> 1/6
(\\ 1/2 * 2/3)                 ==> 1/3
(\\ 1/2 / 1/4)                 ==> 2
(\\ 1 / 2 + 1 / 3 + 1 / 6)     ==> 1
(\\ 9 / 5 * 100 + 32)          ==> 212
(\\ 0.5 + 0.25)                ==> 0.75

; 8. Zeros and ones
(\\ 0 + 0)                     ==> 0
(\\ 0 * 5)                     ==> 0
(\\ 5 - 5)                     ==> 0
(\\ 0 / 5)                     ==> 0
(\\ 5 ^ 0)                     ==> 1
(\\ 0 ^ 5)                     ==> 0
(\\ 1 ^ 1000)                  ==> 1
(\\ 1 * 1 * 1 * 1)             ==> 1

; 9. Large numbers
(\\ 2 ^ 64)                    ==> 18446744073709551616
(\\ 2 ^ 64 - 1)                ==> 18446744073709551615
(\\ 2 ^ 100)                   ==> 1267650600228229401496703205376
(\\ 10 ^ 18 + 1)               ==> 1000000000000000001
(\\ 99999999999 * 99999999999) ==> 9999999999800000000001
(\\ 20!)                       ==> 2432902008176640000

; 10. Function calls
(\\ f(4))                      ==> 6
(\\ f(a))                      ==> 5
(\\ f(a + b))                  ==> 10
(\\ f(a + b * c))              ==> 40
(\\ f((a + b) * c))            ==> 58
(\\ f(2 ^ 3))                  ==> 10
(\\ g(a, b))                   ==> 22
(\\ g(a b))                    ==> 22     ; commas are optional
(\\ g(a,b))                    ==> 22     ; spaces around comma are optional
(\\ g( a , b ))                ==> 22
(\\ g(a * b, c - d))           ==> 19
(\\ g(f(a), f(b)))             ==> 32
(\\ f(g(a, b)))                ==> 24
(\\ f(f(f(f(0)))))             ==> 8
(\\ g(max(1, 2), min(3, 4)))   ==> 14

; function without arguments
> (define (h) 42)

(\\ h())                       ==> 42
(\\ h() + 1)                   ==> 43

; from the documentation
(\\ sqrt(7))                   ==> 23543191457/8898489952
(\\ sqrt(7, 0.001))            ==> 108497/41008
(\\ gcd(3 * 8, 44))            ==> 4
(\\ 2 ^ gcd(3 * 8, 44))        ==> 16
(\\ expt(2, gcd(3 * 8, 44)))   ==> 16
(\\ f(g(f(4),f(f(8)))))        ==> 51

; 11. Postfix functions
> (define (sq x) (\\ x * x))

(sq 7)                         ==> 49

> (define z (\\ a * b + c))

z                              ==> 22

((lambda (a b) (\\ a * b + 1)) 4 5)         ==> 21   ; local a, b override global
(let ((a 10) (b 20)) (\\ a + b))            ==> 30
(let ((a 10) (b 20)) (\\ f(a) + g(a, b)))   ==> 93   ; f(10)=12, g(10,20)=81
(let* ((x 2) (y (\\ x ^ 3))) (\\ y + x))    ==> 10

(+ 1 (\\ 2 * 3))                            ==> 7
(list (\\ 1 + 2) (\\ 3 * 4))                ==> '(3 12)
(map (lambda (x) (\\ x * x + 1)) '(1 2 3))  ==> '(2 5 10)
(if (= (\\ 2 + 2) 4) 'yes 'no)              ==> 'yes

; recursion
> (define (fact n) (if (= n 0) 1 (\\ n * fact(n - 1))))

(fact 5)                       ==> 120
(fact 20)                      ==> 2432902008176640000

> (define (fib n) (if (< n 2) n (\\ fib(n - 1) + fib(n - 2))))

(fib 10)                       ==> 55

; 12. Spaces and symbols: what is a symbol, and what is an operator
> (define a+b 100)
> (define a-b 200)
> (define a*b 300)
> (define a! 777)

(\\ a + b)                     ==> 8      ; operation
(\\ a+b)                       ==> 100      ; symbol |a+b|
(\\ a-b)                       ==> 200
(\\ a*b)                       ==> 300
(\\ a+b + 1)                   ==> 101
(\\ a+b * 2)                   ==> 200
(\\ a*b - a-b)                 ==> 100
(\\ a!)                        ==> 777
(\\ a !)                       ==> 6
(\\ a ! + 1)                   ==> 778
(\\ a ! + 1)                   ==> 7
(\\ 18!)                       ==> 6402373705728000   ; number + function
(\\ f(a+b))                    ==> 102

; 13. Formatting of source code
(\\ 1 + 2)                       ==> 3
(\\      1      +      2      )  ==> 3
(\\ 1
    +
    2)                           ==> 3
(\\ 1 +
    2 *
    3)                           ==> 7
(\\ f(
      a
    ) + g(
      a,
      b
    ))                           ==> 27
(\\ \\(1 + 2) * (3 + 4))         ==> 21

; 14. Macro in context: scopes and nesting
> (define (sq x) (\\ x * x))

(sq 7)                           ==> 49

> (define z (\\ a * b + c))

z                                ==> 22

((lambda (a b) (\\ a * b + 1)) 4 5)         ==> 21   ; local a, b override global
(let ((a 10) (b 20)) (\\ a + b))            ==> 30
(let ((a 10) (b 20)) (\\ f(a) + g(a, b)))   ==> 93   ; f(10)=12, g(10,20)=81
(let* ((x 2) (y (\\ x ^ 3))) (\\ y + x))    ==> 10

(+ 1 (\\ 2 * 3))                            ==> 7
(list (\\ 1 + 2) (\\ 3 * 4))                ==> '(3 12)
(map (lambda (x) (\\ x * x + 1)) '(1 2 3))  ==> '(2 5 10)
(if (= (\\ 2 + 2) 4) 'yes 'no)              ==> 'yes

; 15. "Real" formulas
(\\ 100 * (100 + 1) / 2)                          ==> 5050     ; sum 1..100
(\\ 2 * a ^ 3 + 3 * a ^ 2 - 5 * a + 7)            ==> 73     ; polynomial at a = 3
(\\ sqrt(3 ^ 2 + 4 ^ 2))                          ==> 5
(\\ (a + b + c) / 3)                              ==> 5     ; average
(\\ (a ^ 2 + b ^ 2 + c ^ 2) / 3 - ((a + b + c) / 3) ^ 2)  ==> 8/3   ; variance: 83/3 - 25

; 16. Extending: user operators
; (execute AT THE END — overrides the global \\operators)
> (define (⊡ a b) (expt a b))
> (define \\operators (put \\operators '⊡ 4))

(\\ 2 + 11 ⊡ 5)                 ==> 161053
(\\ (2 + 11) ⊡ 5)               ==> 371293
(\\ 2 ⊡ 3 + 1)                  ==> 9
(\\ 2 ⊡ 3 * 2)                  ==> 16
(\\ 2 ⊡ 3 ⊡ 2)                  ==> 16

; operator with precedence lower than +
> (define (⊜ a b) (if (= a b) 1 0))
> (define \\operators (put \\operators '⊜ 1))

(\\ 2 + 3 ⊜ 5)                  ==> 1
(\\ 2 + 3 ⊜ 6)                  ==> 0
(\\ 2 * 3 ⊜ 1 + 5)              ==> 1

; existing operators continue to work
(\\ 2 + 3 * 4 ^ 2)              ==> 50

; 17. Extending: user postfix functions
> (define (⁴ x) (* x x x x))
> (define \\postfix-functions (put \\postfix-functions '⁴ #t))

(\\ 2⁴)                         ==> 16
(\\ 2 ⁴)                        ==> 16
(\\ (2)⁴)                       ==> 16
(\\ (2 + 1)⁴)                   ==> 81
(\\ f(2)⁴)                      ==> 256
(\\ f(2⁴))                      ==> 18
(\\ 2⁴ + 1)                     ==> 17
(\\ 2 * 2⁴)                     ==> 32
(\\ 2⁴ !)                       ==> 20922789888000   ; (2⁴)!
(\\ 3² + 2⁴)                    ==> 25
```
