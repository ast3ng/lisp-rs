### Usage
```bash
./lisp-rs "path to your souruce"
```

### syntax
```lisp
; ======== basic syntax ========
; Comments begin with ';'.
; Basically there're three types number, string and list.

; A number literal must be a natural number. '-1' will begi; considered as a symbol.
12
-1 ; incorrect

; String is quoted with `"`.
"abc"

; List is quoted with `()`, and elements are splited with
; spaces.
; But just write `()`, will be considered as a function
; call. So, you need add `'` before it.
(1 2 3) ; incorrect, this called function `1`
'(1 2 3) ; a list contains 1, 2, 3

; ======== builtin functions ========
; `'` stops eval, makes them literal
'(1 2 3) ; a list
'1

; `+` adds numbers together
(+ 1 2)
(+ 1 2 3 4 5) ; any numbers of parameter is allowed
(+) ; this equals 0

; `-` adds opposite numbers together
(- 1 3) ; -4
(-) ; 0

; `eq` adjust whther two parameters are qual
(eq "1" "2") ; returns false (in fact an empty list `()`)
(eq 1 1) ; returns random things but false

; `if` if cond is true, will eval the first branch, else 
; will eval the second branch
(if () 1 0) ; 0
(if (1) 1 0) ; 1 

; `defun` revices a symbol whitch is this function's name,
; a list of symbols whitch is parameter list, then the 
; function body.
(defun add1 (x) (+ x 1))

; `car` gets the first element of a list
(car '(1 2 3)) ; 1 

; `cdr` gets the left part except the fisrt element of a
; list
(cdr '(1 2 3)) ; (2 3)

; `cons` adds the element to the front of a list
(cons 1 '(2 3)) ; (1 2 3)

; `print` prints to the stdout
(print 1) ; 1 will appear on your screen

; `eval` will eval the code 
(eval '(print 1)) ; still print
```

### examples
recursion
```lisp
(defun mul (a b) if (eq a 1) b (+ b (mul (+ a (- 1)) b)))
(print (mul 2 3)) ; 6
```

suspicious applicative
```lisp
(defun echo (x) x)
(defun apply (f a)
    (if a (cons ((echo f) (car a)) (apply f (cdr a))) '())s
)
(apply 'print '(1 2 3))
```

suspicious currying
```lisp
(defun cur (a e) 
    (if a
        (cons (car a) (cur (cdr a) e))
        (cons e '()))
)
(print (eval (cur '(+ 1 2) 3)))
```
