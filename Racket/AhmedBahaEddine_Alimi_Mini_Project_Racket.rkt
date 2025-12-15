;;Ahmed Baha Eddine Alimi - SD-01 - Mini Project (Racket)
#lang racket

(require racket/stream)

;; Section 1.1: Pseudo-Random Generation

; Exercise 1.1.1: Linear Congruential Generator
(struct gen (state) #:transparent)

(define (mk-gen n)
  (gen (inexact->exact (modulo n 4294967296)))) ; bound initial seed to 2^32

; Using common LCG parameters: a=1664525, c=1013904223, m=2^32
(define (next-gen g)
  (let ([a 1664525]
        [c 1013904223]
        [m 4294967296]) ; 2^32
    (gen (modulo (+ (* a (gen-state g)) c) m))))

; Exercise 1.1.2: Random integer in range
(define (rnd-integer i j)
  (lambda (g)
    (let* ([range (- j i)]
           [raw-val (gen-state g)]
           [scaled-val (if (zero? range) 0 (modulo raw-val (abs range)))]
           [result (+ i scaled-val)]
           [next-g (next-gen g)])
      (cons result next-g))))

; Exercise 1.1.3: Stream of integers
(define (stream-integers n m g)
  (let ([rnd-fn (rnd-integer n m)])
    (let ([result (rnd-fn g)])
      (stream-cons 
       (car result)
       (stream-integers n m (cdr result))))))

; Exercise 1.1.4: Higher-order stream random
(define (stream-random f g)
  (let ([result (f g)])
    (stream-cons 
     (car result)
     (stream-random f (cdr result)))))

;; Section 1.2: Generating User-Defined Structures

; Exercise 1.2.1: Random boolean
(define (rnd-bool g)
  (let ([result ((rnd-integer 0 2) g)])
    (cons (= (car result) 1) (cdr result))))

; Exercise 1.2.2: Random element from list
(define (rnd-element lst)
  (lambda (g)
    (let ([idx-result ((rnd-integer 0 (length lst)) g)])
      (cons (list-ref lst (car idx-result)) (cdr idx-result)))))

; Exercise 1.2.3: Random pair
(define (rnd-pair f1 f2)
  (lambda (g)
    (let* ([result1 (f1 g)]
           [val1 (car result1)]
           [g2 (cdr result1)]
           [result2 (f2 g2)]
           [val2 (car result2)]
           [g3 (cdr result2)])
      (cons (cons val1 val2) g3))))

; Exercise 1.2.4: Random list
(define (rnd-list f n)
  (lambda (g)
    (define (build-list-helper remaining current-g acc)
      (if (= remaining 0)
          (cons (reverse acc) current-g)
          (let ([result (f current-g)])
            (build-list-helper (- remaining 1) 
                              (cdr result) 
                              (cons (car result) acc)))))
    (build-list-helper n g '())))

; Exercise 1.2.5: Polyvariadic gen*
(define (gen* . args)
  (lambda (g)
    (define (apply-generators funcs current-g acc)
      (if (null? funcs)
          (cons (reverse acc) current-g)
          (let ([result ((car funcs) current-g)])
            (apply-generators (cdr funcs) 
                             (cdr result) 
                             (cons (car result) acc)))))
    (apply-generators args g '())))

; Exercise 1.2.6: Random struct
(define (rnd-struct mk . args)
  (lambda (g)
    (let ([gen-result ((apply gen* args) g)])
      (cons (apply mk (car gen-result)) (cdr gen-result)))))

;; Section 1.3: Generating Expressions and Functions

;; Exercise 1.3.1: Generating random integer expressions
(define (rnd-int-expr vars g #:depth [depth 3])
  (define (choose-base g)
    (if (zero? (modulo (gen-state g) 2))
        (cons (list-ref vars (modulo (gen-state g) (length vars))) g)
        (cons (modulo (gen-state g) 100) g))) ;

  (if (zero? depth)
      (choose-base g)
      (let* ([choice (modulo (gen-state g) 4)]
             [g1 (next-gen g)])
        (cond
          [(= choice 0) (choose-base g)]
          [(= choice 1)
           (let* ([e1g (rnd-int-expr vars g1 #:depth (sub1 depth))]
                  [e1 (car e1g)]
                  [g2 (cdr e1g)]
                  [e2g (rnd-int-expr vars g2 #:depth (sub1 depth))]
                  [e2 (car e2g)]
                  [g3 (cdr e2g)])
             (cons (list '+ e1 e2) g3))]
          [(= choice 2)
           (let* ([e1g (rnd-int-expr vars g1 #:depth (sub1 depth))]
                  [e1 (car e1g)]
                  [g2 (cdr e1g)]
                  [e2g (rnd-int-expr vars g2 #:depth (sub1 depth))]
                  [e2 (car e2g)]
                  [g3 (cdr e2g)])
             (cons (list '* e1 e2) g3))]
          [else (choose-base g1)]))))

;; Exercise 1.3.2: Generating random int->int expressions
(define (rnd-int->int-expr g)
  (let* ([choice-result ((rnd-integer 0 4) g)]
         [choice (car choice-result)]
         [g2 (cdr choice-result)])
    (cond
      [(= choice 0) ; identity
       (cons '(lambda (n) n) g2)]
      [(= choice 1) ; constant
       (let ([const-result ((rnd-integer -50 51) g2)])
         (cons `(lambda (n) ,(car const-result)) (cdr const-result)))]
      [(= choice 2) ; addition
       (let ([const-result ((rnd-integer -50 51) g2)])
         (cons `(lambda (n) (+ n ,(car const-result))) (cdr const-result)))]
      [(= choice 3) ; multiplication
       (let ([const-result ((rnd-integer -50 51) g2)])
         (cons `(lambda (n) (* n ,(car const-result))) (cdr const-result)))])))

;; Helper: 
(define (make-proc-from-expr expr)
  ;; expr is expected to be a list: (lambda (n) BODY)
  (match expr
    [(list 'lambda (list 'n) 'n) (lambda (n) n)]
    [(list 'lambda (list 'n) body)
     (cond
       [(number? body) (lambda (n) body)]
       [(and (list? body) (eq? (first body) '+)
             (eq? (second body) 'n)
             (number? (third body)))
        (let ([k (third body)])
          (lambda (n) (+ n k)))]
       [(and (list? body) (eq? (first body) '*)
             (eq? (second body) 'n)
             (number? (third body)))
        (let ([k (third body)])
          (lambda (n) (* n k)))]
       [else
        ;; fallback: identity if unrecognized
        (lambda (n) n)])]
    [else (lambda (n) n)]))

; Exercise 1.3.3: Random functions
(define (rnd-int->int g)
  (let ([expr-result (rnd-int->int-expr g)])
    (let ([expr (car expr-result)]
          [next-g (cdr expr-result)])
      (cons (make-proc-from-expr expr) next-g))))

; Exercise 1.3.4: Random function with expression (returns pair: (procedure . expression))
(define (rnd-int->int-with-expr g)
  (let ([expr-result (rnd-int->int-expr g)])
    (let ([expr (car expr-result)]
          [next-g (cdr expr-result)])
      (cons (cons (make-proc-from-expr expr) expr) next-g))))

;; Section 1.4: Checking User-Defined Properties

(struct property (generator predicate) #:transparent)

; Exercise 1.4.1: Stream of counterexamples
(define (stream-counterexamples prop g)
  (define (helper current-g count)
    (if (>= count 100)
        empty-stream
        (let* ([gen-result ((property-generator prop) current-g)]
               [value (car gen-result)]
               [new-g (cdr gen-result)])
          (if ((property-predicate prop) value)
              (helper new-g (+ count 1))
              (stream-cons value (helper new-g (+ count 1)))))))
  (helper g 0))

; Exercise 1.4.2: Stream of single counterexample
(define (stream-counterexample prop g)
  (let ([counterexamples (stream-counterexamples prop g)])
    (if (stream-empty? counterexamples)
        empty-stream
        (stream-cons (stream-first counterexamples) empty-stream))))

; Exercise 1.4.3: Check property
(define (check prop)
  (let* ([seed (inexact->exact (modulo (current-seconds) 4294967296))]
         [g (mk-gen seed)]
         [counterexample-stream (stream-counterexample prop g)])
    (if (stream-empty? counterexample-stream)
        (displayln "Success")
        (begin
          (displayln "Falsified!")
          (display "Counterexample: ")
          (displayln (stream-first counterexample-stream))))))

;; Section 1.5: Implementing Properties

; Exercise 1.5.1: Random 2D point
(define (rnd-2D-point g)
  (let* ([x-result ((rnd-integer -10 11) g)]
         [y-result ((rnd-integer -10 11) (cdr x-result))])
    (cons (cons (car x-result) (car y-result)) (cdr y-result))))

; Exercise 1.5.2: Euclidean distance
(define (euclidean-distance-2D p1 p2)
  (let ([x1 (car p1)]
        [y1 (cdr p1)]
        [x2 (car p2)]
        [y2 (cdr p2)])
    (sqrt (+ (expt (- x2 x1) 2) (expt (- y2 y1) 2)))))

; Exercise 1.5.3: Triangular inequality property
(define (triangular gen mu)
  (property
    (rnd-list gen 3)
    (lambda (points)
      (let ([p1 (first points)]
            [p2 (second points)]
            [p3 (third points)])
        (>= (+ (mu p1 p2) (mu p2 p3)) (mu p1 p3))))))

;; Helper Functions

; Identity function
(define (identity x) x)

; Generate random-length lists
(define (rnd-list-variable f max-len)
  (lambda (g)
    (let* ([len-result ((rnd-integer 1 (+ max-len 1)) g)]
           [length (car len-result)]
           [g2 (cdr len-result)])
      ((rnd-list f length) g2))))

; Generate random predicates
(define (rnd-predicate g)
  (let* ([choice-result ((rnd-integer 0 4) g)]
         [choice (car choice-result)]
         [g2 (cdr choice-result)])
    (cond
      [(= choice 0) ; always true
       (cons (lambda (x) #t) g2)]
      [(= choice 1) ; always false
       (cons (lambda (x) #f) g2)]
      [(= choice 2) ; greater than threshold
       (let ([threshold-result ((rnd-integer -25 26) g2)])
         (cons (lambda (x) (> x (car threshold-result))) (cdr threshold-result)))]
      [(= choice 3) ; even
       (cons (lambda (x) (even? x)) g2)]
      [else ; fallback
       (cons (lambda (x) #t) g2)])))

; Exercise 1.5.4: First functor law
(define (functor-law-1 map-fn)
  (property
    (rnd-list-variable (rnd-integer -50 51) 100)
    (lambda (lst)
      (equal? (map-fn identity lst) lst))))

; Exercise 1.5.5: Second functor law (extra credit)
(define (functor-law-2 map-fn)
  (property
    (gen* 
     rnd-int->int
     rnd-int->int
     (rnd-list-variable (rnd-integer -50 51) 20))
    (lambda (data)
      (let ([f (first data)]
            [g (second data)]
            [lst (third data)])
        (equal? (map-fn f (map-fn g lst))
                (map-fn (lambda (x) (f (g x))) lst))))))

; Exercise 1.5.6: Filter shortens list (extra credit)
(define (filter-shortens-list filter-fn)
  (property
    (gen*
     rnd-predicate
     (rnd-list-variable (rnd-integer -50 51) 100))
    (lambda (data)
      (let ([pred (first data)]
            [lst (second data)])
        (<= (length (filter-fn pred lst)) (length lst))))))


;; ============================================================================
;; Section 1.6: Proving Properties (Formal Proofs - Comments)
;; ============================================================================

#|
Exercise 1.6.1: Proof of first functor law for map

Definition of map:
(define (map f lst)
  (cond
    [(null? lst) '()]
    [else (cons (f (car lst)) (map f (cdr lst)))]))

Definition of identity:
(define (identity x) x)

Proof by structural induction on lst:

Base case: lst = '()
(map identity '())
= '()  [by definition of map]
= lst

Inductive case: lst = (cons x xs)
Assume (map identity xs) = xs (inductive hypothesis)

(map identity (cons x xs))
= (cons (identity x) (map identity xs))  [by definition of map]
= (cons x (map identity xs))  [by definition of identity]
= (cons x xs)  [by inductive hypothesis]
= lst

Therefore, (map identity lst) = lst for any list lst.

Exercise 1.6.2: Proof of second functor law for map

Proof by structural induction on lst:

Base case: lst = '()
(map f (map g '()))
= (map f '())  [by definition of map]
= '()  [by definition of map]
= (map (lambda (x) (f (g x))) '())  [by definition of map]

Inductive case: lst = (cons x xs)
Assume (map f (map g xs)) = (map (lambda (x) (f (g x))) xs)

(map f (map g (cons x xs)))
= (map f (cons (g x) (map g xs)))  [by definition of map]
= (cons (f (g x)) (map f (map g xs)))  [by definition of map]
= (cons (f (g x)) (map (lambda (x) (f (g x))) xs))  [by inductive hypothesis]
= (cons ((lambda (x) (f (g x))) x) (map (lambda (x) (f (g x))) xs))  [by lambda application]
= (map (lambda (x) (f (g x))) (cons x xs))  [by definition of map]

Therefore, the second functor law holds.

Exercise 1.6.3: Proof that filtering cannot increase length

Definition of filter:
(define (filter p lst)
  (cond
    [(null? lst) '()]
    [(p (car lst)) (cons (car lst) (filter p (cdr lst)))]
    [else (filter p (cdr lst))]))

Proof by structural induction on lst:

Base case: lst = '()
(length (filter p '()))
= (length '())  [by definition of filter]
= 0  [by definition of length]
<= 0
= (length '())  [by definition of length]

Inductive case: lst = (cons x xs)
Assume (length (filter p xs)) <= (length xs)

Case 1: (p x) is true
(length (filter p (cons x xs)))
= (length (cons x (filter p xs)))  [by definition of filter]
= (+ 1 (length (filter p xs)))  [by definition of length]
<= (+ 1 (length xs))  [by inductive hypothesis]
= (length (cons x xs))  [by definition of length]

Case 2: (p x) is false
(length (filter p (cons x xs)))
= (length (filter p xs))  [by definition of filter]
<= (length xs)  [by inductive hypothesis]
< (+ 1 (length xs))  [since length xs >= 0]
= (length (cons x xs))  [by definition of length]

Therefore, (length (filter p lst)) <= (length lst) for any predicate p and list lst.
|#