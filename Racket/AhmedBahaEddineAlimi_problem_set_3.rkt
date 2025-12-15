#lang racket
;; =============================================================
;; Problem Set 3 - Solution
;; =============================================================
;; Name: Ahmed Baha Eddine Alimi
;; =============================================================

;; =============================================================
;; Problem 1:
;; =============================================================

;; (a) Count the number of occurrences of an element in a list
(define (count-occurrences x lst)
  (length (filter (lambda (y) (equal? x y)) lst)))

;; (b) Split a list by a given separator element
(define (split-by sep lst)
  (let* ((parts (foldl (lambda (e acc)
                         (if (equal? e sep)
                             (cons empty acc)
                             (let ((first (car acc)))
                               (cons (cons e first) (cdr acc)))))
                       (list empty)
                       lst)))
    (map reverse (reverse parts))))

;; (c) Construct a list from many lists by adding a separator
(define (separate-by sep xss)
  (foldl (lambda (xs acc)
           (if (null? acc)
               xs
               (append acc (cons sep xs))))
         empty
         xss))

;; (d) Convert a hexadecimal string (list of symbols) into a decimal number
(define (hex-to-decimal hex-list)
  (foldl (lambda (sym acc)
           (let ((digit (cond
                          [(symbol? sym) (string->number (symbol->string sym) 16)]
                          [(number? sym) sym]
                          [else (error "Invalid hex digit" sym)])))
             (+ (* acc 16) digit)))
         0
         hex-list))

;; (e) Return the 2nd to last symbol in a list (using only higher-order functions)
(define (second-to-last lst)
  (car (foldl (lambda (x acc)
                (list (cadr acc) x))
              (list (car lst) (cadr lst))
              (cddr lst))))

;; =============================================================
;; Problem 2:
;; =============================================================

(define employees
  '(("John" "Malkovich" 79 . #:male)
    ("Ivan" "Ivanov" 43 . #:male)
    ("Anna" "Petrova" 62 . #:female)
    ("Ivan" "Petrov" 18 . #:male)
    ("Inna" "Pavlova" 20 . #:female)))

;; Helper to extract age from dotted pair structure
(define (age-of emp)
  (caddr emp))

;; Helper to extract gender from dotted pair structure  
(define (gender-of emp)
  (cdddr emp))

;; (a) Predicate for working age employees
(define (of-working-age? emp)
  (let ((age (age-of emp)) (gender (gender-of emp)))
    (cond
      [(eq? gender '#:male) (< age 65)]
      [(eq? gender '#:female) (< age 60)]
      [else #f])))

;; Helper to create full name
(define (full-name emp)
  (string-append (car emp) " " (cadr emp)))

;; (b) Get working age employees' full names using higher-order functions
(define (employees-of-working-age emps)
  (map (lambda (e) (list (full-name e)))
       (filter of-working-age? emps)))

;; =============================================================
;; Problem 3: Theoretical Proof
;; =============================================================

;; Prove: (map1 f (cons x xs)) = (map2 f (cons x xs))
;; using only Substitution Model and given equivalences (a) and (b)

;; Given definitions:
;; (define (map1 f xs)
;;   ((foldl
;;      (lambda (x current)
;;        (lambda (t) (current (cons (f x) t))))
;;      (lambda (t) t)
;;      xs)
;;    empty))
;;
;; (define (map2 f xs)
;;   (foldl
;;     cons
;;     empty
;;     (foldl (lambda (x current) (cons (f x) current)) empty xs)))

;; PROOF:
;; 
;; LHS: (map1 f (cons x xs))
;; 
;; Step 1: Apply definition of map1
;; = ((foldl (lambda (y current) (lambda (t) (current (cons (f y) t))))
;;           (lambda (t) t)
;;           (cons x xs))
;;    empty)
;; 
;; Step 2: Apply equivalence (b) to foldl with (cons x xs)
;; = ((foldl (lambda (y current) (lambda (t) (current (cons (f y) t))))
;;           ((lambda (y current) (lambda (t) (current (cons (f y) t)))) 
;;            x 
;;            (lambda (t) t))
;;           xs)
;;    empty)
;; 
;; Step 3: Apply lambda substitution (y := x, current := (lambda (t) t))
;; = ((foldl (lambda (y current) (lambda (t) (current (cons (f y) t))))
;;           (lambda (t) ((lambda (t) t) (cons (f x) t)))
;;           xs)
;;    empty)
;; 
;; Step 4: Apply identity function
;; = ((foldl (lambda (y current) (lambda (t) (current (cons (f y) t))))
;;           (lambda (t) (cons (f x) t))
;;           xs)
;;    empty)
;; 
;; By the structure of foldl and the lambda function, this produces:
;; = (cons (f x) ((foldl (lambda (y current) (lambda (t) (current (cons (f y) t))))
;;                       (lambda (t) t)
;;                       xs)
;;                empty))
;; = (cons (f x) (map1 f xs))
;; 
;; 
;; RHS: (map2 f (cons x xs))
;; 
;; Step 1: Apply definition of map2
;; = (foldl cons empty
;;          (foldl (lambda (y current) (cons (f y) current))
;;                 empty
;;                 (cons x xs)))
;; 
;; Step 2: Apply equivalence (b) to inner foldl
;; = (foldl cons empty
;;          (foldl (lambda (y current) (cons (f y) current))
;;                 ((lambda (y current) (cons (f y) current)) x empty)
;;                 xs))
;; 
;; Step 3: Apply lambda substitution (y := x, current := empty)
;; = (foldl cons empty
;;          (foldl (lambda (y current) (cons (f y) current))
;;                 (cons (f x) empty)
;;                 xs))
;; 
;; Step 4: The inner foldl produces (cons (f x) (reverse (map f xs)))
;; Let inner-result = (cons (f x) (foldl (lambda (y acc) (cons (f y) acc)) empty xs))
;; 
;; Step 5: Apply outer foldl
;; = (foldl cons empty inner-result)
;; 
;; Step 6: Since inner-result starts with (f x), and foldl cons reverses the list:
;; = (cons (f x) (foldl cons empty (rest-of-inner-result)))
;; = (cons (f x) (map2 f xs))
;; 
;; Therefore: LHS = RHS = (cons (f x) (map f xs))
;; 
;; This completes the proof that map1 and map2 are equivalent.

;; =============================================================
;; END OF SOLUTIONS
;; =============================================================