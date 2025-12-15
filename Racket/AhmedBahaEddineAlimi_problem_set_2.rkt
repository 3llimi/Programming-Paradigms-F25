#lang racket
;; Ahmed Baha Eddine Alimi Problem Set 2

;; =============================================================
;; Problem Set 2 - Solutions
;; =============================================================

;; -------------------------------------------------------------
;; Problem 1: Recursive List Functions
;; -------------------------------------------------------------

;; (a) Count occurrences of an element in a list
(define (count-occurrences x lst)
  (define (helper lst acc)
    (cond [(empty? lst) acc]
          [(equal? (first lst) x) (helper (rest lst) (+ acc 1))]
          [else (helper (rest lst) acc)]))
  (helper lst 0))

;; Example: (count-occurrences 'l '(h e l l o w o r l d)) ; ==> 3


;; (b) Split a list by a given separator element (ignoring empties)
(define (split-by sep lst)
  (define (helper lst current acc)
    (cond [(empty? lst)
           (if (empty? current)
               (reverse acc) ; don’t add empty at the end
               (reverse (cons (reverse current) acc)))]
          [(equal? (first lst) sep)
           (if (empty? current)
               (helper (rest lst) '() acc) ; skip empty
               (helper (rest lst) '() (cons (reverse current) acc)))]
          [else
           (helper (rest lst) (cons (first lst) current) acc)]))
  (helper lst '() '()))

;; Example:(split-by 'o '(h e l l o w o r l d)); ==> '((h e l l) (w) (r l d))


;; (c) Construct a list from many lists by adding a separator
(define (separate-by sep lsts)
  (define (helper lsts)
    (cond [(empty? lsts) '()]                                ; no sublists
          [(empty? (rest lsts)) (first lsts)]                 ; last sublist → return it
          [else (append (first lsts) (list sep) (helper (rest lsts)))])) ; join with sep
  (helper lsts))

;; Example runs:(separate-by 'o '((h e l l) (w) (r l d))); ==> '(h e l l o w o r l d)   




;; (d) Convert a hexadecimal string into decimal
(define (hex-digit->num d)
  (cond [(equal? d '0) 0] [(equal? d '1) 1] [(equal? d '2) 2]
        [(equal? d '3) 3] [(equal? d '4) 4] [(equal? d '5) 5]
        [(equal? d '6) 6] [(equal? d '7) 7] [(equal? d '8) 8]
        [(equal? d '9) 9] [(equal? d 'A) 10] [(equal? d 'B) 11]
        [(equal? d 'C) 12] [(equal? d 'D) 13] [(equal? d 'E) 14]
        [(equal? d 'F) 15]))

(define (hex-to-decimal lst)
  (define (helper lst acc)
    (if (empty? lst)
        acc
        (helper (rest lst) (+ (* acc 16) (hex-digit->num (first lst))))))
  (helper lst 0))

;; Example: (hex-to-decimal '(F F 0 5)) ; ==> 65285


;; (e) Return the second-to-last symbol in a list
(define (second-to-last lst)
  (cond [(empty? (rest (rest lst))) (first lst)]
        [else (second-to-last (rest lst))]))

;; Example: (second-to-last '(s y m b o l)) ; ==> 'o


;; -------------------------------------------------------------
;; Problem 2: Chunks and Concat
;; -------------------------------------------------------------

;; (a) Split an input list into chunks of given size
(define (chunks n lst)
  (define (take n lst)
    (if (or (zero? n) (empty? lst))
        '()
        (cons (first lst) (take (- n 1) (rest lst)))))
  
  (define (drop n lst)
    (if (or (zero? n) (empty? lst))
        lst
        (drop (- n 1) (rest lst))))
  
  (if (empty? lst)
      '()
      (cons (take n lst) (chunks n (drop n lst)))))

;; Example: (chunks 3 '(a b c d e f g)) ; ==> '((a b c) (d e f) (g))


;; (b) Concatenate a list of lists into a single list
(define (concat lsts)
  (if (empty? lsts)
      '()
      (append (first lsts) (concat (rest lsts)))))

;; Example: (concat '((a b c) (d e f) (g))) ; ==> '(a b c d e f g)


;; (c) Theoretical explanation: Proof that (concat (chunks n lst)) = lst
;; ------------------------------------------------------------------

;; Case 1: lst = empty
;; Step-by-step evaluation:
;;   (concat (chunks n empty))
;; = (concat '())                    ; by definition of chunks with empty list
;; = '()                             ; by definition of concat with empty list
;; = empty                           ; which equals lst
;; =>Property holds for empty lists

;; Case 2: lst = (append xs ys) where (length xs) = n
;; Step-by-step evaluation:
;;   (concat (chunks n (append xs ys)))
;; = (concat (cons (take n (append xs ys)) (chunks n (drop n (append xs ys)))))
;; = (concat (cons xs (chunks n (drop n (append xs ys)))))  ; since (length xs) = n
;; = (concat (cons xs (chunks n ys)))                       ; since drop n removes exactly xs
;; = (append xs (concat (chunks n ys)))                     ; by definition of concat
;; = (append xs ys)                                         ; by inductive hypothesis on ys
;; = lst                                                    ; which is what we wanted
;; =>Property holds by induction

;; Case 3: (length lst) < n
;; Step-by-step evaluation:
;;   (concat (chunks n lst))
;; = (concat (cons (take n lst) (chunks n (drop n lst))))   ; by definition of chunks
;; = (concat (cons lst (chunks n empty)))                   ; since take n lst = lst when (length lst) < n
;; = (concat (cons lst '()))                                ; since chunks n empty = '()
;; = (append lst (concat '()))                              ; by definition of concat
;; = (append lst '())                                       ; since concat '() = '()
;; = lst                                                    ; by definition of append
;; => Property holds for short lists

;; Conclusion: By cases 1, 2, and 3, (concat (chunks n lst)) = lst for all n and lst


;; -------------------------------------------------------------
;; Problem 3:
;; -------------------------------------------------------------

;; Check if (= (split-by s (separate-by s lst)) lst) always holds

;; Theoretical explanation:
;; -------------------------------------------------------------
;; No, This is NOT always true and does not always hold.
;;
;; Counterexample:
;; Let s = 'x and lst = '(() (a))

;; Step-by-step evaluation:
;;   (separate-by 'x '(() (a)))
;; = (helper '(() (a)))
;; = (append '() (list 'x) (helper '((a))))     ; first sublist is empty
;; = (append '() '(x) (first '((a))))           ; last sublist case
;; = (append '() '(x) '(a))                     ; simplify
;; = '(x a)                                     ; final result

;; Now apply split-by:
;;   (split-by 'x '(x a))
;; = (helper '(x a) '() '())
;; = (helper '(a) '() '())                      ; skip separator 'x, current stays empty
;; = (helper '() '(a) '())                      ; add 'a to current
;; = (reverse (cons (reverse '(a)) '()))        ; end of list, current is non-empty
;; = (reverse (cons '(a) '()))
;; = (reverse '((a)))
;; = '((a))

;; Comparison:
;; Original lst = '(() (a))
;; Result = '((a))
;; These are NOT equal!

;; The problem: The empty sublist '() in the original list gets lost because:
;; 1. separate-by skips over empty sublists (they contribute nothing to the result)
;; 2. split-by cannot reconstruct information that was never there

