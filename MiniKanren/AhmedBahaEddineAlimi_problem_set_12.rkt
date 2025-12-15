#lang racket
(require minikanren minikanren/matche)
;; ============================================================================
;; Ahmed Baha Eddine Alimi
;; SD - 01
;; ============================================================================

;; ============================================================================
;; Helpers:
;; ============================================================================

(define (build-num n)
  (let loop ([k n] [acc '()])
    (if (<= k 0)
        acc
        (loop (- k 2) (cons 1 acc)))))

(defrel (appendo xs ys out)
  (conde
    [(== '() xs) (== ys out)]
    [(fresh (h t r)
       (== `(,h . ,t) xs)
       (== `(,h . ,r) out)
       (appendo t ys r))]))

(defrel (prefixo pre lst)
  (conde
    [(== '() pre)]
    [(fresh (x xs y ys)
       (== `(,x . ,xs) pre)
       (== `(,y . ,ys) lst)
       (== x y)
       (prefixo xs ys))]))

(defrel (positiono* pos lst suffix first?)
  (conde
    [(== '() pos)
     (conde
       [(== #t first?)
        (fresh (x xs)
          (== `(,x . ,xs) lst)
          (== xs suffix))]
       [(== #f first?)
        (== lst suffix)])]
    [(fresh (p*)
       (== `(1 . ,p*) pos)
       (conde
         [(== #t first?)
          (fresh (x xs)
            (== `(,x . ,xs) lst)
            (positiono* p* xs suffix #f))]
         [(== #f first?)
          (fresh (x y xs)
            (== `(,x ,y . ,xs) lst)
            (positiono* p* xs suffix #f))]))]))

(defrel (positiono pos lst suffix)
  (positiono* pos lst suffix #t))

(defrel (strip-prefixo pre lst rest)
  (appendo pre rest lst))

;; ============================================================================
;; (a) subseqo
;; ============================================================================

(defrel (subseqo xs ys)
  (conde
    [(== '() xs)]
    [(fresh (x xs* y ys*)
       (== `(,x . ,xs*) xs)
       (== `(,y . ,ys*) ys)
       (conde
         [(== x y) (subseqo xs* ys*)]
         [(subseqo xs ys*)]))]))

;; ============================================================================
;; (b) searcho
;; ============================================================================

(defrel (searcho needle haystack position)
  (fresh (suffix)
    (=/= position '())      
    (positiono position haystack suffix)
    (prefixo needle suffix)))

;; ============================================================================
;; (c) replaceo
;; ============================================================================

(defrel (replaceo old new old-whole new-whole)
  (conde
    [(== '() old-whole) (== '() new-whole)]
    [(fresh (h t new-tail)
       (== `(,h . ,t) old-whole)
       (== `(,h . ,new-tail) new-whole)
       (replaceo old new t new-tail))]
    [(fresh (rest-old rest-new)
       (strip-prefixo old old-whole rest-old)
       (appendo new rest-new new-whole)
       (replaceo old new rest-old rest-new))]))

;; ============================================================================
;; (d) not-prefixo
;; ============================================================================

(defrel (not-prefixo pre lst)
  (conde
    [(fresh (x xs)
       (== `(,x . ,xs) pre)
       (== '() lst))]
    [(fresh (x xs y ys)
       (== `(,x . ,xs) pre)
       (== `(,y . ,ys) lst)
       (=/= x y))]
    [(fresh (x xs y ys)
       (== `(,x . ,xs) pre)
       (== `(,y . ,ys) lst)
       (== x y)
       (not-prefixo xs ys))]))

;; ============================================================================
;; (e) not-sublisto
;; ============================================================================

(defrel (not-sublisto sub lst)
  (conde
    [(fresh (x xs)
       (== `(,x . ,xs) sub)
       (== '() lst))]
    [(fresh (y ys)
       (== `(,y . ,ys) lst)
       (not-prefixo sub lst)
       (not-sublisto sub ys))]))

;; ============================================================================
;; (f) replace-allo
;; ============================================================================

(defrel (replace-allo old new old-whole new-whole)
  (replaceo old new old-whole new-whole)
  (not-sublisto old new-whole))
