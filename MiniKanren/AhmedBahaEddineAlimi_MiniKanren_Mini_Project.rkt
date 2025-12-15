#lang racket
(require minikanren minikanren/matche)
(require minikanren/numbers)

;; ============================================================================
;; Ahmed Baha Eddine Alimi
;; MiniKanren Mini Project - Programming Paradagims
;; SD-01
;; ============================================================================

;; ============================================================================
;; Helper Relations
;; ============================================================================

(defrel (membero x ls)
  (fresh (head tail)
    (== ls `(,head . ,tail))
    (conde
      [(== x head)]
      [(membero x tail)])))

(defrel (not-membero x ls)
  (conde
    [(== ls '())]
    [(fresh (head tail)
       (== ls `(,head . ,tail))
       (=/= x head)
       (not-membero x tail))]))

(defrel (appendo xs ys out)
  (conde
    [(== '() xs) (== ys out)]
    [(fresh (h t r)
       (== `(,h . ,t) xs)
       (== `(,h . ,r) out)
       (appendo t ys r))]))

;; ============================================================================
;; Section 3.1: Contexts
;; ============================================================================

;; Exercise 3.1.1 - context-lookupo
(defrel (context-lookupo context var type)
  (fresh (rest)
    (conde
      [(== context `((,var . ,type) . ,rest))]
      [(fresh (other-var other-type)
         (== context `((,other-var . ,other-type) . ,rest))
         (=/= var other-var)
         (context-lookupo rest var type))])))

;; Exercise 3.1.2 - context-varso
(defrel (context-varso context vars)
  (conde
    [(== context '()) (== vars '())]
    [(fresh (var type rest-context rest-vars)
       (== context `((,var . ,type) . ,rest-context))
       (== vars `(,var . ,rest-vars))
       (context-varso rest-context rest-vars))]))

;; ============================================================================
;; Section 3.2: Untyped Expressions
;; ============================================================================

;; Exercise 3.2.1 - untyped-expro
(defrel (untyped-expro vars expr)
  (conde
    [(symbolo expr)
     (membero expr vars)]
    [(numbero expr)
     (membero expr vars)]
    [(fresh (e1 e2)
       (== expr `(,e1 + ,e2))
       (untyped-expro vars e1)
       (untyped-expro vars e2))]
    [(fresh (e1 e2)
       (== expr `(,e1 * ,e2))
       (untyped-expro vars e1)
       (untyped-expro vars e2))]
    [(fresh (f x)
       (== expr `(,f ,x))
       (untyped-expro vars f)
       (untyped-expro vars x))]
    [(fresh (e1 e2 e3)
       (== expr `(if ,e1 then ,e2 else ,e3))
       (untyped-expro vars e1)
       (untyped-expro vars e2)
       (untyped-expro vars e3))]))

;; Exercise 3.2.2 - bounded-untyped-expro
(defrel (bounded-untyped-expro max-depth vars expr)
  (conde
    ;; Base cases: variables (require depth >= 1)
    [(symbolo expr)
     (membero expr vars)
     (fresh (prev)
       (pluso prev (build-num 1) max-depth))]
    ;; Base cases: numbers (require depth >= 1)
    [(numbero expr)
     (membero expr vars)
     (fresh (prev)
       (pluso prev (build-num 1) max-depth))]
    ;; Recursive cases
    [(fresh (prev-depth e1 e2)
       (pluso prev-depth (build-num 1) max-depth)
       (== expr `(,e1 + ,e2))
       (bounded-untyped-expro prev-depth vars e1)
       (bounded-untyped-expro prev-depth vars e2))]
    [(fresh (prev-depth e1 e2)
       (pluso prev-depth (build-num 1) max-depth)
       (== expr `(,e1 * ,e2))
       (bounded-untyped-expro prev-depth vars e1)
       (bounded-untyped-expro prev-depth vars e2))]
    [(fresh (prev-depth f x)
       (pluso prev-depth (build-num 1) max-depth)
       (== expr `(,f ,x))
       (bounded-untyped-expro prev-depth vars f)
       (bounded-untyped-expro prev-depth vars x))]
    [(fresh (prev-depth e1 e2 e3)
       (pluso prev-depth (build-num 1) max-depth)
       (== expr `(if ,e1 then ,e2 else ,e3))
       (bounded-untyped-expro prev-depth vars e1)
       (bounded-untyped-expro prev-depth vars e2)
       (bounded-untyped-expro prev-depth vars e3))]))


;; ============================================================================
;; Section 3.3: Type Checking with Simple Types
;; ============================================================================

;; Exercise 3.3.1 - typed-expro
(defrel (typed-expro context expr type)
  (conde
    [(symbolo expr)
     (context-lookupo context expr type)]
    [(numbero expr)
     (context-lookupo context expr type)]
    [(fresh (e1 e2)
       (== expr `(,e1 + ,e2))
       (== type 'Int)
       (typed-expro context e1 'Int)
       (typed-expro context e2 'Int))]
    [(fresh (e1 e2)
       (== expr `(,e1 * ,e2))
       (== type 'Int)
       (typed-expro context e1 'Int)
       (typed-expro context e2 'Int))]
    [(fresh (f x arg-type)
       (== expr `(,f ,x))
       (typed-expro context f `(,arg-type -> ,type))
       (typed-expro context x arg-type))]
    [(fresh (e1 e2 e3)
       (== expr `(if ,e1 then ,e2 else ,e3))
       (typed-expro context e1 'Bool)
       (typed-expro context e2 type)
       (typed-expro context e3 type))]))

;; ============================================================================
;; Section 3.4: Lists as Sets
;; ============================================================================

;; Exercise 3.4.1 - remove-firsto
(defrel (remove-firsto x before after)
  (conde
    [(== before '()) (== after '())]
    [(fresh (tail)
       (== before `(,x . ,tail))
       (== after tail))]
    [(fresh (head rest-before rest-after)
       (== before `(,head . ,rest-before))
       (== after `(,head . ,rest-after))
       (=/= x head)
       (remove-firsto x rest-before rest-after))]))

;; Exercise 3.4.2 - removeo
(defrel (removeo x before after)
  (conde
    [(== before '()) (== after '())]
    [(fresh (tail)
       (== before `(,x . ,tail))
       (removeo x tail after))]
    [(fresh (head tail new-tail)
       (== before `(,head . ,tail))
       (== after `(,head . ,new-tail))
       (=/= x head)
       (removeo x tail new-tail))]))

;; Exercise 3.4.3 - remove-duplicateso
(defrel (remove-duplicateso before after)
  (conde
    [(== before '()) (== after '())]
    [(fresh (head tail cleaned-tail rest-result)
       (== before `(,head . ,tail))
       (removeo head tail cleaned-tail)
       (remove-duplicateso cleaned-tail rest-result)
       (== after `(,head . ,rest-result)))]))

;; Exercise 3.4.4 - uniono
(defrel (uniono xs ys xys)
  (fresh (combined)
    (appendo xs ys combined)
    (remove-duplicateso combined xys)))

;; Exercise 3.4.5 - same-lengtho
(defrel (same-lengtho xs ys)
  (conde
    [(== xs '()) (== ys '())]
    [(fresh (x-head x-tail y-head y-tail)
       (== xs `(,x-head . ,x-tail))
       (== ys `(,y-head . ,y-tail))
       (same-lengtho x-tail y-tail))]))

;; Exercise 3.4.6 - equiv-seto
(defrel (equiv-seto xs ys)
  (conde
    [(== xs '()) (== ys '())]
    [(fresh (head rest-xs rest-ys)
       (== xs `(,head . ,rest-xs))
       (same-lengtho xs ys)
       (membero head ys)
       (remove-firsto head ys rest-ys)
       (equiv-seto rest-xs rest-ys))]))


;; ============================================================================
;; Section 3.5: More Program Synthesis with Simple Types
;; ============================================================================

;; Helper: collect-varso
(defrel (collect-varso expr vars)
  (conde
    [(symbolo expr)
     (== vars `(,expr))]
    [(numbero expr)
     (== vars `(,expr))]
    [(fresh (e1 e2 vars1 vars2)
       (== expr `(,e1 + ,e2))
       (collect-varso e1 vars1)
       (collect-varso e2 vars2)
       (appendo vars1 vars2 vars))]
    [(fresh (e1 e2 vars1 vars2)
       (== expr `(,e1 * ,e2))
       (collect-varso e1 vars1)
       (collect-varso e2 vars2)
       (appendo vars1 vars2 vars))]
    [(fresh (f x vars1 vars2)
       (== expr `(,f ,x))
       (collect-varso f vars1)
       (collect-varso x vars2)
       (appendo vars1 vars2 vars))]
    [(fresh (e1 e2 e3 vars1 vars2 vars3 vars12)
       (== expr `(if ,e1 then ,e2 else ,e3))
       (collect-varso e1 vars1)
       (collect-varso e2 vars2)
       (collect-varso e3 vars3)
       (appendo vars1 vars2 vars12)
       (appendo vars12 vars3 vars))]))

;; Exercise 3.5.1 - free-varso
(defrel (free-varso expr vars)
  (fresh (all-vars)
    (collect-varso expr all-vars)
    (remove-duplicateso all-vars vars)))

;; Exercise 3.5.2 - no-unused-typed-expro
(defrel (no-unused-typed-expro context expr type)
  (fresh (context-vars free-vars)
    (typed-expro context expr type)
    (context-varso context context-vars)
    (free-varso expr free-vars)
    (equiv-seto context-vars free-vars)))
