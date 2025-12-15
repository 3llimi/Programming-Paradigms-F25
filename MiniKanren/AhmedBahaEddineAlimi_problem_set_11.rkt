#lang racket
(require minikanren minikanren/matche)

;; ============================================================================
;; KNOWLEDGE BASE
;; ============================================================================

(defrel (studento name group)
  (matche (cons name group)
    [(alisa . 2)]
    [(bob . 1)]
    [(chloe . 2)]
    [(denise . 1)]
    [(edward . 2)]))

(defrel (friendo name1 name2)
  (matche (cons name1 name2)
    [(alisa . bob)]
    [(alisa . denise)]
    [(bob . chloe)]
    [(bob . edward)]
    [(chloe . denise)]
    [(denise . edward)]))

(defrel (parento parent-name child-name)
  (matche (cons parent-name child-name)
    [(marjorie . bart)]
    [(marjorie . lisa)]
    [(marjorie . maggie)]
    [(homer . bart)]
    [(homer . lisa)]
    [(homer . maggie)]
    [(abraham . homer)]
    [(mona . homer)]
    [(jacqueline . marjorie)]
    [(jacqueline . patty)]
    [(jacqueline . selma)]
    [(clancy . marjorie)]
    [(clancy . patty)]
    [(clancy . selma)]
    [(selma . ling)]))

(defrel (unaryo n)
  (conde
    [(== 'z n)]
    [(fresh (m)
       (== `(s ,m) n)
       (unaryo m))]))

;; ============================================================================
;; PROBLEM 1: groupmateso
;; Two students are groupmates if they share the same group number
;; ============================================================================

(defrel (groupmateso name1 name2)
  (fresh (g)
    (studento name1 g)
    (studento name2 g)))

;; ============================================================================
;; PROBLEM 2: relativeo
;; Two people are relatives if they share a common ancestor
;; ============================================================================

(defrel (ancestoro a d)
  (conde
    [(parento a d)]
    [(fresh (c)
       (parento c d)
       (ancestoro a c))]))

(defrel (relativeo p1 p2)
  (fresh (a)
    (ancestoro a p1)
    (ancestoro a p2)))

;; ============================================================================
;; PROBLEM 3a: doubleo
;; Relation where n2 = 2 * n1 in unary arithmetic
;; ============================================================================

(defrel (doubleo n1 n2)
  (conde
    [(== 'z n1) (== 'z n2)]
    [(fresh (m1 m2)
       (== `(s ,m1) n1)
       (== `(s (s ,m2)) n2)
       (doubleo m1 m2))]))

;; ============================================================================
;; PROBLEM 3b: leqo
;; Less-than-or-equal relation: n1 ≤ n2
;; ============================================================================

(defrel (leqo n1 n2)
  (conde
    [(== 'z n1)]
    [(fresh (m1 m2)
       (== `(s ,m1) n1)
       (== `(s ,m2) n2)
       (leqo m1 m2))]))

;; ============================================================================
;; PROBLEM 3c: addo and multo
;; Addition: n3 = n1 + n2
;; Multiplication: n3 = n1 * n2
;; ============================================================================

(defrel (addo n1 n2 n3)
  (conde
    [(== 'z n1) (== n2 n3)]
    [(fresh (m1 m3)
       (== `(s ,m1) n1)
       (== `(s ,m3) n3)
       (addo m1 n2 m3))]))

(defrel (multo n1 n2 n3)
  (conde
    [(== 'z n1) (== 'z n3)]
    [(fresh (m1 m3)
       (== `(s ,m1) n1)
       (multo m1 n2 m3)
       (addo n2 m3 n3))]))

;; ============================================================================
;; PROBLEM 3d: power-of-2o
;; Power of 2 relation: m = 2^n in unary arithmetic
;; ============================================================================

(defrel (power-of-2o n m)
  (conde
    [(== 'z n) (== '(s z) m)]
    [(fresh (n1 m1)
       (== `(s ,n1) n)
       (doubleo m1 m)          
       (leqo m1 m)              
       (power-of-2o n1 m1))]))

