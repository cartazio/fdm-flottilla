; Author: Carter Schonwald
; Eliminate the intermediate tick x from a bounded-rate sample update.
; Two local real-arithmetic obligations, not Haskell refinement.
(set-logic QF_LRA)
(declare-const A Real)
(declare-const B Real)
(declare-const p Real)
(declare-const q Real)
(declare-const l Real)
(declare-const u Real)
(declare-const x Real)
(declare-const y Real)
(assert (and (<= A B) (<= 0 p) (<= p q) (<= l u)))
(define-fun minimum ((a Real) (b Real)) Real (ite (<= a b) a b))
(define-fun maximum ((a Real) (b Real)) Real (ite (>= a b) a b))
(define-fun feasible ((intermediate Real)) Bool
  (and (<= A intermediate) (<= intermediate B) (<= intermediate u)
       (<= (+ intermediate p) y) (<= y (+ intermediate q)) (<= l y)))
(define-fun projected () Bool
  (and (<= A u) (<= (maximum (+ A p) l) y) (<= y (+ (minimum B u) q))))
; Necessity: every admissible trajectory endpoint is in the projected interval.
(push)
(assert (feasible x))
(assert (not projected))
(check-sat)
(pop)
; Sufficiency: every projected endpoint has a concrete intermediate witness.
(push)
(assert projected)
(assert (not (feasible (maximum A (- y q)))))
(check-sat)
(pop)
