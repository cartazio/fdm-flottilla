; Author: Carter Schonwald
; Local exact-real lemmas for induction over a finite path. These check the
; sweep algebra, not the Haskell implementation or any floating-point behavior.
(set-logic QF_LRA)
(declare-const c Real)
(declare-const b Real)
(declare-const x Real)
(declare-const r Real)
(declare-const z Real)
(declare-const zx Real)
(define-fun mn ((u Real) (v Real)) Real (ite (< u v) u v))
; Backward step: any feasible competitor lies below the local upper envelope.
(push)
(assert (and (>= c 0) (>= b 0) (>= r 0) (>= z 0) (<= z c) (<= z (+ r b))))
(assert (not (and (>= (mn c (+ r b)) 0) (<= z (mn c (+ r b))))))
(check-sat)
(pop)
; Forward step preserves the backward inequality while adding the forward one.
(push)
(assert (and (>= x 0) (>= r 0) (>= b 0) (<= x (+ r b))))
(define-fun y () Real (mn r (+ x b)))
(assert (not (and (>= y 0) (<= y r) (<= (- y x) b) (<= (- x y) b))))
(check-sat)
(pop)
; Dominance propagates forward: every feasible competitor remains below us.
(push)
(assert (and (>= b 0) (<= zx x) (<= z r) (<= z (+ zx b))))
(assert (not (<= z (mn r (+ x b)))))
(check-sat)
(pop)
; Already feasible edges are unchanged by either directional clipping.
(push)
(assert (and (>= b 0) (<= x (+ r b)) (<= r (+ x b))))
(assert (not (and (= (mn x (+ r b)) x) (= (mn r (+ x b)) r))))
(check-sat)
(pop)
