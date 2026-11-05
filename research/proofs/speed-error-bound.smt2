; Author: Carter Schonwald
; p,q,U are nonnegative speeds, with U a positive upper speed limit.
; Prove |p-q| <= U*|p^2-q^2|/(p^2+q^2) for p^2+q^2>0.
; Symmetry permits p>=q. Cross multiplication removes the positive denominator.
; The p=q=0 case is handled separately by the numerical probe.
(set-logic QF_NRA)
(declare-const p Real)
(declare-const q Real)
(declare-const U Real)
(assert (and (> U 0) (>= p q) (>= q 0) (<= p U) (> (+ (* p p) (* q q)) 0)))
(assert (> (* (- p q) (+ (* p p) (* q q)))
           (* U (- (* p p) (* q q)))))
(check-sat)
