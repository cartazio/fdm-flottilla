; Author: Carter Schonwald
; Four local scheduling obligations, not a Haskell refinement proof.
(set-logic QF_LRA)
(define-fun mx ((a Real) (b Real)) Real (ite (> a b) a b))
(declare-const previous Real)
(declare-const previousLower Real)
(declare-const previousUpper Real)
(declare-const send Real)
(declare-const delay Real)
(declare-const dmin Real)
(declare-const dmax Real)
(declare-const release Real)
(declare-const releaseUpper Real)
(declare-const nextArrival Real)
(assert (<= previousLower previous))
(assert (<= previous previousUpper))
(assert (and (<= 0 dmin) (<= dmin delay) (<= delay dmax)))

; Separated-arrival lower send constraint enforces order for every delay.
(push)
(assert (>= send (- previousUpper dmin)))
(assert (< (+ send delay) previous))
(check-sat)
(pop)

; FIFO lower send constraint ensures a nonempty possible next-arrival interval.
; The effective lower endpoint also includes the preceding earliest arrival.
(push)
(assert (>= send (- previousLower dmax)))
(assert (> (mx previousLower (+ send dmin)) (+ send dmax)))
(check-sat)
(pop)

; A reserved latest release covers the actual max(arrival,retention) release.
; A next acquisition after the reservation therefore cannot overlap that use.
(push)
(assert (<= release releaseUpper))
(assert (>= nextArrival (mx previousUpper releaseUpper)))
(assert (> (mx previous release) nextArrival))
(check-sat)
(pop)

; FIFO can discharge a slot constraint through a preceding arrival lower bound.
(push)
(assert (>= previousLower releaseUpper))
(assert (>= nextArrival previous))
(assert (< nextArrival releaseUpper))
(check-sat)
(pop)
