; Author: Carter Schonwald
; Three local real-arithmetic obligations. No implementation-refinement claim.
(set-logic QF_NRA)
(declare-const r Real)
(declare-const b Real)
(declare-const lo Real)
(declare-const hi Real)
(declare-const send Real)
(declare-const delay Real)
(declare-const dl Real)
(declare-const dh Real)
(assert (> r 0))
(assert (<= lo hi))
(assert (and (<= 0 dl) (<= dl delay) (<= delay dh)))

; Closed target: the inverted worst-delay bounds imply containment.
(push)
(assert (>= send (- (/ (- lo b) r) dl)))
(assert (<= send (- (/ (- hi b) r) dh)))
(assert (or (< (+ b (* r (+ send delay))) lo)
            (> (+ b (* r (+ send delay))) hi)))
(check-sat)
(pop)

; Open upper target: the latest send is likewise excluded.
(push)
(assert (>= send (- (/ (- lo b) r) dl)))
(assert (< send (- (/ (- hi b) r) dh)))
(assert (or (< (+ b (* r (+ send delay))) lo)
            (>= (+ b (* r (+ send delay))) hi)))
(check-sat)
(pop)

; Along each convex segment of positive-rate clocks, the inverse target time
; stays between the endpoint inverse times. This justifies vertex extrema;
; applying it to a polygon is a mathematical argument, not encoded here.
(declare-const r0 Real)
(declare-const r1 Real)
(declare-const b0 Real)
(declare-const b1 Real)
(declare-const weight Real)
(declare-const target Real)
(assert (and (> r0 0) (> r1 0) (<= 0 weight) (<= weight 1)))
(define-fun t0 () Real (/ (- target b0) r0))
(define-fun t1 () Real (/ (- target b1) r1))
(define-fun tw () Real
    (/ (- target (+ (* (- 1 weight) b0) (* weight b1)))
       (+ (* (- 1 weight) r0) (* weight r1))))
(assert (or (and (< tw t0) (< tw t1)) (and (> tw t0) (> tw t1))))
(check-sat)
