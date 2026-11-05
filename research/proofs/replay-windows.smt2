; Author: Carter Schonwald
; Local real-time interval and greedy-prefix obligations. Not Haskell refinement,
; a proof of the caller's windows, or a proof of a live retry protocol.
(set-logic QF_LRA)
(define-fun member ((t Real) (lo Real) (hi Real) (open Bool)) Bool
  (and (<= lo t) (ite open (< t hi) (<= t hi))))
(declare-const start Real)
(declare-const offset Real)
(declare-const lo Real)
(declare-const hi Real)
(declare-const open Bool)
(push)
; A frame-start window pulls back to the burst start by subtracting its offset.
(assert (distinct (member (+ start offset) lo hi open)
                  (member start (- lo offset) (- hi offset) open)))
(check-sat)
(pop)

(declare-const alo Real)
(declare-const ahi Real)
(declare-const aopen Bool)
(declare-const blo Real)
(declare-const bhi Real)
(declare-const bopen Bool)
(define-fun lower () Real (ite (> alo blo) alo blo))
(define-fun upper () Real (ite (< ahi bhi) ahi bhi))
(define-fun upperOpen () Bool
  (ite (< ahi bhi) aopen (ite (< bhi ahi) bopen (or aopen bopen))))
(push)
(assert (distinct (and (member start alo ahi aopen) (member start blo bhi bopen))
                  (member start lower upper upperOpen)))
(check-sat)
(pop)

(declare-const ready Real)
(declare-const other Real)
(declare-const service Real)
(define-fun earliest () Real (ite (> ready lo) ready lo))
(push)
; Inductive greedy step: if any start respects availability and this window,
; the earliest choice also does and finishes no later under the same service.
(assert (and (<= 0 service) (<= ready other) (member other lo hi open)))
(assert (not (and (member earliest lo hi open) (<= ready earliest)
                  (<= (+ earliest service) (+ other service)))))
(check-sat)
(pop)
