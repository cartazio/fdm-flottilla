; Author: Carter Schonwald
; Once every fixed lower send bound is past, an earliest contiguous replay
; starts each frame no later than a paced replay with the same service prefix.
; Per-frame implication; not a proof of live timing assumptions or Haskell code.
(set-logic QF_LRA)
(declare-const now Real)
(declare-const offset Real)
(declare-const paced Real)
(declare-const lo Real)
(declare-const hi Real)
(declare-const open Bool)
(define-fun allowed ((time Real)) Bool
  (and (<= lo time) (ite open (< time hi) (<= time hi))))
(assert (and (<= 0 offset) (<= lo now) (<= (+ now offset) paced) (allowed paced)))
(assert (not (allowed (+ now offset))))
(check-sat)
