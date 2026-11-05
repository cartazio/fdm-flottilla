; Author: Carter Schonwald
; Local integer obligations for fixed-order admission. Four negations UNSAT.
; This is not an implementation-refinement proof, transport model, or proof of
; the caller's slot-reclamation assumptions.
(set-logic QF_LIA)
(define-fun mx ((a Int) (b Int)) Int (ite (> a b) a b))
(declare-const arrival Int)
(declare-const query Int)
(declare-const release Int)
(declare-const first Int)
(declare-const slot Int)
(declare-const previous Int)
(declare-const lower Int)

; Normalizing a new availability to max(arrival,release) has the same future
; occupancy as the declared release, for every later observation tick.
(push)
(assert (>= query arrival))
(assert (not (= (> (mx arrival release) query) (> release query))))
(check-sat)
(pop)

; Removing an acquired slot changes no future unavailable-slot count.
(push)
(assert (<= first arrival))
(assert (>= query arrival))
(assert (> first query))
(check-sat)
(pop)

; If a proposed earlier arrival obeys the order and explicit lower bound but
; precedes max(previous,lower,first), every slot is still unavailable there.
(push)
(assert (>= query previous))
(assert (>= query lower))
(assert (< query (mx previous (mx lower first))))
(assert (>= slot first))
(assert (<= slot query))
(check-sat)
(pop)

; For a nonallocating command, max(previous,lower) is the least arrival obeying
; its two lower-bound constraints.
(push)
(assert (>= query previous))
(assert (>= query lower))
(assert (< query (mx previous lower)))
(check-sat)
(pop)
