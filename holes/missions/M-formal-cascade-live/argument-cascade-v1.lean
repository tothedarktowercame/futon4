import DarkTower.AIF.Construction

/-!
# The formal Cascade Live argument

Six design decisions from `M-formal-cascade-live.md` fitted to the double-square
cascade of `DarkTower.AIF.Construction`.  The theorem at the foot of the file
checks the construction conditions; it does not claim that this is the only
possible cascade or fix an order in which the patterns must be applied.
-/

namespace FormalCascadeLiveArgument

open DarkTower.AIF

inductive Particular where
  | usefulRecords | identityDrift | missingJoins
  | changingClaims | writableLabels
  | visibleBenefit | noBlockingEvidence
  | affectedChallenge | voiceCannotBeManufactured
  | independentCadence | documentationIsNotUse
  | fastExecution | executionIsNotCapability
  | correspondenceRegistry | evidenceBoundary | advisoryComparison
  | attributableAccounts | componentObservations | capabilityRoute
  deriving DecidableEq, Fintype, Repr

inductive Decision where
  | registry | ledger | advisory | contestation | observation | capability
  deriving DecidableEq, Fintype, Repr

private def fitted
    (i h b t : Particular) : DoubleSquare Particular where
  ifHolds := {i}
  howeverHolds := {h}
  becauseHolds := {b}
  thenYields := {t}
  spoiledBy := ∅
  inEffect := 1
  inEffect_nonneg := zero_le_one
  inEffect_le_one := le_rfl

def square : Decision → DoubleSquare Particular
  | .registry => fitted .usefulRecords .identityDrift .missingJoins
      .correspondenceRegistry
  | .ledger => fitted .changingClaims .writableLabels .correspondenceRegistry
      .evidenceBoundary
  | .advisory => fitted .visibleBenefit .noBlockingEvidence .evidenceBoundary
      .advisoryComparison
  | .contestation => fitted .affectedChallenge .voiceCannotBeManufactured
      .evidenceBoundary .attributableAccounts
  | .observation => fitted .independentCadence .documentationIsNotUse
      .evidenceBoundary .componentObservations
  | .capability => fitted .fastExecution .executionIsNotCapability
      .componentObservations .capabilityRoute

def situation : Finset Particular :=
  {.usefulRecords, .identityDrift, .missingJoins,
   .changingClaims, .writableLabels,
   .visibleBenefit, .noBlockingEvidence,
   .affectedChallenge, .voiceCannotBeManufactured,
   .independentCadence, .documentationIsNotUse,
   .fastExecution, .executionIsNotCapability}

def decisions : Finset Decision := Finset.univ

private def rank : Decision → Nat
  | .registry => 0
  | .ledger => 1
  | .advisory | .contestation | .observation => 2
  | .capability => 3

private theorem edge_increases (a b : Decision)
    (h : cascadeOrder square decisions a b) : rank a < rank b := by
  rw [cascadeOrder_iff_meets square decisions (Finset.mem_univ _)
    (Finset.mem_univ _)] at h
  rcases h with ⟨c, h⟩
  cases a <;> cases b <;> cases c <;>
    simp_all [Meets, square, fitted, DoubleSquare.corner, rank]

private theorem linked_symm {a b : Decision} :
    Linked square decisions a b → Linked square decisions b a := by
  rintro ⟨_, _, c, h⟩
  exact ⟨Finset.mem_univ _, Finset.mem_univ _, c, h.symm⟩

private theorem linked_registry_ledger :
    Linked square decisions .registry .ledger := by
  refine ⟨Finset.mem_univ _, Finset.mem_univ _, .because, Or.inl ?_⟩
  simp [Meets, square, fitted, DoubleSquare.corner]

private theorem linked_ledger_advisory :
    Linked square decisions .ledger .advisory := by
  refine ⟨Finset.mem_univ _, Finset.mem_univ _, .because, Or.inl ?_⟩
  simp [Meets, square, fitted, DoubleSquare.corner]

private theorem linked_ledger_contestation :
    Linked square decisions .ledger .contestation := by
  refine ⟨Finset.mem_univ _, Finset.mem_univ _, .because, Or.inl ?_⟩
  simp [Meets, square, fitted, DoubleSquare.corner]

private theorem linked_ledger_observation :
    Linked square decisions .ledger .observation := by
  refine ⟨Finset.mem_univ _, Finset.mem_univ _, .because, Or.inl ?_⟩
  simp [Meets, square, fitted, DoubleSquare.corner]

private theorem linked_observation_capability :
    Linked square decisions .observation .capability := by
  refine ⟨Finset.mem_univ _, Finset.mem_univ _, .because, Or.inl ?_⟩
  simp [Meets, square, fitted, DoubleSquare.corner]

set_option maxHeartbeats 1000000 in
theorem argument_is_cascade : IsCascade square situation decisions where
  oneMaker := by
    intro a _ b _ hab
    cases a <;> cases b <;> simp_all [square, fitted]
  acyclic := acyclic_of_increasing_rank _ rank edge_increases
  supplied := by
    have regLedger : Particular.correspondenceRegistry ∈
        (decisions.erase .ledger).biUnion fun j => (square j).thenYields := by
      apply Finset.mem_biUnion.mpr
      refine ⟨.registry, ?_, ?_⟩ <;> simp [decisions, square, fitted]
    have evAdvisory : Particular.evidenceBoundary ∈
        (decisions.erase .advisory).biUnion fun j => (square j).thenYields := by
      apply Finset.mem_biUnion.mpr
      refine ⟨.ledger, ?_, ?_⟩ <;> simp [decisions, square, fitted]
    have evContestation : Particular.evidenceBoundary ∈
        (decisions.erase .contestation).biUnion fun j => (square j).thenYields := by
      apply Finset.mem_biUnion.mpr
      refine ⟨.ledger, ?_, ?_⟩ <;> simp [decisions, square, fitted]
    have evObservation : Particular.evidenceBoundary ∈
        (decisions.erase .observation).biUnion fun j => (square j).thenYields := by
      apply Finset.mem_biUnion.mpr
      refine ⟨.ledger, ?_, ?_⟩ <;> simp [decisions, square, fitted]
    have obsCapability : Particular.componentObservations ∈
        (decisions.erase .capability).biUnion fun j => (square j).thenYields := by
      apply Finset.mem_biUnion.mpr
      refine ⟨.observation, ?_, ?_⟩ <;> simp [decisions, square, fitted]
    intro i _
    intro x hx
    cases i <;> cases x <;>
      simp_all [square, fitted, DoubleSquare.needs, situation, decisions]
  connected := by
    intro a _ b _
    have rl := Relation.ReflTransGen.single linked_registry_ledger
    have lr := Relation.ReflTransGen.single (linked_symm linked_registry_ledger)
    have la := Relation.ReflTransGen.single linked_ledger_advisory
    have al := Relation.ReflTransGen.single (linked_symm linked_ledger_advisory)
    have lc := Relation.ReflTransGen.single linked_ledger_contestation
    have cl := Relation.ReflTransGen.single (linked_symm linked_ledger_contestation)
    have lo := Relation.ReflTransGen.single linked_ledger_observation
    have ol := Relation.ReflTransGen.single (linked_symm linked_ledger_observation)
    have op := Relation.ReflTransGen.single linked_observation_capability
    have po := Relation.ReflTransGen.single (linked_symm linked_observation_capability)
    cases a <;> cases b <;>
      solve_by_elim [Relation.ReflTransGen.refl, Relation.ReflTransGen.trans]

/-! ## Closure into the Cascade Live design language

The first reading of the six squares is argumentative: each is a reason for a
design decision.  The second reading is architectural: each yielded particular
names one contract of the proposed system.  A bijection is deliberately
required, so neither the argument has an unused conclusion nor the design an
unargued component.
-/

inductive DesignContract where
  | correspondenceRegistry | evidenceProjector | advisoryAdmission
  | contestationChannel | inhabitationObservation | capabilityTrace
  deriving DecidableEq, Fintype, Repr

def designContract : Decision → DesignContract
  | .registry => .correspondenceRegistry
  | .ledger => .evidenceProjector
  | .advisory => .advisoryAdmission
  | .contestation => .contestationChannel
  | .observation => .inhabitationObservation
  | .capability => .capabilityTrace

theorem argument_design_closure : Function.Bijective designContract := by
  constructor
  · intro a b h
    cases a <;> cases b <;> simp_all [designContract]
  · intro c
    cases c <;> first | exact ⟨.registry, rfl⟩ | exact ⟨.ledger, rfl⟩ |
      exact ⟨.advisory, rfl⟩ | exact ⟨.contestation, rfl⟩ |
      exact ⟨.observation, rfl⟩ | exact ⟨.capability, rfl⟩

end FormalCascadeLiveArgument
