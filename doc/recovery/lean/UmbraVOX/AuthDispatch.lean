-- SPDX-License-Identifier: Apache-2.0
-- Candidate model only: identity equality guard, NOT a Noise proof.
namespace UmbraVOX
abbrev PeerId := Nat

def authorize (authenticated : Option PeerId) (claimed : PeerId) : Bool :=
  match authenticated with
  | none => false
  | some actual => actual == claimed

theorem noUnauthenticatedDispatch (claimed : PeerId) :
    authorize none claimed = false := rfl

theorem acceptedIdentityMatches (actual claimed : PeerId)
    (h : authorize (some actual) claimed = true) : actual = claimed := by
  simpa [authorize] using h

theorem legitimateIdentityAccepted (peer : PeerId) :
    authorize (some peer) peer = true := by
  simp [authorize]

#print axioms acceptedIdentityMatches
end UmbraVOX
