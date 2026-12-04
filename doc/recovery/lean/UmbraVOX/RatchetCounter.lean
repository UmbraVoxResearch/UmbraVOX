-- SPDX-License-Identifier: Apache-2.0
-- Illustrative counter transition only; does not prove persistence or secrecy.
namespace UmbraVOX

def nextCounter (n : Nat) : Nat := n + 1

theorem counterStrictlyIncreases (n : Nat) : n < nextCounter n := by
  exact Nat.lt_succ_self n

theorem nextCounterNotPrevious (n : Nat) : nextCounter n ≠ n := by
  exact Nat.ne_of_gt (counterStrictlyIncreases n)

#print axioms counterStrictlyIncreases
end UmbraVOX
