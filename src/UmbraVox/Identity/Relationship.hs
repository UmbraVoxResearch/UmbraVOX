-- SPDX-License-Identifier: Apache-2.0
-- | The relationship with a stored identity (owner decisions MVP-S04 and
-- MVP-S06, 2026-12-18; doc/recovery/FINISH-PRODUCTION-MVP.md section 4,
-- UVS-02).
--
-- Four layers are kept apart: locating an endpoint, authenticating the
-- exact keys, the relationship (this type) and the user's independent
-- verification of the person (a separate flag).  None implies another.
module UmbraVox.Identity.Relationship
    ( ContactState(..)
    , contactStateLabel
    ) where

-- | Pending: imported (a card, an invitation, the first use of a typed
-- address) or requested by us, and not yet accepted by both sides: no
-- chat, no knock entry, no presence, no relay parking, never accepted
-- inbound as a contact.  Accepted: both sides consented (we accepted the
-- peer's request, or the peer's authenticated acceptance of our request
-- arrived), so ordinary live chat is allowed without an out-of-band check.
-- Blocked identities are a separate, durable list.
data ContactState = ContactPending | ContactAccepted
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The user-facing word for a state.
contactStateLabel :: ContactState -> String
contactStateLabel ContactPending = "pending"
contactStateLabel ContactAccepted = "accepted"
