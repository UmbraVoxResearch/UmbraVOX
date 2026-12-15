-- SPDX-License-Identifier: Apache-2.0
-- | The ML-KEM-768 key and ciphertext types (FIPS 203), without any
-- implementation.
--
-- They were defined in the Haskell reference UmbraVox.Crypto.MLKEM, which
-- made every module that only needs the types (the runtime binding
-- UmbraVox.Crypto.Generated.FFI.MLKEM768, the handshake, PQXDH) import the
-- variable-time reference and Keccak with it.  Here they let
-- `./uv check mvp-reachability` keep the reference out of the shipped
-- executables (2026-12-15, TODO M36D.PROV).  UmbraVox.Crypto.MLKEM
-- re-exports them, so its users are unchanged.
module UmbraVox.Crypto.MLKEM.Types
    ( MLKEMEncapKey(..)
    , MLKEMDecapKey(..)
    , MLKEMCiphertext(..)
    ) where

import Data.ByteString (ByteString)

-- | Encapsulation key (1184 bytes).
newtype MLKEMEncapKey = MLKEMEncapKey ByteString
    deriving newtype (Eq, Show)

-- | Decapsulation key (2400 bytes).
newtype MLKEMDecapKey = MLKEMDecapKey ByteString
    deriving newtype (Eq, Show)

-- | Ciphertext (1088 bytes).
newtype MLKEMCiphertext = MLKEMCiphertext ByteString
    deriving newtype (Eq, Show)
