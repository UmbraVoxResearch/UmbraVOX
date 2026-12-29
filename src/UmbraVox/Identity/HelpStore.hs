-- SPDX-License-Identifier: Apache-2.0
-- | The helping section of the identity store (payload version 13), after the
-- relay section.
--
-- > answer (1) || days (1) || day (8) || chatted (1) || asked (8) || saltLen (1) || salt
-- > || netCount (1) || per network: tag (32) || used (8) || tried (8)
-- >        || works (1) [ || secret (32) || port (2) || addrLen (1) || address ]
module UmbraVox.Identity.HelpStore
    ( encodeHelpState
    , decodeHelpState
    ) where

import Control.Monad (replicateM)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import UmbraVox.App.HelpRules
import UmbraVox.Identity.Bootstrap (Get(..), big, bytesG, countG, guardG, numberG, shortBytes, shortG)

-- | Unchecked: the caller refuses a state that is not 'helpStateValid'.
encodeHelpState :: HelpState -> ByteString
encodeHelpState s = BS.concat
    [ big 1 (fromIntegral (fromEnum (hpAnswer s))), big 1 (fromIntegral (hpDays s)), big 8 (hpDay s)
    , flag (hpChatted s), big 8 (hpAsked s), shortBytes (hpSalt s)
    , big 1 (fromIntegral (length (hpNets s))), foldMap net (hpNets s) ]
  where
    net n = hnTag n <> big 8 (hnUsed n) <> big 8 (hnTried n) <> maybe (flag False) key (hnWorks n)
    key k = flag True <> nkSecret k <> big 2 (fromIntegral (nkPort k)) <> shortBytes (nkAddress k)

flag :: Bool -> ByteString
flag b = BS.singleton (if b then 1 else 0)

-- | The state at the start of the bytes and what follows it; 'Nothing' when
-- truncated, malformed or out of bounds.
decodeHelpState :: ByteString -> Maybe (HelpState, ByteString)
decodeHelpState bs = do
    r@(s, _) <- runGet stateG bs
    if helpStateValid s then Just r else Nothing

stateG :: Get HelpState
stateG = HelpState
    <$> answerG
    <*> (fromIntegral <$> numberG 1)
    <*> numberG 8
    <*> flagG
    <*> numberG 8
    <*> shortG
    <*> netsG

answerG :: Get HelpAnswer
answerG = do
    n <- countG 1
    guardG (n <= fromEnum (maxBound :: HelpAnswer))
    pure (toEnum n)

flagG :: Get Bool
flagG = do
    n <- countG 1
    guardG (n <= 1)
    pure (n == 1)

netsG :: Get [HelpNet]
netsG = do
    n <- countG 1
    guardG (n <= maxHelpNets)
    replicateM n (HelpNet <$> bytesG 32 <*> numberG 8 <*> numberG 8 <*> worksG)

worksG :: Get (Maybe NetKey)
worksG = flagG >>= \present -> if present then Just <$> keyG else pure Nothing
  where
    keyG = NetKey <$> bytesG 32 <*> (fromIntegral <$> numberG 2) <*> shortG
