-- SPDX-License-Identifier: Apache-2.0
-- | The bootstrap nodes a DHT start uses: the configured ones, the user's
-- typed entries and the ticked entries of imported lists that have not
-- expired.  Worked out at every start, so a removed or expired list is not
-- used by the next one.
--
-- A host name from a list is looked up here and the address it resolves to
-- is what is dialled: only a public one, so a name never leads to a private
-- or loopback address and no second lookup can change it.  A private address
-- is used only as the literal the user ticked.
module UmbraVox.Network.BootstrapPeers
    ( Resolver
    , systemResolver
    , maxBootstrapNodes
    , listedSpecs
    , effectiveNodes
    , joinSources
    ) where

import Control.Exception (IOException, try)
import Data.List (nub)
import Data.Maybe (catMaybes, listToMaybe)
import Data.Word (Word64)
import qualified Network.Socket as NS

import UmbraVox.Identity.Bootstrap (AddressClass(..), Entry(..), classifyHost)
import UmbraVox.Identity.BootstrapStore (BootstrapState(..), tickedEntries)
import UmbraVox.Identity.Pin (toHex)
import UmbraVox.Network.ProxyState (passedToProxy, proxyInUse)

-- | Every numeric address a name has.
type Resolver = String -> IO [String]

systemResolver :: Resolver
systemResolver name = proxyInUse >>= \proxied -> if proxied then pure [] else lookUp name

lookUp :: Resolver
lookUp name = do
    let hints = NS.defaultHints { NS.addrSocketType = NS.Stream }
    found <- try (NS.getAddrInfo (Just hints) (Just name) Nothing)
    case found of
        Left (_ :: IOException) -> pure []
        Right infos -> catMaybes <$> mapM numeric infos
  where
    numeric info = fst <$> NS.getNameInfo [NS.NI_NUMERICHOST] True False (NS.addrAddress info)

maxBootstrapNodes :: Int
maxBootstrapNodes = 64

spec :: String -> Entry -> String
spec host e = bracketed ++ ":" ++ show (enPort e) ++ "#" ++ toHex (enKey e)
  where
    bracketed = if ':' `elem` host then "[" ++ host ++ "]" else host

-- | The typed entries as they are, then the listed ones that may be dialled.
listedSpecs :: Resolver -> Word64 -> BootstrapState -> IO [String]
listedSpecs resolve now state = do
    listed <- mapM listedSpec (fst (tickedEntries now state))
    pure ([ spec (enHost e) e | e <- bsTyped state ] ++ catMaybes listed)
  where
    listedSpec e = case classifyHost (enHost e) of
        Nothing -> pure Nothing
        Just NamedHost -> passedToProxy (enHost e) >>= \case
            Just name -> pure (flip spec e <$> name)
            Nothing -> do
                addresses <- resolve (enHost e)
                pure (flip spec e <$> listToMaybe (filter ((== Just PublicAddress) . classifyHost) addresses))
        Just _ -> pure (Just (spec (enHost e) e))

-- | Configured first, then 'listedSpecs'; no node twice, at most
-- 'maxBootstrapNodes'.
effectiveNodes :: [String] -> [String] -> [String]
effectiveNodes configured listed = take maxBootstrapNodes (nub (configured ++ listed))

-- | A failed DNS lookup stops the start only when there is no other node
-- (FINISH-PRODUCTION-MVP.md section 7).
joinSources :: Either String [String] -> [String] -> Either String [String]
joinSources (Right dns) others = Right (nub (others ++ dns))
joinSources (Left e) [] = Left e
joinSources (Left _) others = Right others
