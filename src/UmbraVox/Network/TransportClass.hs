-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ExistentialQuantification #-}
-- | Abstract transport interface
--
-- Any communication channel (TCP, UDP, Signal server,
-- XMPP, Discord, etc.) implements 'TransportHandle'.
module UmbraVox.Network.TransportClass
    ( TransportHandle(..)
    , AnyTransport(..)
    , HelperRoute(..), OneWhy(..), anyHelperRoute
    , anySend, anyRecv, anyClose, anyShutdown, anyRefuse, anyInfo, anyPeerAddress, anyLocalAddress
    ) where

import Control.Exception (SomeException, try)
import Control.Monad (void)
import Data.ByteString (ByteString)

-- | How many helpers carry a connection that this side joined.
data HelperRoute
    = ViaTwoHelpers
    | ViaOneHelper !OneWhy
    deriving stock (Eq, Show)

-- | Why one helper only.
data OneWhy
    = OnlyHelper       -- ^ no other helper is known
    | NameBehindProxy  -- ^ the contact's helper is a name, which is not looked up behind a proxy
    | OtherDown        -- ^ the other helpers did not answer
    deriving stock (Eq, Show)

-- | Abstract transport interface.
class TransportHandle t where
    thSend  :: t -> ByteString -> IO ()
    thRecv  :: t -> Int -> IO ByteString
    thClose :: t -> IO ()
    thInfo  :: t -> String

    -- | End the connection while another thread may be blocked in 'thRecv':
    -- that reader then sees the end of the stream, and a send in progress
    -- fails.  The thread that reads the transport still closes it with
    -- 'thClose', once.  Never 'thClose' from here while a reader may be
    -- blocked: a socket closed under its reader can have its descriptor
    -- number reused, and the reader, woken, then reads the new connection
    -- (D5, "UmbraVox.Network.Transport.UDP"; the live relay finding of
    -- 2026-12-19, "UmbraVox.Network.LiveRelay.Server").  The default,
    -- 'thClose', is right only for a transport no other thread reads.
    thShutdown :: t -> IO ()
    thShutdown = thClose

    -- | The raw IP address (4 or 16 bytes) of the other end, for a
    -- transport that is itself the connection to it; 'Nothing' for one
    -- that is not (a relay, a proxy).
    thPeerAddress :: t -> Maybe ByteString
    thPeerAddress _ = Nothing

    -- | The raw IP address this end of the connection uses; 'Nothing' when
    -- the transport cannot say.
    thLocalAddress :: t -> IO (Maybe ByteString)
    thLocalAddress _ = pure Nothing

    -- | The helpers of a connection this side joined; 'Nothing' for any
    -- other, an accepted circuit included.
    thHelperRoute :: t -> Maybe HelperRoute
    thHelperRoute _ = Nothing

-- | Existential wrapper for polymorphic transport usage.
data AnyTransport = forall t. TransportHandle t => AnyTransport t

anySend :: AnyTransport -> ByteString -> IO ()
anySend (AnyTransport t) = thSend t

anyRecv :: AnyTransport -> Int -> IO ByteString
anyRecv (AnyTransport t) = thRecv t

anyClose :: AnyTransport -> IO ()
anyClose (AnyTransport t) = thClose t

anyShutdown :: AnyTransport -> IO ()
anyShutdown (AnyTransport t) = thShutdown t

-- | Close a refused connection at once.  'thClose' of TCP waits up to 5 s for
-- the peer to close its side ('Network.Socket.gracefulClose'); after
-- 'thShutdown' there is nothing to wait for.  Nothing was exchanged, so
-- nothing is lost.
anyRefuse :: AnyTransport -> IO ()
anyRefuse t = quietly (anyShutdown t) >> quietly (anyClose t)
  where
    quietly act = void (try act :: IO (Either SomeException ()))

anyPeerAddress :: AnyTransport -> Maybe ByteString
anyPeerAddress (AnyTransport t) = thPeerAddress t

anyLocalAddress :: AnyTransport -> IO (Maybe ByteString)
anyLocalAddress (AnyTransport t) = thLocalAddress t

anyHelperRoute :: AnyTransport -> Maybe HelperRoute
anyHelperRoute (AnyTransport t) = thHelperRoute t

anyInfo :: AnyTransport -> String
anyInfo (AnyTransport t) = thInfo t
