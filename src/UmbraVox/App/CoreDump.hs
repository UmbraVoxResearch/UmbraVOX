{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Core-dump policy of the strict MVP client (AT-10, 2026-12-15).
--
-- Finding: the AT-10 disk-write audit of the strict headless node found
-- the core-file size limit unlimited and @core_pattern@ piping to
-- systemd-coredump, so a crash would write the process memory to disk:
-- the 'SecureBytes' buffers are excluded (MADV_DONTDUMP), but the GHC-heap
-- copies of keys made by toByteString and by crypto calls are not.  In the strict profile the soft and
-- hard core-file size limits are set to zero before any key is loaded;
-- systemd-coredump honours the crashing process's limit and stores nothing.
-- A process (or root) can raise the soft limit again only up to the hard
-- limit, which is zero.  Not covered: @prctl(PR_SET_DUMPABLE, 0)@, which
-- also refuses ptrace by the same user (TODO M45.0 AT-10).
module UmbraVox.App.CoreDump
    ( applyCoreDumpPolicy
    , coreDumpLimit
    ) where

import UmbraVox.BuildProfile (mvpStrictProfile)
#if !defined(mingw32_HOST_OS)
import System.Posix.Resource
    ( Resource(ResourceCoreFileSize), ResourceLimit(..), ResourceLimits(..)
    , getResourceLimit, setResourceLimit )
#endif

-- | In the strict profile, forbid core files for this process (soft and
-- hard limit 0).  A failure to set the limit is an error: the strict
-- client does not start with a policy it could not apply.  Development
-- builds keep the inherited limit.
applyCoreDumpPolicy :: IO ()
#if defined(mingw32_HOST_OS)
applyCoreDumpPolicy = pure ()
#else
applyCoreDumpPolicy
    | mvpStrictProfile =
        setResourceLimit ResourceCoreFileSize
            (ResourceLimits (ResourceLimit 0) (ResourceLimit 0))
    | otherwise = pure ()
#endif

-- | The current (soft, hard) core-file size limits, 'Nothing' for
-- unlimited or unknown; for tests and diagnostics.
coreDumpLimit :: IO (Maybe Integer, Maybe Integer)
#if defined(mingw32_HOST_OS)
coreDumpLimit = pure (Nothing, Nothing)
#else
coreDumpLimit = do
    ResourceLimits soft hard <- getResourceLimit ResourceCoreFileSize
    pure (finite soft, finite hard)
  where
    finite (ResourceLimit n) = Just n
    finite _ = Nothing
#endif
