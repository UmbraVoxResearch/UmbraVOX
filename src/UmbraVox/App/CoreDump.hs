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
-- limit, which is zero.
--
-- The strict profile also marks the process non-dumpable,
-- @prctl(PR_SET_DUMPABLE, 0)@ (owner decision 2026-12-15).  This refuses
-- ptrace attach and @process_vm_readv@ by other processes of the same user,
-- and makes @/proc/<pid>/mem@ unreadable to them.  @prctl@ is variadic, so
-- it is called through the hand-written adapter @csrc/process_dumpable.c@
-- (its review is on the owner's list).  Root can still read process memory.
module UmbraVox.App.CoreDump
    ( applyCoreDumpPolicy
    , applyChildLimits
    , coreDumpLimit
    , processDumpable
    ) where

import UmbraVox.BuildProfile (mvpStrictProfile)
#if !defined(mingw32_HOST_OS)
import Foreign.C.Types (CInt(..))
import System.Posix.Resource
    ( Resource(ResourceCoreFileSize, ResourceFileSize), ResourceLimit(..), ResourceLimits(..)
    , getResourceLimit, setResourceLimit )
#endif

#if !defined(mingw32_HOST_OS)
foreign import ccall unsafe "umbravox_set_nondumpable"
    c_umbravox_set_nondumpable :: IO CInt

foreign import ccall unsafe "umbravox_get_dumpable"
    c_umbravox_get_dumpable :: IO CInt
#endif

-- | In the strict profile, forbid core files for this process (soft and
-- hard limit 0) and mark it non-dumpable.  A failure of either is an
-- error: the strict client does not start with a policy it could not
-- apply.  Where the platform has no dumpable control (not Linux), the
-- core-file limit is the whole policy.  Development builds keep the
-- inherited limit and stay dumpable (debuggers attach).
applyCoreDumpPolicy :: IO ()
#if defined(mingw32_HOST_OS)
applyCoreDumpPolicy = pure ()
#else
applyCoreDumpPolicy
    | mvpStrictProfile = do
        setResourceLimit ResourceCoreFileSize
            (ResourceLimits (ResourceLimit 0) (ResourceLimit 0))
        r <- c_umbravox_set_nondumpable
        if r == -1
            then ioError (userError
                "umbravox: prctl(PR_SET_DUMPABLE, 0) failed; the strict client does not start dumpable")
            else pure ()
    | otherwise = pure ()
#endif

-- | For the helper process, in every profile: no core file, and no byte
-- written to any file.  The strict profile's policy besides.
applyChildLimits :: IO ()
#if defined(mingw32_HOST_OS)
applyChildLimits = pure ()
#else
applyChildLimits = do
    applyCoreDumpPolicy
    mapM_ (\r -> setResourceLimit r (ResourceLimits (ResourceLimit 0) (ResourceLimit 0)))
        [ResourceCoreFileSize, ResourceFileSize]
#endif

-- | The process's dumpable flag (PR_GET_DUMPABLE: 0, 1 or 2); 'Nothing'
-- where the platform has no such control or the query failed.
processDumpable :: IO (Maybe Int)
#if defined(mingw32_HOST_OS)
processDumpable = pure Nothing
#else
processDumpable = do
    r <- c_umbravox_get_dumpable
    pure (if r < 0 then Nothing else Just (fromIntegral r))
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
