-- SPDX-License-Identifier: Apache-2.0
-- | The shards of the required group (owner decision 2026-12-16).
--
-- @./uv test@ runs the required group as shards: each shard is its own
-- test process with its own deadline, so a suite that hangs or leaves a
-- thread behind cannot stall or slow the suites of another shard.  The
-- shards are listed in @test/shards.txt@, which both this runner and the
-- @./uv@ tool read:
--
-- > # comment
-- > [crypto] scope=mvp deadline=1200
-- > sha256
-- > sha512
--
-- @scope@ is @mvp@ or @post-mvp@: a post-MVP shard (a feature that follows
-- the first MVP) is run and reported like any other, but its result does
-- not count toward MVP acceptance.  @deadline@ is the shard's wall-clock
-- bound in seconds.  'shardProblems' makes the file fail closed: every
-- suite of the required group must be in exactly one shard, and nothing
-- else may be.
module Test.Shards
    ( Shard(..)
    , Scope(..)
    , shardsFile
    , parseShards
    , shardProblems
    , scopeName
    ) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, isPrefixOf, nub, (\\))
import Text.Read (readMaybe)

-- | The shard list, relative to the package directory (the working
-- directory of the test binary under @cabal test@ and @./uv test@).
shardsFile :: FilePath
shardsFile = "test/shards.txt"

data Scope = ScopeMVP | ScopePostMVP
    deriving stock (Eq, Show)

data Shard = Shard
    { shardName     :: String
    , shardScope    :: Scope
    , shardDeadline :: Int
    , shardSuites   :: [String]
    }
    deriving stock (Eq, Show)

scopeName :: Scope -> String
scopeName ScopeMVP = "mvp"
scopeName ScopePostMVP = "post-mvp"

-- | Parse the shard file; any malformed line is an error.
parseShards :: String -> Either String [Shard]
parseShards = go [] . zip [1 :: Int ..] . lines
  where
    go acc [] = Right (reverse acc)
    go acc ((n, raw) : rest)
        | null line || "#" `isPrefixOf` line = go acc rest
        | "[" `isPrefixOf` line = do
            sh <- header n line
            go (sh : acc) rest
        | (sh : older) <- acc = go (sh { shardSuites = shardSuites sh ++ [line] } : older) rest
        | otherwise = Left (at n "suite before the first [shard] header")
      where
        line = trim raw

    header n line = case words line of
        [nameTok, scopeTok, deadlineTok]
            | Just name <- bracketed nameTok
            , Just scope <- field "scope=" scopeTok >>= parseScope
            , Just secs <- field "deadline=" deadlineTok >>= readMaybe
            , secs > 0
            -> Right (Shard name scope secs [])
        _ -> Left (at n "want \"[name] scope=mvp|post-mvp deadline=<seconds>\"")

    bracketed ('[' : rest) = case reverse rest of
        (']' : revName@(_ : _)) -> Just (reverse revName)
        _ -> Nothing
    bracketed _ = Nothing

    field key tok
        | key `isPrefixOf` tok = Just (drop (length key) tok)
        | otherwise = Nothing

    parseScope "mvp" = Just ScopeMVP
    parseScope "post-mvp" = Just ScopePostMVP
    parseScope _ = Nothing

    at n msg = shardsFile ++ ":" ++ show n ++ ": " ++ msg
    trim = dropWhileEnd isSpace . dropWhile isSpace

-- | Everything wrong with a shard list against the distinct suite names of
-- the required group; empty means the shards cover it exactly once.
shardProblems :: [String] -> [Shard] -> [String]
shardProblems required shards =
    [ "no shards" | null shards ]
    ++ [ "duplicate shard name: " ++ n | n <- dups (map shardName shards) ]
    ++ [ "empty shard: " ++ shardName s | s <- shards, null (shardSuites s) ]
    ++ [ "suite in more than one shard (or twice): " ++ n | n <- dups listed ]
    ++ [ "suite of the required group in no shard: " ++ n | n <- nub required \\ listed ]
    ++ [ "suite not in the required group: " ++ n | n <- nub listed \\ required ]
  where
    listed = concatMap shardSuites shards
    dups xs = nub (xs \\ nub xs)
