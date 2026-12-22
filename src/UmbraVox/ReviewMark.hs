-- SPDX-License-Identifier: Apache-2.0
-- | The review mark (owner decision D22-48, lead decision L22-02): until
-- outside experts have reviewed the version that is running, the app says
-- so.  The one value is 'reviewed'.  No option, configuration key,
-- environment variable or stored setting reads or changes it; changing it
-- means changing this source and building again.  A review names the
-- version it covered, so the notice returns by itself in any other one.
module UmbraVox.ReviewMark
    ( Review(..)
    , reviewed
    , noticeApplies
    , reviewSentence
    , reviewDetail
    , reviewNoticeLines
    , reviewShortMark
    ) where

import UmbraVox.Version (version)

-- | An outside review of one version.
data Review = Review
    { rvReviewer     :: String
    , rvDate         :: String
    , rvReportDigest :: String  -- ^ SHA-256 of the report
    , rvVersion      :: String  -- ^ the reviewed version, as 'version' writes it
    }

-- | The outside review of UmbraVOX: none yet.
reviewed :: Maybe Review
reviewed = Nothing

-- | Whether the running version needs the notice.
noticeApplies :: String -> Maybe Review -> Bool
noticeApplies running = maybe True ((/= running) . rvVersion)

reviewSentence, reviewDetail :: String
reviewSentence = "UmbraVOX has not been independently verified."
reviewDetail = "No outside experts have checked its security yet."

-- | The notice for this build, one sentence a line; empty once this
-- version has been reviewed.
reviewNoticeLines :: [String]
reviewNoticeLines
    | noticeApplies version reviewed = [reviewSentence, reviewDetail]
    | otherwise = []

-- | The short mark of the menu bar.  It avoids "verified", which the app
-- uses for contacts.
reviewShortMark :: Maybe String
reviewShortMark
    | noticeApplies version reviewed = Just "No outside review"
    | otherwise = Nothing
