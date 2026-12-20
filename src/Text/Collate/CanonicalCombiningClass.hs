{-# LANGUAGE TemplateHaskell #-}
module Text.Collate.CanonicalCombiningClass
  ( canonicalCombiningClass )
where
import Text.Collate.UnicodeData (genCanonicalCombiningClassMap)
import qualified Text.Collate.CodePointSet as CPS
import qualified Data.IntMap as M
import Data.Maybe (fromMaybe)

-- | Map from code points to canonical combining classes.
-- Only nonzero elements are included.
combiningClassMap :: M.IntMap Int
combiningClassMap = $(genCanonicalCombiningClassMap)

-- | Set of code points with a nonzero canonical combining class,
-- for a fast check in the common case.
nonzeroCombiningClass :: CPS.CodePointSet
nonzeroCombiningClass = CPS.fromList (M.keys combiningClassMap)

-- | Determine the canonical combining class for a code point.
canonicalCombiningClass :: Int -> Int
canonicalCombiningClass cp
  | cp < 0x300 = 0  -- optimization
  | not (CPS.member cp nonzeroCombiningClass) = 0
  | otherwise  = fromMaybe 0 . M.lookup cp $! combiningClassMap
