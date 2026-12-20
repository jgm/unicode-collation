-- | A compact set of code points, represented as a bitmap, for fast
-- membership tests in hot paths.
module Text.Collate.CodePointSet
  ( CodePointSet
  , fromList
  , member
  )
where

import Control.Monad (forM_)
import Data.Bits (setBit, shiftR, testBit, (.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Word (Word8)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Storable (peekByteOff, pokeByteOff)

newtype CodePointSet = CodePointSet B.ByteString

-- | Construct a set from a list of (non-negative) code points.
fromList :: [Int] -> CodePointSet
fromList [] = CodePointSet B.empty
fromList cps = CodePointSet $ BI.unsafeCreate size $ \p -> do
  fillBytes p 0 size
  forM_ cps $ \cp -> do
    let i = cp `shiftR` 3
    w <- peekByteOff p i :: IO Word8
    pokeByteOff p i (setBit w (cp .&. 7))
 where
  size = (maximum cps `shiftR` 3) + 1

-- | Test whether a code point is in the set.
member :: Int -> CodePointSet -> Bool
member cp (CodePointSet bs)
  | cp >= 0, i < B.length bs = testBit (BU.unsafeIndex bs i) (cp .&. 7)
  | otherwise = False
 where
  i = cp `shiftR` 3
{-# INLINE member #-}
