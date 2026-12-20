{-# LANGUAGE CPP #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ViewPatterns #-}
module Text.Collate.Collator
  ( Collator(..)
  , SortKey(SortKey)
  , sortKeyWeights
  , renderSortKey
  , VariableWeighting(..)
  , rootCollator
  , collatorLang
  , CollatorOptions(..)
  , setVariableWeighting
  , setFrenchAccents
  , setUpperBeforeLower
  , setNormalization
  , collator
  , defaultCollatorOptions
  , collatorFor
  , mkCollator
  )
where

import Text.Collate.Lang
import Text.Collate.Tailorings
import Text.Collate.Collation (getCollationElements, Collation(..),
                               CollationElement(..))
import Text.Collate.Normalize (toNFD)
import Data.Word (Word8, Word16)
import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Short as SBS
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeByteOff)
import Data.String
import qualified Data.Text as T
import Data.Text (Text)
import Data.Ord (comparing)
import Data.Char (ord)
import Data.List (intercalate)
import Text.Printf (printf)
import Language.Haskell.TH.Quote (QuasiQuoter(..))
#if MIN_VERSION_base(4,11,0)
#else
import Data.Semigroup (Semigroup(..))
#endif

-- | 'VariableWeighting' affects how punctuation is treated.
-- See <http://www.unicode.org/reports/tr10/#Variable_Weighting>.
data VariableWeighting =
    NonIgnorable   -- ^ Don't ignore punctuation (Deluge < deluge-)
  | Blanked -- ^ Completely ignore punctuation (Deluge = deluge-)
  | Shifted -- ^ Consider punctuation at lower priority
           -- (de-luge < delu-ge < deluge < deluge- < Deluge)
  | ShiftTrimmed -- ^ Variant of Shifted (deluge < de-luge < delu-ge)
  deriving (Show, Eq, Ord)

data CollatorOptions =
  CollatorOptions
  { optLang               :: Maybe Lang -- ^ 'Lang' used for tailoring.
      -- Note that because of fallback rules, this may be somewhat
      -- different from the 'Lang' passed to 'collatorFor'.  This 'Lang'
      -- won't contain unicode extensions used to set options, but
      -- it will specify the collation if a non-default collation is being used.
  , optVariableWeighting  :: VariableWeighting  -- ^ Method for handling
      -- variable elements (see <http://www.unicode.org/reports/tr10/>,
      -- Tables 11 and 12).
  , optFrenchAccents      :: Bool -- ^ If True, secondary weights are scanned
      -- in reverse order, so we get the sorting
      -- "cote côte coté côté" instead of "cote coté côte côté"
  , optUpperBeforeLower   :: Bool -- ^ Sort uppercase letters before lower
  , optNormalize          :: Bool -- ^ If True, strings are normalized
      -- to NFD before collation elements are constructed.  If the input
      -- is already normalized, this option can be set to False for
      -- better performance.
  } deriving (Show, Eq, Ord)

showWordList :: [Word16] -> String
showWordList ws =
    "[" ++ intercalate ","
            (map (printf "0x%04X" . (fromIntegral :: Word16 -> Int)) ws) ++ "]"

-- | A sort key, consisting of a sequence of 16-bit weights.  Sort keys
-- are stored in a compact form, so they can be compared efficiently.
-- Use the 'SortKey' pattern to construct a sort key from a list of
-- weights or to deconstruct one into its weights.
newtype SortKey = SortKeyBytes SBS.ShortByteString
  -- The weights are stored big-endian, so that comparing the bytes
  -- lexicographically is the same as comparing the weights.
  deriving (Eq, Ord)

-- | Construct or deconstruct a 'SortKey' using a list of weights.
pattern SortKey :: [Word16] -> SortKey
pattern SortKey ws <- (sortKeyWeights -> ws)
  where SortKey ws = SortKeyBytes (SBS.pack (concatMap toBytes ws))
          where toBytes w = [fromIntegral (w `shiftR` 8), fromIntegral w]
{-# COMPLETE SortKey #-}

-- | The weights in a 'SortKey'.
sortKeyWeights :: SortKey -> [Word16]
sortKeyWeights (SortKeyBytes bs) = go 0
 where
  len = SBS.length bs
  go i | i + 1 < len = ((fromIntegral (SBS.index bs i) `shiftL` 8) .|.
                         fromIntegral (SBS.index bs (i + 1))) : go (i + 2)
       | otherwise = []

instance Show SortKey where
 show (SortKey ws) = "SortKey " ++ showWordList ws

-- | Render sort key in the manner used in the CLDR collation test data:
-- the character '|' is used to separate the levels of the key and
-- corresponds to a 0 in the actual sort key.
renderSortKey :: SortKey -> String
renderSortKey (SortKey ws) = "[" ++ tohexes ws ++ "]"
 where
  tohexes = unwords . map tohex
  tohex 0 = "|"
  tohex x = printf "%04X" x

-- Note that & b < q <<< Q is the same as & b < q, & q <<< Q
-- Another syntactic shortcut is:
-- & a <* bcd-gp-s => & a < b < c < d < e < f < g < p < q < r < s
-- & a =* bB => & a = b = B (without that, we have a contraction)
-- &[before 2] a << b => sorts sorts b before a


data Collator =
  Collator
  { -- | Compare two 'Text's
    collate               :: Text -> Text -> Ordering
    -- | Compare two strings of any type that can be unpacked
    -- lazily into a list of 'Char's.
  , collateWithUnpacker   :: forall a. Eq a => (a -> [Char]) -> a -> a -> Ordering
    -- | The sort key used to compare a 'Text'
  , sortKey               :: Text -> SortKey
    -- | The options used for this 'Collator'
  , collatorOptions       :: CollatorOptions
    -- | The collation table used for this 'Collator'
  , collatorCollation     :: Collation
  }

instance IsString Collator where
 fromString = collatorFor . fromString

-- | Default collator based on DUCET table (@allkeys.txt@).
rootCollator :: Collator
rootCollator = mkCollator defaultCollatorOptions ducetCollation

{-# DEPRECATED collatorLang "Use (optLang . collatorOptions)" #-}
-- | 'Lang' used for tailoring. Because of fallback rules, this may be somewhat
-- different from the 'Lang' passed to 'collatorFor'.  This 'Lang'
-- won't contain unicode extensions used to set options, but
-- it will specify the collation if a non-default collation is being used.
collatorLang :: Collator -> Maybe Lang
collatorLang = optLang . collatorOptions

modifyCollatorOptions :: (CollatorOptions -> CollatorOptions)
                      -> Collator -> Collator
modifyCollatorOptions f coll =
  mkCollator (f $ collatorOptions coll) (collatorCollation coll)

-- | Set method for handling variable elements (punctuation
-- and spaces): see <http://www.unicode.org/reports/tr10/>,
-- Tables 11 and 12.
setVariableWeighting :: VariableWeighting -> Collator -> Collator
setVariableWeighting w =
  modifyCollatorOptions (\o -> o{ optVariableWeighting = w })

-- | The Unicode Collation Algorithm expects input to be normalized
-- into its canonical decomposition (NFD). By default, collators perform
-- this normalization. If your input is already normalized, you can increase
-- performance by disabling this step: @setNormalization False@.
setNormalization :: Bool -> Collator -> Collator
setNormalization normalize =
  modifyCollatorOptions (\o -> o{ optNormalize = normalize })

-- | @setFrenchAccents True@ causes secondary weights to be scanned
-- in reverse order, so we get the sorting
-- @cote côte coté côté@ instead of @cote coté côte côté@.
-- The default is usually @False@, except for @fr-CA@ where it is @True@.
setFrenchAccents :: Bool -> Collator -> Collator
setFrenchAccents frAccents =
  modifyCollatorOptions (\o -> o{ optFrenchAccents = frAccents })

-- | Most collations default to sorting lowercase letters before
-- uppercase (exceptions: @mt@, @da@, @cu@).  To select the opposite
-- behavior, use @setUpperBeforeLower True@.
setUpperBeforeLower :: Bool -> Collator -> Collator
setUpperBeforeLower upperBefore =
  modifyCollatorOptions (\o -> o{ optUpperBeforeLower = upperBefore })

-- | Create a collator at compile time based on a BCP 47 language
-- tag: e.g., @[collator|es-u-co-trad|]@.  Requires the @QuasiQuotes@ extension.
collator :: QuasiQuoter
collator = QuasiQuoter
  { quoteExp = \langtag -> do
      case parseLang (T.pack langtag) of
        Left e -> do
          fail $ "Could not parse BCP47 tag " <> langtag <> e
        Right lang ->
          case lookupLang lang tailorings of
            Nothing     -> [| rootCollator |]
            Just (_, _) -> [| collatorFor lang |]
  , quotePat = undefined
  , quoteType = undefined
  , quoteDec = undefined
  }

-- | Default 'CollatorOptions'.
defaultCollatorOptions :: CollatorOptions
defaultCollatorOptions =
  CollatorOptions
  { optLang              = Nothing
  , optVariableWeighting = NonIgnorable
  , optFrenchAccents     = False
  , optUpperBeforeLower  = False
  , optNormalize         = True
  }

-- | Returns a collator based on a BCP 47 language tag.
-- If no exact match is found, we try to find the best match
-- (falling back to the root collation if nothing else succeeds).
-- If something other than the default collation for a language
-- is desired, the @co@ keyword of the unicode extensions can be
-- used (e.g. @es-u-co-trad@ for traditional Spanish).
-- Other unicode extensions affect the collator options:
--
-- - The @kb@ keyword has the same effect as
--   'setFrenchAccents' (e.g. @fr-FR-u-kb-true@).
-- - The @ka@ keyword has the same effect as 'setVariableWeight'
--   (e.g. @fr-FR-u-kb-ka-shifted@ or @en-u-ka-noignore@).
-- - The @kf@ keyword has the same effect as 'setUpperBeforeLower'
--   (e.g. @fr-u-kf-upper@ or @fr-u-kf-lower@).
-- - The @kk@ keyword has the same effect as 'setNormalization'
--   (e.g. @fr-u-kk-false@).
collatorFor :: Lang -> Collator
collatorFor lang = mkCollator opts collation
  where
    opts = defaultCollatorOptions{
             optLang          = langUsed,
             optFrenchAccents =
               case lookup "u" exts >>= lookup "kb" of
                 Just ""       -> True
                                       -- true is default attribute value
                 Just "true"   -> True
                 Just _        -> False
                 Nothing       -> langLanguage lang == "cu" ||
                   (langLanguage lang == "fr" && langRegion lang == Just "CA"),
             optVariableWeighting =
               case lookup "u" exts >>= lookup "ka" of
                 Just ""         -> NonIgnorable
                 Just "noignore" -> NonIgnorable
                 Just "shifted"  -> Shifted
                 Nothing | langLanguage lang == "th"
                                 -> Shifted
                 _               -> NonIgnorable,
             optUpperBeforeLower =
               case lookup "u" exts >>= lookup "kf" of
                 Just ""         -> True
                 Just "upper"    -> True
                 Just _          -> False
                 Nothing         -> langLanguage lang == "mt" ||
                                    langLanguage lang == "da" ||
                                    langLanguage lang == "cu",
             optNormalize =
               case lookup "u" exts >>= lookup "kk" of
                 Just ""         -> True
                 Just "true"     -> True
                 Just "false"    -> False
                 _               -> True }
    (langUsed, collation) =
      case lookupLang lang tailoredCollations of
        Nothing            -> (Nothing, ducetCollation)
        Just (l,coll)      -> (Just l, coll)
    exts = langExtensions lang

-- | Returns a collator constructed using the collation and
-- variable weighting specified in the options.
mkCollator :: CollatorOptions -> Collation -> Collator
mkCollator opts collation =
  -- collate compares lazily constructed lists of weights rather than
  -- 'SortKey's, so that it can stop as soon as a difference is found.
  Collator { collate = \x y -> if x == y  -- optimization
                                  then EQ
                                  else comparing (weights . textCodePoints) x y
           , collateWithUnpacker
                     = \unpack x y
                            -> if x == y
                                  then EQ
                                  else comparing (weights . map ord . unpack) x y
           , sortKey = mkSortKey opts . elements . textCodePoints
           , collatorOptions = opts
           , collatorCollation = collation
           }
 where
  weights = mkSortKeyWeights opts . elements
  textCodePoints = T.foldr ((:) . ord) []
  elements =
      handleVariable (optVariableWeighting opts)
    . getCollationElements collation
    . (if optNormalize opts
          then toNFD
          else id)

handleVariable :: VariableWeighting -> [CollationElement] -> [CollationElement]
handleVariable NonIgnorable = id
handleVariable Blanked = doVariable False False
handleVariable Shifted = doVariable True False
handleVariable ShiftTrimmed = handleVariable Shifted

doVariable :: Bool -> Bool -> [CollationElement] -> [CollationElement]
doVariable _useL4 _afterVariable [] = []
doVariable useL4 afterVariable (e:es)
  | collationVariable e
    =   e{ collationL1 = 0, collationL2 = 0, collationL3 = 0,
           collationL4 = -- Table 11
             case useL4 of
               True
                 | collationL1 e == 0
                 , collationL2 e == 0
                 , collationL3 e == 0   -> 0
                 | collationL1 e == 0
                 , collationL3 e /= 0
                 , afterVariable        -> 0
                 | collationL1 e /= 0   -> collationL1 e
                 | collationL1 e == 0
                 , collationL3 e /= 0
                 , not afterVariable    -> 0xFFFF
               _                        -> 0
         } : doVariable useL4 True es
  | collationL1 e == 0 -- "ignorable"
  , afterVariable
    = e{ collationL1 = 0, collationL2 = 0, collationL3 = 0, collationL4 = 0 }
       : doVariable useL4 afterVariable es
  | useL4
  , collationL1 e /= 0 || collationL2 e /= 0 || collationL3 e /= 0
  = e{ collationL4 = 0xFFFF } : doVariable useL4 False es
  | useL4
  = e{ collationL4 = 0 } : doVariable useL4 False es
  | otherwise
    = e : doVariable useL4 False es

-- | Construct the weights of a sort key from collation elements.
-- The result is produced lazily.  'mkSortKey' must produce the same
-- weights.
mkSortKeyWeights :: CollatorOptions -> [CollationElement] -> [Word16]
mkSortKeyWeights opts elts =
    l1s ++ (0:l2s) ++ (0:l3s) ++ if null l4s
                                    then []
                                    else 0:l4s
  where
    l1s = filter (/=0) $ map collationL1 elts
    l2s = filter (/=0) $ map collationL2 $ level2Elements opts elts
    l3s = filter (/=0) $ map (level3Weight opts) elts
    -- With NonIgnorable and Blanked, the only nonzero level 4
    -- weights are explicit ones from a tailoring (e.g. ja).
    l4s = case optVariableWeighting opts of
             ShiftTrimmed -> trimTrailingFFFFs l4s'
             _            -> l4s'
    l4s' = filter (/=0) $ map collationL4 elts

-- | Construct a packed 'SortKey' from collation elements.  We count
-- the weights in each level first, so that we can write them directly
-- into a buffer of the right size.
mkSortKey :: CollatorOptions -> [CollationElement] -> SortKey
mkSortKey opts elts =
  case countWeights (optVariableWeighting opts == ShiftTrimmed) elts of
    Counts n1 n2 n3 n4 ->
      let total = n1 + 1 + n2 + 1 + n3 + (if n4 > 0 then 1 + n4 else 0)
      in SortKeyBytes $ SBS.toShort $ BI.unsafeCreate (2 * total) $ \p -> do
        o1 <- writeWeights collationL1 p 0 n1 elts
        pokeWord16 p o1 0
        o2 <- writeWeights collationL2 p (o1 + 1) n2
                (level2Elements opts elts)
        pokeWord16 p o2 0
        o3 <- writeWeights (level3Weight opts) p (o2 + 1) n3 elts
        if n4 > 0
           then do
             pokeWord16 p o3 0
             () <$ writeWeights collationL4 p (o3 + 1) n4 elts
           else return ()

data Counts = Counts !Int !Int !Int !Int

-- | Count the nonzero weights at each level.  If the first argument
-- is True, trailing 0xFFFF weights at level 4 are not counted.
countWeights :: Bool -> [CollationElement] -> Counts
countWeights trimFFFFs = go 0 0 0 0 0
 where
  go !n1 !n2 !n3 !n4 !m4 [] = Counts n1 n2 n3 (if trimFFFFs then m4 else n4)
  go !n1 !n2 !n3 !n4 !m4 (e:es) =
    go (inc (collationL1 e) n1) (inc (collationL2 e) n2)
       (inc (collationL3 e) n3) n4' m4' es
   where
    l4 = collationL4 e
    n4' = inc l4 n4
    -- m4 is the count up to the last level 4 weight that isn't 0xFFFF
    m4' = if l4 == 0 || l4 == 0xFFFF then m4 else n4'
  inc w n = if w == 0 then n else n + 1

-- | Write the first @n@ nonzero weights (as given by the accessor)
-- from a list of collation elements into the buffer, starting at
-- word offset @off@.  Return the word offset after the last weight
-- written.
writeWeights :: (CollationElement -> Word16)
             -> Ptr Word8 -> Int -> Int -> [CollationElement] -> IO Int
writeWeights weight p = go
 where
  go !off 0 _ = return off
  go !off _ [] = return off
  go !off k (e:es)
    | w == 0    = go off k es
    | otherwise = pokeWord16 p off w >> go (off + 1) (k - 1) es
   where w = weight e
{-# INLINE writeWeights #-}

-- | Write a big-endian 'Word16' at the given word offset.
pokeWord16 :: Ptr Word8 -> Int -> Word16 -> IO ()
pokeWord16 p off w = do
  pokeByteOff p (2 * off) (fromIntegral (w `shiftR` 8) :: Word8)
  pokeByteOff p (2 * off + 1) (fromIntegral w :: Word8)

-- | Collation elements in the order used for level 2 weights.
level2Elements :: CollatorOptions -> [CollationElement] -> [CollationElement]
level2Elements opts
  | optFrenchAccents opts = reverse
  | otherwise             = id

level3Weight :: CollatorOptions -> CollationElement -> Word16
level3Weight opts
  | optUpperBeforeLower opts = switchUpperAndLower . collationL3
  | otherwise                = collationL3
 where
  switchUpperAndLower 0x0002 = 0x0008
  switchUpperAndLower 0x0008 = 0x0002
  switchUpperAndLower x      = x

trimTrailingFFFFs :: [Word16] -> [Word16]
trimTrailingFFFFs = reverse . dropWhile (== 0xFFFF) . reverse

