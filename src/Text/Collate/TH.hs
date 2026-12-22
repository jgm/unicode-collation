{-# LANGUAGE TemplateHaskellQuotes #-}
module Text.Collate.TH
  ( genCollation
  , genCJKOverrides
  )
where
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (qAddDependentFile)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Text.Collate.Collation (parseCollation, parseCJKOverrides)
import Text.Collate.Serialize (encodeCollation, decodeCollation,
                               encodeCodePoints, decodeCodePoints, packBlob)
import Data.Text.Encoding (decodeUtf8)
-- import Debug.Trace

-- NOTE: The reason for the indirection through a serialized
-- representation is that including a string literal in the sources
-- instead of a large structured object (e.g. a Map) dramatically
-- reduces compile times.  This seems a flaw in GHC and when
-- it is addressed, we could switch to a more straightforward
-- method.

-- | Generate an expression of type 'Collation' for a file in the
-- format of @allkeys.txt@.
genCollation :: FilePath -> Q Exp
genCollation fp = do
  qAddDependentFile fp
  bytes <- encodeCollation . parseCollation . decodeUtf8
             <$> runIO (B.readFile fp)
  return $ VarE 'decodeCollation `AppE` embedBytes bytes

-- | Generate an expression of type @[Int]@ for a file containing
-- a list of CJK code points.
genCJKOverrides :: FilePath -> Q Exp
genCJKOverrides fp = do
  qAddDependentFile fp
  bytes <- encodeCodePoints . parseCJKOverrides . decodeUtf8
             <$> runIO (B.readFile fp)
  return $ VarE 'decodeCodePoints `AppE` embedBytes bytes

-- | Generate an expression of type 'B.ByteString'.  We use a
-- primitive string literal, which is stored in the executable
-- byte-for-byte and can be wrapped in a 'B.ByteString' without copying.
-- (An ordinary string literal is stored in modified UTF-8, in which
-- NUL and bytes >= 0x80 take two bytes, and must be unpacked into
-- a 'String' at runtime.)
embedBytes :: BL.ByteString -> Exp
embedBytes bs =
  VarE 'packBlob `AppE` LitE (IntegerL (fromIntegral (BL.length bs)))
                 `AppE` LitE (StringPrimL (BL.unpack bs))
