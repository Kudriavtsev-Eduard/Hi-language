{-# LANGUAGE ImportQualifiedPost #-}

module HW5.Pretty (prettyValue) where

import Control.Monad (msum)
import Data.ByteString (ByteString, unpack)
import Data.Foldable qualified as FD
import Data.List (intercalate)
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import Data.Ratio
import Data.Scientific
import Data.Word (Word8)
import HW5.Base
import Numeric (showHex)
import Prettyprinter
import Prettyprinter.Render.Terminal

prettyValue :: HiValue -> Doc AnsiStyle
prettyValue (HiValueNumber num) = pretty $ showRational num
prettyValue (HiValueFunction f) = pretty $ case f of
  HiFunAdd -> "add"
  HiFunSub -> "sub"
  HiFunMul -> "mul"
  HiFunDiv -> "div"
  HiFunNot -> "not"
  HiFunAnd -> "and"
  HiFunOr -> "or"
  HiFunLessThan -> "less-than"
  HiFunGreaterThan -> "greater-than"
  HiFunEquals -> "equals"
  HiFunNotLessThan -> "not-less-than"
  HiFunNotGreaterThan -> "not-greater-than"
  HiFunNotEquals -> "not-equals"
  HiFunIf -> "if"
  HiFunLength -> "length"
  HiFunToUpper -> "to-upper"
  HiFunToLower -> "to-lower"
  HiFunReverse -> "reverse"
  HiFunTrim -> "trim"
  HiFunList -> "list"
  HiFunRange -> "range"
  HiFunFold -> "fold"
  HiFunPackBytes -> "pack-bytes"
  HiFunUnpackBytes -> "unpack-bytes"
  HiFunEncodeUtf8 -> "encode-utf8"
  HiFunDecodeUtf8 -> "decode-utf8"
  HiFunZip -> "zip"
  HiFunUnzip -> "unzip"
  HiFunSerialise -> "serialise"
  HiFunDeserialise -> "deserialise"
  HiFunRead -> "read"
  HiFunWrite -> "write"
  HiFunMkDir -> "mkdir"
  HiFunChDir -> "cd"
  HiFunParseTime -> "parse-time"
  HiFunRand -> "rand"
  HiFunEcho -> "echo"
  HiFunCount -> "count"
  HiFunKeys -> "keys"
  HiFunValues -> "values"
  HiFunInvert -> "invert"
prettyValue (HiValueAction action) = pretty $ case action of
  (HiActionRead path) -> "read(\"" ++ path ++ "\")"
  (HiActionWrite path bts) -> "write(\"" ++ path ++ "\", " ++ showBytes bts ++ ")"
  (HiActionMkDir path) -> "mkdir(\"" ++ path ++ "\")"
  (HiActionChDir path) -> "cd(\"" ++ path ++ "\")"
  (HiActionRand left right) -> "rand(" ++ show left ++ ", " ++ show right ++ ")"
  HiActionCwd -> "cwd"
  HiActionNow -> "now"
  (HiActionEcho txt) -> "echo(" ++ show txt ++ ")"
prettyValue (HiValueBool v) = pretty (if v then "true" else "false")
prettyValue HiValueNull = pretty "null"
prettyValue (HiValueString text) = pretty (show text)
prettyValue (HiValueList s) = list $ map prettyValue (FD.toList s)
prettyValue (HiValueBytes bts) = pretty $ showBytes bts
prettyValue (HiValueTime time) = pretty $ show time
prettyValue (HiValueDict m) =
  pretty $
    "{ " ++ intercalate ", " (fmap (\(key, v) -> show (prettyValue key) ++ ": " ++ show (prettyValue v)) (M.toList m)) ++ " }"

showBytes :: ByteString -> String
showBytes bts = "[# " ++ unwords (fmap showWord8 (unpack bts)) ++ " #]"

showWord8 :: Word8 -> String
showWord8 n =
  let hex = showHex n ""
   in if length hex == 1 then '0' : hex else hex

showRational :: Rational -> String
showRational r = fromMaybe (toFraction r) (msum [toIntString r, toFiniteDecimal r])

toIntString :: Rational -> Maybe String
toIntString r
  | denominator r == 1 = Just (show (numerator r))
  | otherwise = Nothing

toFiniteDecimal :: Rational -> Maybe String
toFiniteDecimal r = case fromRationalRepetendUnlimited r of
  (s, Nothing) -> Just (formatScientific Fixed Nothing s)
  _ -> Nothing

toFraction :: Rational -> String
toFraction r
  | abs whole == 0 = fracStr
  | numerator frac == 0 = show whole
  | whole < 0 = show whole ++ " - " ++ absFracStr
  | otherwise = show whole ++ " + " ++ absFracStr
  where
    whole = quot (numerator r) (denominator r)
    frac = rem (numerator r) (denominator r) % denominator r
    fracStr = show (numerator frac) ++ "/" ++ show (denominator frac)
    absFracStr = show (abs (numerator frac)) ++ "/" ++ show (denominator frac)