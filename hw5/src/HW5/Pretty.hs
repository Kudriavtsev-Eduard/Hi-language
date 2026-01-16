module HW5.Pretty (prettyValue) where

import Control.Monad (msum)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Ratio
import Data.Scientific
import Data.Text (cons, snoc)
import HW5.Base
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
prettyValue (HiValueBool v) = pretty (if v then "true" else "false")
prettyValue HiValueNull = pretty "null"
prettyValue (HiValueString text) = pretty (snoc (cons '"' text) '"')
prettyValue (HiValueList s) = list $ map prettyValue (toList s)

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