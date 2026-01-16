{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}

module HW5.Evaluator (eval) where

import Control.Monad.Except
import Control.Monad.Identity
import Data.Maybe (fromMaybe)
import Data.Ratio
import Data.Semigroup
import Data.Sequence
import Data.Text qualified as T
import HW5.Base
import Prelude hiding (drop, length, lookup, reverse, take)

eval :: (Monad m) => HiExpr -> m (Either HiError HiValue)
eval = return . runIdentity . runExceptT . eval'

toValueNumber :: (Monad m) => HiValue -> ExceptT HiError m HiValue
toValueNumber num@(HiValueNumber _) = return num
toValueNumber _ = throwError HiErrorInvalidArgument

binaryNumEval :: (Monad m) => (Rational -> Rational -> ExceptT HiError m HiValue) -> [HiValue] -> ExceptT HiError m HiValue
binaryNumEval func [HiValueNumber a, HiValueNumber b] = func a b
binaryNumEval f [a, b] = do
  aNum <- toValueNumber a
  bNum <- toValueNumber b
  binaryNumEval f [aNum, bNum]
binaryNumEval _ _ = throwError HiErrorArityMismatch

addEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
addEval [HiValueList lst1, HiValueList lst2] = return $ HiValueList (lst1 >< lst2)
addEval [HiValueString s1, HiValueString s2] = return $ HiValueString (T.concat [s1, s2])
addEval args = binaryNumEval (\a b -> return $ HiValueNumber (a + b)) args

subEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
subEval = binaryNumEval (\a b -> return $ HiValueNumber (a - b))

numToInt :: (Monad m) => Rational -> ExceptT HiError m Int
numToInt num
  | denominator num == 1 = return $ fromIntegral (numerator num)
  | otherwise = throwError HiErrorInvalidArgument

mulEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
mulEval [HiValueList lst, HiValueNumber rat] = do
  n <- numToInt rat
  return $ HiValueList (stimes n lst)
mulEval [HiValueString s, HiValueNumber rat] = do
  n <- numToInt rat
  return $ HiValueString (T.replicate n s)
mulEval args = binaryNumEval (\a b -> return $ HiValueNumber (a * b)) args

divEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
divEval [HiValueString s1, HiValueString s2] = return $ HiValueString (T.concat [s1, T.pack "/", s2])
divEval args = binaryNumEval (\a b -> if b == 0 then throwError HiErrorDivideByZero else return $ HiValueNumber (a / b)) args

toValueBool :: (Monad m) => HiValue -> ExceptT HiError m HiValue
toValueBool res@(HiValueBool _) = return res
toValueBool _ = throwError HiErrorInvalidArgument

binaryBoolEval :: (Monad m) => (Bool -> Bool -> Bool) -> [HiValue] -> ExceptT HiError m HiValue
binaryBoolEval f [HiValueBool a, HiValueBool b] = return $ HiValueBool (f a b)
binaryBoolEval f [a, b] = do
  aBool <- toValueBool a
  bBool <- toValueBool b
  binaryBoolEval f [aBool, bBool]
binaryBoolEval _ _ = throwError HiErrorArityMismatch

andEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
andEval = binaryBoolEval (&&)

orEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
orEval = binaryBoolEval (||)

unaryEval :: (Monad m) => (HiValue -> ExceptT HiError m HiValue) -> [HiValue] -> ExceptT HiError m HiValue
unaryEval func [a] = func a
unaryEval _ _ = throwError HiErrorArityMismatch

notEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
notEval =
  unaryEval
    ( \case
        HiValueBool a -> return $ HiValueBool (not a)
        _ -> throwError HiErrorInvalidArgument
    )

comparisonEval :: (Monad m) => (HiValue -> HiValue -> Bool) -> [HiValue] -> ExceptT HiError m HiValue
comparisonEval comparator [a, b] = return $ HiValueBool (comparator a b)
comparisonEval _ _ = throwError HiErrorArityMismatch

ifEval :: (Monad m) => [HiExpr] -> ExceptT HiError m HiValue
ifEval [cond, first, second] = do
  evaluated <- eval' cond
  case evaluated of
    HiValueBool c -> if c then eval' first else eval' second
    _ -> throwError HiErrorInvalidArgument
ifEval _ = throwError HiErrorArityMismatch

stringOpEval :: (Monad m) => (T.Text -> HiValue) -> [HiValue] -> ExceptT HiError m HiValue
stringOpEval f [HiValueString str] = return $ f str
stringOpEval _ [_] = throwError HiErrorInvalidArgument
stringOpEval _ _ = throwError HiErrorArityMismatch

stringToStringEval :: (Monad m) => (T.Text -> T.Text) -> [HiValue] -> ExceptT HiError m HiValue
stringToStringEval f = stringOpEval (HiValueString . f)

lengthEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
lengthEval [HiValueList lst] = return $ (HiValueNumber . toRational . length) lst
lengthEval a = stringOpEval (HiValueNumber . toRational . T.length) a

reverseEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
reverseEval [HiValueList lst] = return $ HiValueList $ reverse lst
reverseEval a = stringToStringEval T.reverse a

toSliceIndex :: Int -> Int -> Int
toSliceIndex num len
  | num >= 0 = num
  | num + len < 0 = len + 1
  | otherwise = num + len

sliceTextEval :: (Monad m) => T.Text -> [HiValue] -> ExceptT HiError m HiValue
sliceTextEval s [HiValueNumber rat1, HiValueNumber rat2] = do
  l <- numToInt rat1
  r <- numToInt rat2
  let left = toSliceIndex l len
      right = toSliceIndex r len
  return $ HiValueString (T.drop left (T.take right s))
  where
    len = T.length s
sliceTextEval s [left@(HiValueNumber _), HiValueNull] = sliceTextEval s [left, HiValueNumber (toRational (T.length s))]
sliceTextEval s [HiValueNull, right@(HiValueNumber _)] = sliceTextEval s [HiValueNumber 0, right]
sliceTextEval s [HiValueNull, HiValueNull] = return $ HiValueString s
sliceTextEval _ [_, _] = throwError HiErrorInvalidArgument
sliceTextEval s [HiValueNumber rat] = do
  n <- numToInt rat
  let res = T.take 1 (T.drop n s)
  if n >= 0
    then
      ( if T.length res == 0 then return HiValueNull else return $ HiValueString res
      )
    else return HiValueNull
sliceTextEval _ [_] = throwError HiErrorInvalidArgument
sliceTextEval _ _ = throwError HiErrorArityMismatch

sliceListEval :: (Monad m) => Seq HiValue -> [HiValue] -> ExceptT HiError m HiValue
sliceListEval s [HiValueNumber rat1, HiValueNumber rat2] = do
  l <- numToInt rat1
  r <- numToInt rat2
  let left = toSliceIndex l len
      right = toSliceIndex r len
  return $ HiValueList (drop left (take right s))
  where
    len = length s
sliceListEval s [left@(HiValueNumber _), HiValueNull] = sliceListEval s [left, HiValueNumber (toRational (length s))]
sliceListEval s [HiValueNull, right@(HiValueNumber _)] = sliceListEval s [HiValueNumber 0, right]
sliceListEval s [HiValueNull, HiValueNull] = return $ HiValueList s
sliceListEval _ [_, _] = throwError HiErrorInvalidArgument
sliceListEval s [HiValueNumber rat] = do
  n <- numToInt rat
  return $ fromMaybe HiValueNull (lookup n s)
sliceListEval _ [_] = throwError HiErrorInvalidArgument
sliceListEval _ _ = throwError HiErrorArityMismatch

listEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
listEval args = return $ HiValueList $ fromList args

rangeEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
rangeEval [HiValueNumber left, HiValueNumber right] =
  return $
    HiValueList (if left < right then fmap HiValueNumber (rangeEval' (left <| Empty) right) else Empty)
rangeEval [_, _] = throwError HiErrorInvalidArgument
rangeEval _ = throwError HiErrorArityMismatch

rangeEval' :: Seq Rational -> Rational -> Seq Rational
rangeEval' cur@(_ :|> lst) end
  | lst + 1 <= end = rangeEval' (cur |> (lst + 1)) end
  | otherwise = cur
rangeEval' _ end = end <| Empty

foldEval' :: (Monad m) => HiFun -> HiValue -> Seq HiValue -> ExceptT HiError m HiValue
foldEval' _ acc Empty = return acc
foldEval' f acc (cur :<| rest) = do
  evaluated <- eval' (HiExprApply (HiExprValue (HiValueFunction f)) [HiExprValue acc, HiExprValue cur])
  foldEval' f evaluated rest

foldEval :: (Monad m) => [HiValue] -> ExceptT HiError m HiValue
foldEval [HiValueFunction HiFunNot, _] = throwError HiErrorInvalidArgument
foldEval [HiValueFunction HiFunIf, _] = throwError HiErrorInvalidArgument
foldEval [HiValueFunction f, HiValueList (first :<| rest)] = foldEval' f first rest
foldEval [_, _] = throwError HiErrorInvalidArgument
foldEval _ = throwError HiErrorArityMismatch

eval' :: (Monad m) => HiExpr -> ExceptT HiError m HiValue
eval' (HiExprValue v) = return v
eval' (HiExprApply f xs) = do
  f' <- eval' f
  case f' of
    HiValueFunction HiFunIf -> ifEval xs
    HiValueFunction op -> do
      xs' <- mapM eval' xs
      ( case op of
          HiFunAdd -> addEval
          HiFunSub -> subEval
          HiFunMul -> mulEval
          HiFunDiv -> divEval
          HiFunAnd -> andEval
          HiFunOr -> orEval
          HiFunNot -> notEval
          HiFunLessThan -> comparisonEval (<)
          HiFunGreaterThan -> comparisonEval (>)
          HiFunEquals -> comparisonEval (==)
          HiFunNotLessThan -> comparisonEval (>=)
          HiFunNotGreaterThan -> comparisonEval (<=)
          HiFunNotEquals -> comparisonEval (/=)
          HiFunLength -> lengthEval
          HiFunToUpper -> stringToStringEval T.toUpper
          HiFunToLower -> stringToStringEval T.toLower
          HiFunReverse -> reverseEval
          HiFunTrim -> stringToStringEval T.strip
          HiFunList -> listEval
          HiFunRange -> rangeEval
          HiFunFold -> foldEval
        )
        xs'
    HiValueString s -> do
      xs' <- mapM eval' xs
      sliceTextEval s xs'
    HiValueList lst -> do
      xs' <- mapM eval' xs
      sliceListEval lst xs'
    _ -> throwError HiErrorInvalidFunction